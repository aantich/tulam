{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE TupleSections #-}

-- | Target-neutral lowering for checked algebraic effects.
--
-- The pass has two deliberately separate responsibilities:
--
--   * reify operation calls as requests with explicit delimited continuations;
--   * eliminate lexical deep handlers before a target provider is selected.
--
-- Remaining requests may either be retained for inspection/another backend or
-- discharged through a target provider map.  No operation is matched by its
-- source spelling: every lookup uses 'EffectOperationId'.
module EffectLowering
  ( EffectProviderMap
  , UnhandledEffectPolicy(..)
  , EffectLoweringError(..)
  , effectElaborationPass
  , lowerEffectProgram
  , lowerEffectProgramFrom
  , markResumptionCalls
  , residualEffectRequests
  , renderEffectLoweringError
  ) where

import Control.Monad (foldM)
import Control.Monad.State.Strict (StateT, evalStateT, get, modify, put)
import Control.Monad.Trans.Class (lift)
import qualified Data.HashMap.Strict as Map
import Data.HashMap.Strict (HashMap)
import Data.Hashable (Hashable)
import Data.List (isPrefixOf)
import qualified Data.Set as Set
import Data.Set (Set)

import CLM
import Compiler.Stage (StageId(..))
import EffectCore
import Logs
import State
  ( Environment(..)
  , IntState
  , InterpreterState(..)
  , emitDiagnosticNow
  )
import Surface (ConsTag(..), Expr(..), Name, litTypeName)

type EffectProviderMap = HashMap EffectOperationId CLMLam

data UnhandledEffectPolicy
  = PreserveUnhandledEffects
  | RejectUnhandledEffects
  deriving (Show, Eq)

data EffectLoweringError
  = RecursiveEffectfulCall Name Name
  | MissingEffectProvider Name EffectRequest
  | MissingHandlerOperation Name EffectOperationId
  | InvalidHandlerOperation Name EffectOperationId String
  | EscapedResumption Name
  | ProviderCycle EffectOperationId
  deriving (Show, Eq)

data LowerContext = LowerContext
  { lowerProgram :: HashMap Name CLMLam
  , lowerEffectful :: Set Name
  , lowerProviders :: EffectProviderMap
  , lowerUnhandledPolicy :: UnhandledEffectPolicy
  , lowerFunction :: Name
  , lowerCallStack :: [Name]
  , lowerHandlerDepth :: !Int
  }

type LowerM = StateT Int (Either EffectLoweringError)

-- | Pipeline-level target-neutral pass.  Residual requests are intentionally
-- retained: target selection happens later.  Native compilation invokes the
-- same pure lowering with target providers and a rejecting policy.
effectElaborationPass :: IntState ()
effectElaborationPass = do
  compilerState <- get
  let env = currentEnvironment compilerState
      topProgram = clmLambdas env
      instanceProgram = clmInstances env
      program = Map.union (clmLambdas env) (clmInstances env)
  case lowerEffectProgram PreserveUnhandledEffects Map.empty program of
    Left loweringError -> do
      emitDiagnosticNow $ mkDiagnostic "TLC-EFFECT-0006" (StageId "effects")
        SeverityError StaticDiagnostic SourceInteractive
        "effect elaboration failed" (renderEffectLoweringError loweringError)
      modify (\state -> state
        { compilationBlocked = Just (renderEffectLoweringError loweringError) })
    Right lowered -> do
      let keep original = Map.filterWithKey (\name _ -> Map.member name original) lowered
          env' = env
            { clmLambdas = keep topProgram
            , clmInstances = keep instanceProgram
            }
      modify (\state -> state { currentEnvironment = env' })

-- | Lower a complete reachable CLM program.  The whole map is required because
-- a lexical handler must be able to see requests reached through ordinary
-- helper calls and higher-order wrappers.  Effectful non-recursive calls are
-- selectively expanded; pure calls retain their normal ABI.
lowerEffectProgram
  :: UnhandledEffectPolicy
  -> EffectProviderMap
  -> HashMap Name CLMLam
  -> Either EffectLoweringError (HashMap Name CLMLam)
lowerEffectProgram policy providers program =
  let effectful = effectfulClosure program
      lowerOne functionName lambda = evalStateT
        (lowerTopLambda LowerContext
          { lowerProgram = program
          , lowerEffectful = effectful
          , lowerProviders = providers
          , lowerUnhandledPolicy = policy
          , lowerFunction = functionName
          , lowerCallStack = [functionName]
          , lowerHandlerDepth = 0
          } lambda)
        0
  in traverseWithKeyEither lowerOne program

-- | Lower only the executable closure that remains reachable from the supplied
-- artifact roots after effect elaboration.  Lexically handled helpers are
-- selectively expanded while lowering a caller, so their original top-level
-- definitions must not be treated as independently closed computations.
lowerEffectProgramFrom
  :: [Name]
  -> UnhandledEffectPolicy
  -> EffectProviderMap
  -> HashMap Name CLMLam
  -> Either EffectLoweringError (HashMap Name CLMLam)
lowerEffectProgramFrom roots policy providers program =
  visit Set.empty Map.empty roots
  where
    effectful = effectfulClosure program

    visit _ lowered [] = Right lowered
    visit seen lowered (functionName:rest)
      | Set.member functionName seen = visit seen lowered rest
      | otherwise = case Map.lookup functionName program of
          Nothing -> visit (Set.insert functionName seen) lowered rest
          Just lambda -> do
            loweredLambda <- evalStateT
              (lowerTopLambda LowerContext
                { lowerProgram = program
                , lowerEffectful = effectful
                , lowerProviders = providers
                , lowerUnhandledPolicy = policy
                , lowerFunction = functionName
                , lowerCallStack = [functionName]
                , lowerHandlerDepth = 0
                } lambda)
              0
            let seen' = Set.insert functionName seen
                references = lambdaProgramReferences program loweredLambda
            visit seen' (Map.insert functionName loweredLambda lowered)
              (references ++ rest)

lambdaProgramReferences :: HashMap Name CLMLam -> CLMLam -> [Name]
lambdaProgramReferences program = Set.toList . Set.fromList . concatLambdaBodies collect
  where
    collect expression = case expression of
      CLMID name | Map.member name program -> [name]
      _ -> Prelude.concatMap collect (expressionChildren expression)

lowerTopLambda :: LowerContext -> CLMLam -> LowerM CLMLam
lowerTopLambda context lambda
  | directProviderEligible context lambda =
      directLowerLambda context lambda
  | otherwise = do
      reified <- reifyLambda context identityContinuation lambda
      resolved <- mapLambdaBodiesM (resolveProviders context Set.empty) reified
      case firstEscapedResume resolved of
        Just _ -> failLowering (EscapedResumption (lowerFunction context))
        Nothing -> pure resolved

-- Most target effects do not need continuation reification: outside a lexical
-- handler, a direct target provider is ordinary strict code. Keep the original
-- CLM control structure and substitute only the operation itself. This also
-- guarantees that running the effects pass over a pure function is a no-op.
directProviderEligible :: LowerContext -> CLMLam -> Bool
directProviderEligible context = Prelude.all eligible . lambdaBodies
  where
    eligible expression = case expression of
      CLMEFFECT request arguments ->
        Prelude.all eligible arguments
          && maybe False directProvider
               (Map.lookup (requestOperation request) (lowerProviders context))
      CLMREQUEST{} -> False
      CLMRESUME{} -> False
      CLMHANDLE{} -> False
      _ -> Prelude.all eligible (expressionChildren expression)

    directProvider = Prelude.all (not . hasEffectControl) . lambdaBodies

    hasEffectControl expression = case expression of
      CLMEFFECT{} -> True
      CLMREQUEST{} -> True
      CLMRESUME{} -> True
      CLMHANDLE{} -> True
      _ -> Prelude.any hasEffectControl (expressionChildren expression)

directLowerLambda :: LowerContext -> CLMLam -> LowerM CLMLam
directLowerLambda context = mapLambdaBodiesM (directLowerExpr context)

directLowerExpr :: LowerContext -> CLMExpr -> LowerM CLMExpr
directLowerExpr context expression = case expression of
  CLMLAM lambda -> CLMLAM <$> directLowerLambda context lambda
  CLMBIND binder value -> CLMBIND binder <$> directLowerExpr context value
  CLMAPP headExpr arguments -> CLMAPP
    <$> directLowerExpr context headExpr
    <*> mapM (directLowerExpr context) arguments
  CLMIAP headExpr arguments -> CLMIAP
    <$> directLowerExpr context headExpr
    <*> mapM (directLowerExpr context) arguments
  CLMPAP headExpr arguments -> CLMPAP
    <$> directLowerExpr context headExpr
    <*> mapM (directLowerExpr context) arguments
  CLMCON tag values -> CLMCON tag <$> mapM (directLowerExpr context) values
  CLMTUPLE fields -> CLMTUPLE <$> mapM
    (mapFieldValue (directLowerExpr context)) fields
  CLMFieldAccess field value ->
    CLMFieldAccess field <$> directLowerExpr context value
  CLMCASE checks bodyExpr -> CLMCASE
    <$> mapM (mapCheckValue (directLowerExpr context)) checks
    <*> directLowerExpr context bodyExpr
  CLMPROG values -> CLMPROG <$> mapM (directLowerExpr context) values
  CLMTYPED value valueType -> CLMTYPED
    <$> directLowerExpr context value
    <*> directLowerExpr context valueType
  CLMARRAY values -> CLMARRAY <$> mapM (directLowerExpr context) values
  CLMMCALL receiver methodName arguments -> CLMMCALL
    <$> directLowerExpr context receiver <*> pure methodName
    <*> mapM (directLowerExpr context) arguments
  CLMSCALL receiver methodName arguments -> CLMSCALL
    <$> directLowerExpr context receiver <*> pure methodName
    <*> mapM (directLowerExpr context) arguments
  CLMNEW className arguments ->
    CLMNEW className <$> mapM (directLowerExpr context) arguments
  CLMEFFECT request arguments -> do
    arguments' <- mapM (directLowerExpr context) arguments
    case Map.lookup (requestOperation request) (lowerProviders context) of
      Nothing -> failLowering (MissingEffectProvider
        (lowerFunction context) request)
      Just provider -> do
        hygienicProvider <- freshenExpandedLambda provider
        provider' <- directLowerLambda context hygienicProvider
        pure (normalizeOperationResult request
          (applyCLMLam provider' arguments'))
  CLMENSURE bodyExpr finalizer -> CLMENSURE
    <$> directLowerExpr context bodyExpr
    <*> directLowerExpr context finalizer
  other -> pure other

type Continuation = CLMExpr -> LowerM CLMExpr

identityContinuation :: Continuation
identityContinuation = pure

-- | Reify every operation encountered during strict evaluation.  The
-- continuation argument is the surrounding evaluation context up to the
-- nearest handler boundary.
reifyExpr :: LowerContext -> CLMExpr -> Continuation -> LowerM CLMExpr
reifyExpr context expression continuation = case expression of
  CLMEMPTY -> continuation CLMEMPTY
  CLMERR{} -> pure expression
  CLMID{} -> continuation expression
  CLMLIT{} -> continuation expression
  CLMU{} -> continuation expression
  CLMREF{} -> continuation expression
  CLMMUTARRAY{} -> continuation expression
  CLMPRIMCALL -> continuation CLMPRIMCALL

  CLMLAM lambda -> do
    lowered <- reifyLambda context identityContinuation lambda
    continuation (CLMLAM lowered)

  CLMBIND binder value ->
    reifyExpr context value (continuation . CLMBIND binder)

  -- Immediate lambdas are executable syntax, not latent closure values. Going
  -- through the generic CLMLAM case would reify the body once with identity
  -- and then again with the application continuation, repeatedly revisiting
  -- the tail of desugared action chains.
  CLMAPP (CLMLAM lambda) arguments ->
    reifyList context arguments $ \loweredArguments ->
      reifyAppliedLambda context lambda loweredArguments continuation

  CLMAPP headExpr arguments ->
    reifyExpr context headExpr $ \loweredHead ->
      reifyList context arguments $ \loweredArguments ->
        reifyApplication context loweredHead loweredArguments continuation

  CLMIAP headExpr arguments ->
    reifyExpr context headExpr $ \loweredHead ->
      reifyList context arguments $ \loweredArguments ->
        continuation (CLMIAP loweredHead loweredArguments)

  CLMPAP headExpr arguments ->
    reifyExpr context headExpr $ \loweredHead ->
      reifyList context arguments $ \loweredArguments ->
        continuation (CLMPAP loweredHead loweredArguments)

  CLMCON tag values ->
    reifyList context values (continuation . CLMCON tag)

  CLMTUPLE fields ->
    reifyFields context fields (continuation . CLMTUPLE)

  CLMFieldAccess field value ->
    reifyExpr context value (continuation . CLMFieldAccess field)

  CLMCASE checks bodyExpr ->
    reifyChecks context checks $ \loweredChecks -> do
      loweredBody <- reifyExpr context bodyExpr continuation
      pure (CLMCASE loweredChecks loweredBody)

  CLMPROG values -> reifySequence context values continuation

  CLMTYPED value valueType ->
    reifyExpr context value $ \loweredValue ->
      reifyExpr context valueType $ \loweredType ->
        continuation (CLMTYPED loweredValue loweredType)

  CLMARRAY values ->
    reifyList context values (continuation . CLMARRAY)

  CLMMCALL receiver methodName arguments ->
    reifyExpr context receiver $ \loweredReceiver ->
      reifyList context arguments $ \loweredArguments ->
        continuation (CLMMCALL loweredReceiver methodName loweredArguments)

  CLMSCALL receiver methodName arguments ->
    reifyExpr context receiver $ \loweredReceiver ->
      reifyList context arguments $ \loweredArguments ->
        continuation (CLMSCALL loweredReceiver methodName loweredArguments)

  CLMNEW className arguments ->
    reifyList context arguments (continuation . CLMNEW className)

  CLMEFFECT request arguments ->
    reifyList context arguments (\loweredArguments ->
      case Map.lookup (requestOperation request) (lowerProviders context) of
        Just provider
          | lowerHandlerDepth context == 0
          , not (lambdaHasReifiedRequest provider) -> do
              hygienicProvider <- freshenExpandedLambda provider
              reifyAppliedLambda context hygienicProvider loweredArguments
                (continuation . normalizeOperationResult request)
        _ -> do
          resultName <- freshName "request"
          resumed <- continuation (CLMID resultName)
          pure (CLMREQUEST request loweredArguments
            (CLMLam [(resultName, effectResultCLMType request)] resumed)))

  CLMREQUEST request arguments requestContinuation ->
    reifyList context arguments $ \loweredArguments -> do
      composed <- composeRequestContinuation context requestContinuation continuation
      pure (CLMREQUEST request loweredArguments composed)

  CLMRESUME value ->
    reifyExpr context value (continuation . CLMRESUME)

  CLMHANDLE bodyExpr handler -> do
    bodyTree <- reifyExpr
      context { lowerHandlerDepth = lowerHandlerDepth context + 1 }
      bodyExpr identityContinuation
    handled <- interpretHandler context handler bodyTree
    reifyExpr context handled continuation

  CLMENSURE bodyExpr finalizer -> do
    -- CLMENSURE remains an explicit dynamic-scope boundary until all requests
    -- are discharged.  Handler interpretation knows how to retain it on abort.
    loweredBody <- reifyExpr context bodyExpr identityContinuation
    loweredFinalizer <- reifyExpr context finalizer identityContinuation
    continuation (CLMENSURE loweredBody loweredFinalizer)

reifyLambda :: LowerContext -> Continuation -> CLMLam -> LowerM CLMLam
reifyLambda context continuation = mapLambdaBodiesM
  (\bodyExpr -> reifyExpr context bodyExpr continuation)

reifyApplication :: LowerContext -> CLMExpr -> [CLMExpr] -> Continuation
                 -> LowerM CLMExpr
reifyApplication context loweredHead loweredArguments continuation =
  case loweredHead of
    CLMLAM lambda -> reifyAppliedLambda context lambda loweredArguments continuation
    CLMID functionName
      | Set.member functionName (lowerEffectful context)
      , Just lambda <- Map.lookup functionName (lowerProgram context) ->
          -- Outside a lexical handler, a target provider can discharge the
          -- callee's requests in the callee itself. Preserve the direct call
          -- so ordinary effectful code keeps its normal target ABI and hot
          -- loops do not become trees of runtime continuation closures.
          if lowerHandlerDepth context == 0
            then continuation (CLMAPP loweredHead loweredArguments)
          else if functionName `Prelude.elem` lowerCallStack context
            then case lowerUnhandledPolicy context of
              PreserveUnhandledEffects ->
                continuation (CLMAPP loweredHead loweredArguments)
              RejectUnhandledEffects ->
                failLowering (RecursiveEffectfulCall
                  (lowerFunction context) functionName)
            else do
              hygienicLambda <- freshenExpandedLambda lambda
              reifyAppliedLambda
                context { lowerCallStack = functionName : lowerCallStack context }
                hygienicLambda loweredArguments continuation
    _ -> continuation (CLMAPP loweredHead loweredArguments)

-- A named effectful helper is expanded into the caller so its requests can
-- capture the caller continuation. Alpha-renaming every callee-local lambda
-- binder first prevents a source name reused in the caller from being
-- substituted as though it belonged to the callee.
freshenExpandedLambda :: CLMLam -> LowerM CLMLam
freshenExpandedLambda lambda = do
  renamedBinders <- mapM freshBinder (lambdaBindersList lambda)
  let renames = Map.fromList
        [(oldName, CLMID newName) |
          ((oldName, _), (newName, _)) <-
            Prelude.zip (lambdaBindersList lambda) renamedBinders]
      renameType = simultBetaReduce renames
      binders' = [(newName, renameType binderType) |
        ((_, binderType), (newName, _)) <-
          Prelude.zip (lambdaBindersList lambda) renamedBinders]
      renameBody = simultBetaReduce renames
      renamed = case lambda of
        CLMLam _ bodyExpr -> CLMLam binders' (renameBody bodyExpr)
        CLMLamCases _ alternatives ->
          CLMLamCases binders' (Prelude.map renameBody alternatives)
  mapLambdaBodiesM freshenNestedBinders renamed
  where
    freshBinder (_, binderType) = do
      fresh <- freshName "alpha"
      pure (fresh, binderType)

freshenNestedBinders :: CLMExpr -> LowerM CLMExpr
freshenNestedBinders expression = case expression of
  CLMLAM lambda -> CLMLAM <$> freshenExpandedLambda lambda
  CLMBIND binder value -> CLMBIND binder <$> freshenNestedBinders value
  CLMAPP headExpr arguments -> CLMAPP
    <$> freshenNestedBinders headExpr <*> mapM freshenNestedBinders arguments
  CLMIAP headExpr arguments -> CLMIAP
    <$> freshenNestedBinders headExpr <*> mapM freshenNestedBinders arguments
  CLMPAP headExpr arguments -> CLMPAP
    <$> freshenNestedBinders headExpr <*> mapM freshenNestedBinders arguments
  CLMCON tag values -> CLMCON tag <$> mapM freshenNestedBinders values
  CLMTUPLE fields -> CLMTUPLE <$> mapM
    (mapFieldValue freshenNestedBinders) fields
  CLMFieldAccess field value ->
    CLMFieldAccess field <$> freshenNestedBinders value
  CLMCASE checks bodyExpr -> CLMCASE
    <$> mapM (mapCheckValue freshenNestedBinders) checks
    <*> freshenNestedBinders bodyExpr
  CLMPROG values -> CLMPROG <$> mapM freshenNestedBinders values
  CLMTYPED value valueType -> CLMTYPED
    <$> freshenNestedBinders value <*> freshenNestedBinders valueType
  CLMARRAY values -> CLMARRAY <$> mapM freshenNestedBinders values
  CLMMCALL receiver methodName arguments -> CLMMCALL
    <$> freshenNestedBinders receiver <*> pure methodName
    <*> mapM freshenNestedBinders arguments
  CLMSCALL receiver methodName arguments -> CLMSCALL
    <$> freshenNestedBinders receiver <*> pure methodName
    <*> mapM freshenNestedBinders arguments
  CLMNEW className arguments ->
    CLMNEW className <$> mapM freshenNestedBinders arguments
  CLMEFFECT request arguments ->
    CLMEFFECT request <$> mapM freshenNestedBinders arguments
  CLMREQUEST request arguments continuation -> CLMREQUEST request
    <$> mapM freshenNestedBinders arguments
    <*> freshenExpandedLambda continuation
  CLMRESUME value -> CLMRESUME <$> freshenNestedBinders value
  CLMHANDLE bodyExpr handler -> CLMHANDLE
    <$> freshenNestedBinders bodyExpr <*> freshenNestedHandler handler
  CLMENSURE bodyExpr finalizer -> CLMENSURE
    <$> freshenNestedBinders bodyExpr <*> freshenNestedBinders finalizer
  other -> pure other

freshenNestedHandler :: CLMHandler -> LowerM CLMHandler
freshenNestedHandler handler = do
  lets <- mapM (mapNamedValue freshenNestedBinders) (clmHandlerLets handler)
  operations <- mapM (mapOperationValue freshenNestedBinders)
    (clmHandlerOperations handler)
  returnClause <- mapM (mapNamedValue freshenNestedBinders)
    (clmHandlerReturn handler)
  finalizer <- mapM freshenNestedBinders (clmHandlerFinally handler)
  pure handler
    { clmHandlerLets = lets
    , clmHandlerOperations = operations
    , clmHandlerReturn = returnClause
    , clmHandlerFinally = finalizer
    }

-- Keep the application explicit so strict arguments and handler-local state are
-- evaluated exactly once.  The continuation is pushed into every executable
-- lambda branch.
reifyAppliedLambda :: LowerContext -> CLMLam -> [CLMExpr] -> Continuation
                   -> LowerM CLMExpr
reifyAppliedLambda context lambda arguments continuation = do
  let arity = lambdaArity lambda
  if Prelude.length arguments < arity
    then do
      lowered <- reifyLambda context identityContinuation lambda
      continuation (CLMPAP (CLMLAM lowered) arguments)
    else do
      let (accepted, extra) = Prelude.splitAt arity arguments
          afterResult result
            | Prelude.null extra = continuation result
            | otherwise = reifyApplication context result extra continuation
      case generatedContinuationApplication lambda accepted of
        Just (ordinaryArguments, continuationArgument) -> do
          composedContinuation <- composeContinuationArgument context
            afterResult continuationArgument
          pure (CLMAPP (CLMLAM lambda)
            (ordinaryArguments ++ [composedContinuation]))
        Nothing -> do
          let (specialized, retainedArguments) =
                specializeCallableArguments context lambda accepted
          case sharedCaseResultType specialized of
            Just resultType -> do
              continuationName <- freshName "continuation"
              resultName <- freshName "result"
              continuationBody <- afterResult (CLMID resultName)
              let branchContinuation result = pure
                    (CLMAPP (CLMID continuationName) [result])
              lowered <- reifyLambda context branchContinuation specialized
              let withContinuation = appendLambdaBinder
                    (continuationName, CLMEMPTY) lowered
                  continuationLambda = CLMLam
                    [(resultName, resultType)] continuationBody
              pure (CLMAPP (CLMLAM withContinuation)
                (retainedArguments ++ [CLMLAM continuationLambda]))
            Nothing -> do
              lowered <- reifyLambda context afterResult specialized
              pure (CLMAPP (CLMLAM lowered) retainedArguments)

-- Re-entering a previously reified multi-branch application must compose with
-- its generated continuation argument. Substituting that argument into every
-- branch would recreate the original branch duplication and grow
-- exponentially across nested handlers.
generatedContinuationApplication
  :: CLMLam -> [CLMExpr] -> Maybe ([CLMExpr], CLMExpr)
generatedContinuationApplication lambda arguments =
  case (Prelude.reverse (lambdaBindersList lambda), Prelude.reverse arguments) of
    ((binderName, _):_, continuationArgument:ordinaryReversed)
      | "#$effect_continuation_" `isPrefixOf` binderName
      , isContinuationValue continuationArgument ->
          Just (Prelude.reverse ordinaryReversed, continuationArgument)
    _ -> Nothing
  where
    isContinuationValue CLMLAM{} = True
    isContinuationValue (CLMTYPED value _) = isContinuationValue value
    isContinuationValue _ = False

isCompilerEffectLambda :: CLMLam -> Bool
isCompilerEffectLambda lambda = Prelude.any
  (("#$effect_" `isPrefixOf`) . fst) (lambdaBindersList lambda)

composeContinuationArgument
  :: LowerContext -> Continuation -> CLMExpr -> LowerM CLMExpr
composeContinuationArgument context continuation argument = case argument of
  CLMLAM lambda -> do
    resultName <- freshName "composed_result"
    continuationBody <- continuation (CLMID resultName)
    let composeBody existingBody = CLMAPP
          (CLMLAM (CLMLam [(resultName, CLMEMPTY)] continuationBody))
          [existingBody]
    pure (CLMLAM (mapLambdaBodies composeBody lambda))
  CLMTYPED value valueType -> do
    composed <- composeContinuationArgument context continuation value
    pure (CLMTYPED composed valueType)
  _ -> reifyExpr context argument continuation

-- Retain the explicit application (and therefore strict, exactly-once argument
-- evaluation), while exposing statically known function arguments inside the
-- body to selective effect CPS. This is the higher-order counterpart of
-- expanding a named effectful helper.
specializeCallableArguments
  :: LowerContext -> CLMLam -> [CLMExpr] -> (CLMLam, [CLMExpr])
specializeCallableArguments context lambda arguments =
  let pairs = Prelude.zip (lambdaBindersList lambda) arguments
      staticPairs = [(fst binder, argument) |
        (binder, argument) <- pairs, isStaticCallable argument]
      retainedPairs = [(binder, argument) |
        (binder, argument) <- pairs, not (isStaticCallable argument)]
      specialized = Prelude.foldl specialize lambda staticPairs
      retainedLambda = replaceLambdaBinders
        (Prelude.map fst retainedPairs) specialized
  in (retainedLambda, Prelude.map snd retainedPairs)
  where
    specialize current (binder, argument) =
      mapLambdaBodies (betaReduceCLM (binder, argument)) current
    isStaticCallable CLMLAM{} = True
    isStaticCallable (CLMID name) = Map.member name (lowerProgram context)
    isStaticCallable (CLMTYPED value _) = isStaticCallable value
    isStaticCallable _ = False

lambdaBindersList :: CLMLam -> [CLMVar]
lambdaBindersList (CLMLam binders _) = binders
lambdaBindersList (CLMLamCases binders _) = binders

replaceLambdaBinders :: [CLMVar] -> CLMLam -> CLMLam
replaceLambdaBinders binders (CLMLam _ bodyExpr) = CLMLam binders bodyExpr
replaceLambdaBinders binders (CLMLamCases _ alternatives) =
  CLMLamCases binders alternatives

appendLambdaBinder :: CLMVar -> CLMLam -> CLMLam
appendLambdaBinder binder (CLMLam binders bodyExpr) =
  CLMLam (binders ++ [binder]) bodyExpr
appendLambdaBinder binder (CLMLamCases binders alternatives) =
  CLMLamCases (binders ++ [binder]) alternatives

-- A shared continuation avoids copying the remaining computation into every
-- pattern branch. We only perform this rewrite when all alternatives have one
-- concrete runtime result representation.
sharedCaseResultType :: CLMLam -> Maybe CLMExpr
sharedCaseResultType (CLMLamCases binders alternatives) = do
  firstType <- case alternatives of
    first:_ -> expressionRuntimeType (Map.fromList binders) first
    [] -> Nothing
  remaining <- mapM (expressionRuntimeType (Map.fromList binders))
    (Prelude.drop 1 alternatives)
  if Prelude.all (== firstType) remaining then Just firstType else Nothing
sharedCaseResultType _ = Nothing

expressionRuntimeType :: HashMap Name CLMExpr -> CLMExpr -> Maybe CLMExpr
expressionRuntimeType scope expression = case expression of
  CLMCASE _ bodyExpr -> expressionRuntimeType scope bodyExpr
  CLMTYPED _ valueType -> Just valueType
  CLMLIT literal -> CLMID <$> litTypeName literal
  CLMID name -> Map.lookup name scope
  CLMEFFECT request _ -> Just (effectResultCLMType request)
  CLMREQUEST request _ _ -> Just (effectResultCLMType request)
  CLMCON (ConsTag constructorName _) _ -> constructorType constructorName
  CLMTUPLE [] -> Just (CLMID "Unit")
  CLMPROG values -> case Prelude.reverse values of
    value:_ -> expressionRuntimeType scope value
    [] -> Just (CLMID "Unit")
  CLMENSURE bodyExpr _ -> expressionRuntimeType scope bodyExpr
  _ -> Nothing
  where
    constructorType "True" = Just (CLMID "Bool")
    constructorType "False" = Just (CLMID "Bool")
    constructorType "Unit" = Just (CLMID "Unit")
    constructorType _ = Nothing

mapLambdaBodies :: (CLMExpr -> CLMExpr) -> CLMLam -> CLMLam
mapLambdaBodies transform lambda = case lambda of
  CLMLam binders bodyExpr -> CLMLam binders (transform bodyExpr)
  CLMLamCases binders alternatives ->
    CLMLamCases binders (Prelude.map transform alternatives)

reifyList :: LowerContext -> [CLMExpr] -> ([CLMExpr] -> LowerM CLMExpr)
          -> LowerM CLMExpr
reifyList context = go []
  where
    go reversed [] next = next (Prelude.reverse reversed)
    go reversed (value:rest) next =
      reifyExpr context value $ \lowered -> go (lowered:reversed) rest next

reifyFields :: LowerContext -> [(Maybe Name, CLMExpr)]
            -> ([(Maybe Name, CLMExpr)] -> LowerM CLMExpr) -> LowerM CLMExpr
reifyFields context = go []
  where
    go reversed [] next = next (Prelude.reverse reversed)
    go reversed ((label, value):rest) next =
      reifyExpr context value $ \lowered ->
        go ((label, lowered):reversed) rest next

reifyChecks :: LowerContext -> [CLMPatternCheck]
            -> ([CLMPatternCheck] -> LowerM CLMExpr) -> LowerM CLMExpr
reifyChecks context = go []
  where
    go reversed [] next = next (Prelude.reverse reversed)
    go reversed (check:rest) next = case check of
      CLMCheckTag tag value -> reifyExpr context value $ \lowered ->
        go (CLMCheckTag tag lowered:reversed) rest next
      CLMCheckLit literal value -> reifyExpr context value $ \lowered ->
        go (CLMCheckLit literal lowered:reversed) rest next

reifySequence :: LowerContext -> [CLMExpr] -> Continuation -> LowerM CLMExpr
reifySequence _ [] continuation = continuation CLMEMPTY
reifySequence context [value] continuation = reifyExpr context value continuation
reifySequence context (value:rest) continuation =
  reifyExpr context value (\_ -> reifySequence context rest continuation)

composeRequestContinuation :: LowerContext -> CLMLam -> Continuation -> LowerM CLMLam
composeRequestContinuation context requestContinuation continuation =
  mapLambdaBodiesM (\bodyExpr -> reifyExpr context bodyExpr continuation)
    requestContinuation

-- | Interpret one lexical deep handler.  Normal returns use the optional return
-- arm.  An operation arm itself is outside the handler; only an explicit
-- resumption reinstalls it around the captured continuation.
interpretHandler :: LowerContext -> CLMHandler -> CLMExpr -> LowerM CLMExpr
interpretHandler context handler bodyTree = do
  interpreted <- interpretHandlerCore context handler bodyTree
  withFinalizer <- case clmHandlerFinally handler of
    Nothing -> pure interpreted
    Just finalizer -> do
      loweredFinalizer <- reifyExpr context finalizer identityContinuation
      pure (CLMENSURE interpreted loweredFinalizer)
  pure (bindHandlerLets handler withFinalizer)

interpretHandlerCore :: LowerContext -> CLMHandler -> CLMExpr -> LowerM CLMExpr
interpretHandlerCore context handler = go
  where
    go expression = case expression of
      CLMREQUEST request arguments requestContinuation
        | requestMatches handler request -> handleRequest request arguments requestContinuation
        | isCoreSequenceRequest request -> do
            arguments' <- mapM interpretSequenceArgument arguments
            continuation' <- mapLambdaBodiesM go requestContinuation
            pure (CLMREQUEST request arguments' continuation')
        | otherwise -> do
            continuation' <- mapLambdaBodiesM go requestContinuation
            pure (CLMREQUEST request arguments continuation')

      CLMAPP (CLMLAM lambda) arguments -> do
        arguments' <- mapM interpretSharedArgument arguments
        lambda' <- mapLambdaBodiesM go lambda
        pure (CLMAPP (CLMLAM lambda') arguments')

      application@(CLMAPP headExpr arguments)
        | hasReifiedRequest application -> do
            headExpr' <- interpretStrictOperand headExpr
            arguments' <- mapM interpretStrictOperand arguments
            pure (CLMAPP headExpr' arguments')

      CLMLAM lambda
        | isCompilerEffectLambda lambda ->
            CLMLAM <$> mapLambdaBodiesM go lambda

      CLMCASE checks bodyExpr -> CLMCASE checks <$> go bodyExpr

      CLMENSURE bodyExpr finalizer ->
        CLMENSURE <$> go bodyExpr <*> go finalizer

      CLMRESUME{} -> failLowering (EscapedResumption (clmHandlerName handler))

      _ -> applyHandlerReturn context handler expression

    -- Shared continuation composition can place a reified request beneath an
    -- administrative immediate-lambda argument. Inspect only arguments that
    -- actually contain requests; ordinary closure values remain latent and
    -- do not accidentally capture the surrounding handler.
    interpretSharedArgument argument
      | hasReifiedRequest argument = do
          normalized <- reifyExpr context argument identityContinuation
          go normalized
      | otherwise = pure argument

    interpretStrictOperand operand
      | hasReifiedRequest operand = do
          normalized <- reifyExpr context operand identityContinuation
          go normalized
      | otherwise = pure operand

    -- Action desugaring carries the rest of the direct-style computation in
    -- Sequence's function argument. Forwarding Sequence through an unrelated
    -- deep handler must therefore keep that compiler continuation in the
    -- handler scope, just as an ordinary request continuation would be.
    interpretSequenceArgument argument = case argument of
      CLMLAM lambda -> CLMLAM <$> mapLambdaBodiesM go lambda
      CLMTYPED value valueType -> CLMTYPED
        <$> interpretSequenceArgument value <*> pure valueType
      _ -> pure argument

    handleRequest request arguments requestContinuation =
      case Prelude.lookup (requestOperation request) (clmHandlerOperations handler) of
        Nothing -> failLowering (MissingHandlerOperation
          (clmHandlerName handler) (requestOperation request))
        Just CLMPRIMCALL ->
          case Map.lookup (requestOperation request) (lowerProviders context) of
            Nothing -> failLowering (InvalidHandlerOperation
              (clmHandlerName handler) (requestOperation request)
              "intrinsic operation has no provider for the selected target")
            Just provider -> do
              providerTree <- reifyAppliedLambda context provider arguments $ \result ->
                pure (applyCLMLam requestContinuation
                  [normalizeOperationResult request result])
              resolveProviders context Set.empty providerTree >>= go
        Just implementation -> do
          clause <- case implementation of
            CLMLAM lambda -> reifyAppliedLambda context lambda arguments identityContinuation
            other -> if Prelude.null arguments
              then reifyExpr context other identityContinuation
              else failLowering (InvalidHandlerOperation
                (clmHandlerName handler) (requestOperation request)
                "operation implementation is not callable")
          expandResumptions context handler requestContinuation clause

requestMatches :: CLMHandler -> EffectRequest -> Bool
requestMatches handler request =
  Prelude.any ((== requestOperation request) . fst) (clmHandlerOperations handler)
    && equivalentEffectType (clmHandlerEffect handler) (requestEffectType request)

isCoreSequenceRequest :: EffectRequest -> Bool
isCoreSequenceRequest request =
  operationEffect operation == "Sequence"
    && operationName operation `Prelude.elem` ["effectBind", "effectSeq"]
  where
    operation = requestOperation request

equivalentEffectType :: Expr -> Expr -> Bool
equivalentEffectType left right = strip left == strip right
  where
    strip (Typed value _) = strip value
    strip (LevelConstrained _ value) = strip value
    strip value = value

applyHandlerReturn :: LowerContext -> CLMHandler -> CLMExpr -> LowerM CLMExpr
applyHandlerReturn context handler value = case clmHandlerReturn handler of
  Nothing -> pure value
  Just (binder, bodyExpr) ->
    reifyExpr context (betaReduceCLM (binder, value) bodyExpr) identityContinuation

expandResumptions :: LowerContext -> CLMHandler -> CLMLam -> CLMExpr -> LowerM CLMExpr
expandResumptions context handler requestContinuation = expand
  where
    expand expression = case expression of
      CLMRESUME value -> do
        let resumed = applyCLMLam requestContinuation [value]
        interpretHandlerCore context handler resumed
      CLMLAM lambda -> CLMLAM <$> mapLambdaBodiesM expand lambda
      CLMBIND binder value -> CLMBIND binder <$> expand value
      CLMAPP headExpr arguments -> CLMAPP <$> expand headExpr <*> mapM expand arguments
      CLMIAP headExpr arguments -> CLMIAP <$> expand headExpr <*> mapM expand arguments
      CLMPAP headExpr arguments -> CLMPAP <$> expand headExpr <*> mapM expand arguments
      CLMCON tag values -> CLMCON tag <$> mapM expand values
      CLMTUPLE fields -> CLMTUPLE <$> mapM (mapFieldValue expand) fields
      CLMFieldAccess field value -> CLMFieldAccess field <$> expand value
      CLMCASE checks bodyExpr -> CLMCASE <$> mapM (mapCheckValue expand) checks <*> expand bodyExpr
      CLMPROG values -> CLMPROG <$> mapM expand values
      CLMTYPED value valueType -> CLMTYPED <$> expand value <*> expand valueType
      CLMARRAY values -> CLMARRAY <$> mapM expand values
      CLMMCALL receiver methodName arguments ->
        CLMMCALL <$> expand receiver <*> pure methodName <*> mapM expand arguments
      CLMSCALL receiver methodName arguments ->
        CLMSCALL <$> expand receiver <*> pure methodName <*> mapM expand arguments
      CLMNEW className arguments -> CLMNEW className <$> mapM expand arguments
      CLMEFFECT request arguments -> CLMEFFECT request <$> mapM expand arguments
      CLMREQUEST request arguments continuation -> CLMREQUEST request
        <$> mapM expand arguments <*> mapLambdaBodiesM expand continuation
      CLMHANDLE bodyExpr nested -> CLMHANDLE <$> expand bodyExpr <*> expandHandler nested
      CLMENSURE bodyExpr finalizer -> CLMENSURE <$> expand bodyExpr <*> expand finalizer
      other -> pure other

    expandHandler nested = do
      lets <- mapM (mapNamedValue expand) (clmHandlerLets nested)
      operations <- mapM (mapOperationValue expand) (clmHandlerOperations nested)
      returnClause <- mapM (mapNamedValue expand) (clmHandlerReturn nested)
      finalizer <- mapM expand (clmHandlerFinally nested)
      pure nested
        { clmHandlerLets = lets
        , clmHandlerOperations = operations
        , clmHandlerReturn = returnClause
        , clmHandlerFinally = finalizer
        }

-- | Target providers implement one operation result and automatically continue
-- the request.  This is distinct from a user handler operation arm, which may
-- abort or explicitly resume.
resolveProviders :: LowerContext -> Set EffectOperationId -> CLMExpr -> LowerM CLMExpr
resolveProviders context active expression = case expression of
  CLMREQUEST request arguments requestContinuation ->
    case Map.lookup (requestOperation request) (lowerProviders context) of
      Just provider
        | Set.member (requestOperation request) active
        , not (isCoreSequenceRequest request) ->
            failLowering (ProviderCycle (requestOperation request))
        | otherwise -> do
            let active'
                  | isCoreSequenceRequest request = active
                  | otherwise = Set.insert (requestOperation request) active
                appliedProvider = applyCLMLam provider arguments
            providerTree <- reifyExpr context appliedProvider identityContinuation
            resolvedProvider <- resolveProviders context active' providerTree
            resultName <- freshName "provider"
            let continuationTree = applyCLMLam requestContinuation
                  [CLMID resultName]
            resolvedContinuation <- resolveProviders context active continuationTree
            pure (CLMAPP
              (CLMLAM (CLMLam
                [(resultName, effectResultCLMType request)]
                resolvedContinuation))
              [normalizeOperationResult request resolvedProvider])
      Nothing -> case lowerUnhandledPolicy context of
        PreserveUnhandledEffects -> do
          continuation' <- mapLambdaBodiesM
            (resolveProviders context active) requestContinuation
          pure (CLMREQUEST request arguments continuation')
        RejectUnhandledEffects -> failLowering
          (MissingEffectProvider (lowerFunction context) request)

  CLMLAM lambda -> CLMLAM <$>
    mapLambdaBodiesM (resolveProviders context active) lambda
  CLMAPP headExpr arguments -> CLMAPP
    <$> resolvePotentialRequest headExpr
    <*> mapM resolvePotentialRequest arguments
  CLMIAP headExpr arguments -> CLMIAP
    <$> resolvePotentialRequest headExpr
    <*> mapM resolvePotentialRequest arguments
  CLMPAP headExpr arguments -> CLMPAP
    <$> resolvePotentialRequest headExpr
    <*> mapM resolvePotentialRequest arguments
  CLMCASE checks bodyExpr ->
    CLMCASE
      <$> mapM (mapCheckValue resolveLatent) checks
      <*> resolveProviders context active bodyExpr
  CLMENSURE bodyExpr finalizer -> CLMENSURE
    <$> resolveProviders context active bodyExpr
    <*> resolveProviders context active finalizer
  CLMRESUME{} -> failLowering (EscapedResumption (lowerFunction context))
  other -> pure other
  where
    -- Reification places executable requests on the surrounding spine. Values
    -- need only expose latent requests in closure bodies; resolving every
    -- ordinary child here would repeatedly walk the complete CPS tree.
    resolveLatent value = case value of
      CLMLAM lambda -> CLMLAM <$>
        mapLambdaBodiesM (resolveProviders context active) lambda
      CLMTYPED inner valueType -> CLMTYPED
        <$> resolveLatent inner <*> pure valueType
      _ -> pure value

    resolvePotentialRequest value
      | hasReifiedRequest value = resolveProviders context active value
      | otherwise = resolveLatent value

bindHandlerLets :: CLMHandler -> CLMExpr -> CLMExpr
bindHandlerLets handler bodyExpr =
  Prelude.foldr bindOne bodyExpr (clmHandlerLets handler)
  where
    bindOne (binder, value) bodyExpr =
      CLMAPP (CLMLAM (CLMLam [(binder, CLMEMPTY)] bodyExpr)) [value]

effectResultCLMType :: EffectRequest -> CLMExpr
effectResultCLMType request = typeExprToCLM (requestResultType request)

-- A target provider may use its platform's void ABI for a Unit-returning
-- operation. The semantic continuation still receives Tulam's Unit value.
-- Sequencing preserves the provider's observable work and prevents a void
-- operand from leaking into closure or tuple arguments.
normalizeOperationResult :: EffectRequest -> CLMExpr -> CLMExpr
normalizeOperationResult request providerResult
  | isUnitType (requestResultType request) = CLMPROG
      [providerResult, CLMCON (ConsTag "Unit" 0) []]
  | otherwise = providerResult
  where
    isUnitType expression = case expression of
      Id "Unit" -> True
      Typed value _ -> isUnitType value
      LevelConstrained _ value -> isUnitType value
      _ -> False

typeExprToCLM :: Expr -> CLMExpr
typeExprToCLM expression = case expression of
  Id name -> CLMID name
  App headExpr arguments -> CLMAPP (typeExprToCLM headExpr)
    (Prelude.map typeExprToCLM arguments)
  Typed value _ -> typeExprToCLM value
  LevelConstrained _ value -> typeExprToCLM value
  U level -> CLMU level
  _ -> CLMEMPTY

lambdaArity :: CLMLam -> Int
lambdaArity (CLMLam binders _) = Prelude.length binders
lambdaArity (CLMLamCases binders _) = Prelude.length binders

mapLambdaBodiesM :: (CLMExpr -> LowerM CLMExpr) -> CLMLam -> LowerM CLMLam
mapLambdaBodiesM transform lambda = case lambda of
  CLMLam binders bodyExpr -> CLMLam binders <$> transform bodyExpr
  CLMLamCases binders alternatives ->
    CLMLamCases binders <$> mapM transform alternatives

mapFieldValue :: Monad m => (a -> m b) -> (label, a) -> m (label, b)
mapFieldValue transform (label, value) = (label,) <$> transform value

mapNamedValue :: Monad m => (a -> m b) -> (Name, a) -> m (Name, b)
mapNamedValue = mapFieldValue

mapOperationValue
  :: Monad m
  => (a -> m b)
  -> (EffectOperationId, a)
  -> m (EffectOperationId, b)
mapOperationValue = mapFieldValue

mapCheckValue
  :: Monad m
  => (CLMExpr -> m CLMExpr)
  -> CLMPatternCheck
  -> m CLMPatternCheck
mapCheckValue transform check = case check of
  CLMCheckTag tag value -> CLMCheckTag tag <$> transform value
  CLMCheckLit literal value -> CLMCheckLit literal <$> transform value

freshName :: String -> LowerM Name
freshName stem = do
  counter <- get
  put (counter + 1)
  pure ("#$effect_" ++ stem ++ "_" ++ show counter)

failLowering :: EffectLoweringError -> LowerM a
failLowering = lift . Left

traverseWithKeyEither
  :: Hashable key
  => (key -> value -> Either err result)
  -> HashMap key value
  -> Either err (HashMap key result)
traverseWithKeyEither transform = foldM step Map.empty . Map.toList
  where
    step accumulated (key, value) = do
      result <- transform key value
      pure (Map.insert key result accumulated)

-- | Conservative closure used only to decide which calls need selective
-- expansion.  Indirect calls are considered effectful because their latent row
-- has already been checked before CLM erasure.
effectfulClosure :: HashMap Name CLMLam -> Set Name
effectfulClosure program = fixedPoint initial
  where
    initial = Set.fromList
      [name | (name, lambda) <- Map.toList program, lambdaHasDirectEffect program lambda]
    fixedPoint current =
      let next = Set.union current $ Set.fromList
            [ name
            | (name, lambda) <- Map.toList program
            , Prelude.any (`Set.member` current) (lambdaDirectCalls lambda)
            ]
      in if next == current then current else fixedPoint next

lambdaHasDirectEffect :: HashMap Name CLMLam -> CLMLam -> Bool
lambdaHasDirectEffect program lambda =
  Prelude.any (go (lambdaBinders lambda)) (lambdaBodies lambda)
  where
    go locals expression = case expression of
      CLMEFFECT{} -> True
      CLMREQUEST{} -> True
      CLMHANDLE{} -> True
      CLMRESUME{} -> True
      CLMMCALL{} -> True
      CLMSCALL{} -> True
      CLMAPP (CLMID name) _ ->
        Set.member name locals || anyChildren locals expression
      CLMIAP{} -> anyChildren locals expression
      CLMLAM lambda -> anyLambdaBody (go (Set.union locals (lambdaBinders lambda))) lambda
      _ -> anyChildren locals expression

    anyChildren locals expression = Prelude.any (go locals) (expressionChildren expression)

lambdaDirectCalls :: CLMLam -> [Name]
lambdaDirectCalls = concatLambdaBodies collect
  where
    collect expression = case expression of
      CLMAPP (CLMID name) arguments -> name : Prelude.concatMap collect arguments
      CLMLAM lambda -> lambdaDirectCalls lambda
      _ -> Prelude.concatMap collect (expressionChildren expression)

anyLambdaBody :: (CLMExpr -> Bool) -> CLMLam -> Bool
anyLambdaBody predicate (CLMLam _ bodyExpr) = predicate bodyExpr
anyLambdaBody predicate (CLMLamCases _ alternatives) = Prelude.any predicate alternatives

concatLambdaBodies :: (CLMExpr -> [a]) -> CLMLam -> [a]
concatLambdaBodies collect (CLMLam _ bodyExpr) = collect bodyExpr
concatLambdaBodies collect (CLMLamCases _ alternatives) =
  Prelude.concatMap collect alternatives

lambdaBinders :: CLMLam -> Set Name
lambdaBinders (CLMLam binders _) = Set.fromList (Prelude.map fst binders)
lambdaBinders (CLMLamCases binders _) = Set.fromList (Prelude.map fst binders)

expressionChildren :: CLMExpr -> [CLMExpr]
expressionChildren expression = case expression of
  CLMLAM lambda -> lambdaBodies lambda
  CLMBIND _ value -> [value]
  CLMAPP headExpr arguments -> headExpr : arguments
  CLMIAP headExpr arguments -> headExpr : arguments
  CLMPAP headExpr arguments -> headExpr : arguments
  CLMCON _ values -> values
  CLMTUPLE fields -> Prelude.map snd fields
  CLMFieldAccess _ value -> [value]
  CLMCASE checks bodyExpr -> Prelude.map checkValue checks ++ [bodyExpr]
  CLMPROG values -> values
  CLMTYPED value valueType -> [value, valueType]
  CLMARRAY values -> values
  CLMMCALL receiver _ arguments -> receiver : arguments
  CLMSCALL receiver _ arguments -> receiver : arguments
  CLMNEW _ arguments -> arguments
  CLMEFFECT _ arguments -> arguments
  CLMREQUEST _ arguments continuation -> arguments ++ lambdaBodies continuation
  CLMRESUME value -> [value]
  CLMHANDLE bodyExpr handler -> bodyExpr
    : Prelude.map snd (clmHandlerLets handler)
    ++ Prelude.map snd (clmHandlerOperations handler)
    ++ maybe [] (pure . snd) (clmHandlerReturn handler)
    ++ maybe [] pure (clmHandlerFinally handler)
  CLMENSURE bodyExpr finalizer -> [bodyExpr, finalizer]
  _ -> []

hasReifiedRequest :: CLMExpr -> Bool
hasReifiedRequest expression = case expression of
  CLMREQUEST{} -> True
  CLMEFFECT{} -> True
  _ -> Prelude.any hasReifiedRequest (expressionChildren expression)

lambdaHasReifiedRequest :: CLMLam -> Bool
lambdaHasReifiedRequest = Prelude.any hasReifiedRequest . lambdaBodies

lambdaBodies :: CLMLam -> [CLMExpr]
lambdaBodies (CLMLam _ bodyExpr) = [bodyExpr]
lambdaBodies (CLMLamCases _ alternatives) = alternatives

checkValue :: CLMPatternCheck -> CLMExpr
checkValue (CLMCheckTag _ value) = value
checkValue (CLMCheckLit _ value) = value

markResumptionCalls :: CLMExpr -> CLMExpr
markResumptionCalls = traverseCLMExpr mark
  where
    mark (CLMAPP (CLMID "resume") [value]) = CLMRESUME value
    mark (CLMIAP (CLMID "resume") [value]) = CLMRESUME value
    mark expression = expression

residualEffectRequests :: HashMap Name CLMLam -> [(Name, EffectRequest)]
residualEffectRequests program =
  [ (name, request)
  | (name, lambda) <- Map.toList program
  , request <- concatLambdaBodies collect lambda
  ]
  where
    collect expression = case expression of
      CLMEFFECT request arguments -> request : Prelude.concatMap collect arguments
      CLMREQUEST request arguments continuation -> request
        : Prelude.concatMap collect arguments
        ++ concatLambdaBodies collect continuation
      _ -> Prelude.concatMap collect (expressionChildren expression)

firstEscapedResume :: CLMLam -> Maybe CLMExpr
firstEscapedResume lambda = case concatLambdaBodies collect lambda of
  value:_ -> Just value
  [] -> Nothing
  where
    collect expression@CLMRESUME{} = [expression]
    collect expression = Prelude.concatMap collect (expressionChildren expression)

renderEffectLoweringError :: EffectLoweringError -> String
renderEffectLoweringError loweringError = case loweringError of
  RecursiveEffectfulCall owner callee ->
    "effectful recursion from '" ++ owner ++ "' through '" ++ callee
      ++ "' requires the recursive CPS calling convention"
  MissingEffectProvider owner request ->
    "function '" ++ owner ++ "' has no selected provider for effect operation "
      ++ effectOperationKey (requestOperation request)
      ++ " (row label '" ++ requestRowLabel request ++ "')"
  MissingHandlerOperation handlerName operation ->
    "handler '" ++ handlerName ++ "' has no implementation for "
      ++ effectOperationKey operation
  InvalidHandlerOperation handlerName operation reason ->
    "handler '" ++ handlerName ++ "' cannot lower "
      ++ effectOperationKey operation ++ ": " ++ reason
  EscapedResumption handlerName ->
    "a scoped resumption escaped effect lowering in '" ++ handlerName ++ "'"
  ProviderCycle operation ->
    "target provider for " ++ effectOperationKey operation
      ++ " recursively requests the same operation"
