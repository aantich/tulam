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
  , lowerEffectProgram
  , lowerEffectProgramFrom
  , markResumptionCalls
  , residualEffectRequests
  , renderEffectLoweringError
  ) where

import Control.Monad (foldM)
import Control.Monad.State.Strict (StateT, evalStateT, get, modify, put)
import Control.Monad.Trans.Class (lift)
import Data.Graph (SCC(..), stronglyConnComp)
import qualified Data.HashMap.Strict as Map
import Data.HashMap.Strict (HashMap)
import Data.Hashable (Hashable)
import Data.List (isPrefixOf, sort)
import qualified Data.Set as Set
import Data.Set (Set)

import CLM
import EffectCore
import Surface (ConsTag(..), Expr(..), Literal(..), Name, litTypeName)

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
  , lowerRecursiveWorker :: Maybe RecursiveWorker
  , lowerRecursiveAbort :: Maybe Name
  }

data RecursiveWorker = RecursiveWorker
  { recursiveWorkerSelf :: Name
  , recursiveWorkerTags :: HashMap Name Int
  , recursiveWorkerReturn :: Maybe (Name, CLMExpr)
  }

type LowerM = StateT Int (Either EffectLoweringError)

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
          , lowerRecursiveWorker = Nothing
          , lowerRecursiveAbort = Nothing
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
                , lowerRecursiveWorker = Nothing
                , lowerRecursiveAbort = Nothing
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
  CLMVECTOR values -> CLMVECTOR <$> mapM (directLowerExpr context) values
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

  CLMVECTOR values ->
    reifyList context values (continuation . CLMVECTOR)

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
    worker <- prepareRecursiveWorker context handler bodyExpr
    let handledContext = context
          { lowerHandlerDepth = lowerHandlerDepth context + 1
          , lowerRecursiveWorker = fmap fst worker
          }
    bodyTree <- reifyExpr handledContext bodyExpr identityContinuation
    handled <- interpretHandler context handler worker bodyTree
    if hasReifiedRequest handled || not (hasAdministrativeContinuation handled)
      then
        -- Residual requests remain in CPS form so an enclosing handler can
        -- resume or abort them together with precisely their current
        -- computation continuation.
        reifyExpr context handled continuation
      else do
        -- Once this installation has discharged every request, its caller is
        -- outside the dynamic handler. Keep that caller behind an explicit
        -- result boundary: an abort handled here skips the internal captured
        -- continuation, then returns its transformed result across the
        -- boundary exactly once.
        resultName <- freshName "handler_result"
        continued <- continuation (CLMID resultName)
        let resultType = case handlerBoundaryResultType resultName continued of
              Just checkedType -> checkedType
              Nothing -> case expressionRuntimeType Map.empty handled of
                Just inferredType -> inferredType
                Nothing -> CLMEMPTY
        pure (CLMAPP
          (CLMLAM (CLMLam [(resultName, resultType)] continued))
          [handled])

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
  case callableHead loweredHead of
    CLMLAM lambda -> reifyAppliedLambda context lambda loweredArguments continuation
    CLMID functionName
      | Set.member functionName (lowerEffectful context)
      , Just lambda <- Map.lookup functionName (lowerProgram context) ->
          case lowerRecursiveWorker context of
            Just worker
              | Just functionTag <- Map.lookup functionName
                    (recursiveWorkerTags worker)
              , not (Prelude.any (isStaticCallableArgument context)
                    loweredArguments)
              , Prelude.length loweredArguments == lambdaArity lambda ->
                  reifyWorkerApplication context worker functionTag lambda
                    loweredArguments continuation
            _ -> expandNamedEffectfulCall context loweredHead loweredArguments
              continuation functionName lambda
    _ -> continuation (CLMAPP loweredHead loweredArguments)
  where
    -- RuntimeCore keeps checked type annotations around callable values.
    -- They are metadata, not an opaque call boundary: lexical handlers still
    -- need to see and selectively expand the referenced effectful function.
    callableHead (CLMTYPED value _) = callableHead value
    callableHead value = value

expandNamedEffectfulCall
  :: LowerContext -> CLMExpr -> [CLMExpr] -> Continuation -> Name -> CLMLam
  -> LowerM CLMExpr
expandNamedEffectfulCall context loweredHead loweredArguments continuation
    functionName lambda =
  -- Outside a lexical handler, a target provider can discharge the callee's
  -- requests in the callee itself. Preserve the direct call so ordinary
  -- effectful code keeps its normal target ABI.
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

reifyWorkerApplication
  :: LowerContext -> RecursiveWorker -> Int -> CLMLam -> [CLMExpr] -> Continuation
  -> LowerM CLMExpr
reifyWorkerApplication context worker functionTag lambda arguments continuation = do
  resultName <- freshName "worker_result"
  let resultType = maybe CLMEMPTY id (lambdaResultCLMType lambda)
  continuationBody <- continuation (CLMID resultName)
  successBody <- case lowerRecursiveAbort context of
    Just _ -> pure continuationBody
    Nothing -> applyWorkerReturn context worker continuationBody
  abortArgument <- case lowerRecursiveAbort context of
    Just abortName -> pure (CLMID abortName)
    Nothing -> do
      abortResultName <- freshName "worker_abort_result"
      pure (CLMLAM (CLMLam [(abortResultName, resultType)]
        (CLMID abortResultName)))
  let payload = CLMTUPLE [(Nothing, argument) | argument <- arguments]
      continuationValue = CLMLAM (CLMLam [(resultName, resultType)]
        successBody)
  pure (CLMAPP (CLMID (recursiveWorkerSelf worker))
    [ CLMLIT (LInt functionTag)
    , payload
    , continuationValue
    , abortArgument
    ])

applyWorkerReturn
  :: LowerContext -> RecursiveWorker -> CLMExpr -> LowerM CLMExpr
applyWorkerReturn context worker value = case recursiveWorkerReturn worker of
  Nothing -> pure value
  Just (binder, bodyExpr) ->
    reifyExpr context (betaReduceCLM (binder, value) bodyExpr)
      identityContinuation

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
  CLMVECTOR values -> CLMVECTOR <$> mapM freshenNestedBinders values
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
        Just (_, ordinaryArguments, continuationArgument) -> do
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
  :: CLMLam -> [CLMExpr] -> Maybe (Name, [CLMExpr], CLMExpr)
generatedContinuationApplication lambda arguments =
  case (Prelude.reverse (lambdaBindersList lambda), Prelude.reverse arguments) of
    ((binderName, _):_, continuationArgument:ordinaryReversed)
      | "#$effect_continuation_" `isPrefixOf` binderName
      , isContinuationValue continuationArgument ->
          Just (binderName, Prelude.reverse ordinaryReversed,
            continuationArgument)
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
        (binder, argument) <- pairs,
        isStaticCallableArgument context argument]
      retainedPairs = [(binder, argument) |
        (binder, argument) <- pairs,
        not (isStaticCallableArgument context argument)]
      specialized = Prelude.foldl specialize lambda staticPairs
      retainedLambda = replaceLambdaBinders
        (Prelude.map fst retainedPairs) specialized
  in (retainedLambda, Prelude.map snd retainedPairs)
  where
    specialize current (binder, argument) =
      mapLambdaBodies (betaReduceCLM (binder, argument)) current

isStaticCallableArgument :: LowerContext -> CLMExpr -> Bool
isStaticCallableArgument _ CLMLAM{} = True
isStaticCallableArgument context (CLMID name) =
  Map.member name (lowerProgram context)
isStaticCallableArgument context (CLMTYPED value _) =
  isStaticCallableArgument context value
isStaticCallableArgument _ _ = False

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
  CLMAPP (CLMLAM lambda) _ -> lambdaResultCLMType lambda
  CLMCASE _ bodyExpr -> expressionRuntimeType scope bodyExpr
  CLMTYPED _ valueType -> Just valueType
  CLMLIT literal -> CLMID <$> litTypeName literal
  CLMID name -> Map.lookup name scope
  CLMEFFECT request _ -> Just (effectResultCLMType request)
  CLMREQUEST _ _ continuation -> lambdaResultCLMType continuation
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

-- Stage-R wraps every handled expression in its checked result annotation.
-- Reification places that annotation in the outside continuation, so recover
-- it here for the explicit dynamic-scope result binder. This keeps provider
-- layout and ownership selection typed without teaching shared effect lowering
-- any target representation.
handlerBoundaryResultType :: Name -> CLMExpr -> Maybe CLMExpr
handlerBoundaryResultType resultName = findType
  where
    findType expression = case expression of
      CLMTYPED (CLMID name) valueType
        | name == resultName -> Just valueType
      _ -> firstJust (Prelude.map findType (expressionChildren expression))

    firstJust [] = Nothing
    firstJust (candidate:rest) = case candidate of
      Just value -> Just value
      Nothing -> firstJust rest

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
reifySequence context (CLMBIND binder value:rest) continuation =
  reifyExpr context value $ \loweredValue -> do
    loweredRest <- reifySequence context rest continuation
    pure (CLMPROG [CLMBIND binder loweredValue, loweredRest])
reifySequence context (value:rest) continuation =
  reifyExpr context value (\_ -> reifySequence context rest continuation)

composeRequestContinuation :: LowerContext -> CLMLam -> Continuation -> LowerM CLMLam
composeRequestContinuation context requestContinuation continuation =
  mapLambdaBodiesM (\bodyExpr -> reifyExpr context bodyExpr continuation)
    requestContinuation

-- | Build one local dispatcher closure for the effectful named-call graph
-- beneath a lexical handler. The worker transports calls as a selector plus a
-- flat n-tuple payload plus explicit success and abort continuations. Abortive
-- clauses select the abort channel and bypass every pending success
-- continuation.
prepareRecursiveWorker
  :: LowerContext -> CLMHandler -> CLMExpr
  -> LowerM (Maybe (RecursiveWorker, CLMLam))
prepareRecursiveWorker context handler bodyExpr = do
  let functionNames = recursiveWorkerFunctions context bodyExpr
  if Prelude.null functionNames
    then pure Nothing
    else do
      selfName <- freshName "worker_self"
      selectorName <- freshName "worker_selector"
      payloadName <- freshName "worker_payload"
      continuationName <- freshName "worker_continuation"
      abortName <- freshName "worker_abort"
      choiceName <- freshName "worker_choice"
      let tags = Map.fromList (Prelude.zip functionNames [0..])
          worker = RecursiveWorker selfName tags (clmHandlerReturn handler)
          workerContext = context
            { lowerHandlerDepth = lowerHandlerDepth context + 1
            , lowerRecursiveWorker = Just worker
            , lowerRecursiveAbort = Just abortName
            }
      alternatives <- mapM
        (buildWorkerAlternative workerContext handler payloadName
          continuationName choiceName tags) functionNames
      let dispatch = CLMAPP
            (CLMLAM (CLMLamCases [(choiceName, CLMID "Int")] alternatives))
            [CLMID selectorName]
          workerLambda = CLMLam
            [ (selectorName, CLMID "Int")
            , (payloadName, CLMEMPTY)
            , (continuationName, CLMEMPTY)
            , (abortName, CLMEMPTY)
            ] dispatch
      pure (Just (worker, workerLambda))

buildWorkerAlternative
  :: LowerContext -> CLMHandler -> Name -> Name -> Name
  -> HashMap Name Int -> Name -> LowerM CLMExpr
buildWorkerAlternative context handler payloadName continuationName choiceName
    tags functionName =
  case (Map.lookup functionName tags,
        Map.lookup functionName (lowerProgram context)) of
    (Just functionTag, Just sourceLambda) -> do
      lambda <- freshenExpandedLambda sourceLambda
      let arguments =
            [ CLMTYPED (CLMFieldAccess ("", index) (CLMID payloadName))
                binderType
            | (index, (_, binderType)) <-
                Prelude.zip [0..] (lambdaBindersList lambda)
            ]
          continueWith value = pure
            (CLMAPP (CLMID continuationName) [value])
      branchTree <- reifyAppliedLambda context lambda arguments continueWith
      interpreted <- interpretHandlerCoreWith False context handler branchTree
      pure (CLMCASE
        [CLMCheckLit (LInt functionTag) (CLMID choiceName)]
        interpreted)
    _ -> failLowering (RecursiveEffectfulCall
      (lowerFunction context) functionName)

recursiveWorkerFunctions :: LowerContext -> CLMExpr -> [Name]
recursiveWorkerFunctions context bodyExpr = sort
  [ functionName
  | CyclicSCC functionNames <- components
  , functionName <- functionNames
  ]
  where
    -- Acyclic helpers can be expanded and beta-reduced in direct style. Only
    -- cyclic SCCs need the runtime selector/continuation worker.
    seeds = workerExpressionDirectCalls bodyExpr
    reachable = go Set.empty seeds
    components = stronglyConnComp
      [ (functionName, functionName, dependencies functionName)
      | functionName <- Set.toList reachable
      ]
    dependencies functionName = case Map.lookup functionName (lowerProgram context) of
      Nothing -> []
      Just lambda -> Prelude.filter (`Set.member` reachable)
        (workerLambdaDirectCalls lambda)
    go seen [] = seen
    go seen (functionName:rest)
      | Set.member functionName seen = go seen rest
      | not (Set.member functionName (lowerEffectful context)) = go seen rest
      | otherwise = case Map.lookup functionName (lowerProgram context) of
          Nothing -> go seen rest
          Just lambda -> go (Set.insert functionName seen)
            (workerLambdaDirectCalls lambda ++ rest)

-- A nested lexical handler owns the calls in its body. Including those calls
-- in the enclosing handler's recursive dispatcher would manufacture dead
-- alternatives whose requests are outside the enclosing handler's effect.
workerExpressionDirectCalls :: CLMExpr -> [Name]
workerExpressionDirectCalls expression = case expression of
  CLMHANDLE{} -> []
  CLMAPP headExpr arguments ->
    callableName headExpr
      ++ Prelude.concatMap workerExpressionDirectCalls arguments
  CLMLAM lambda -> workerLambdaDirectCalls lambda
  _ -> Prelude.concatMap workerExpressionDirectCalls
    (expressionChildren expression)
  where
    callableName (CLMID functionName) = [functionName]
    callableName (CLMTYPED value _) = callableName value
    callableName value = workerExpressionDirectCalls value

workerLambdaDirectCalls :: CLMLam -> [Name]
workerLambdaDirectCalls = concatLambdaBodies workerExpressionDirectCalls

expressionDirectCalls :: CLMExpr -> [Name]
expressionDirectCalls expression = case expression of
  CLMAPP (CLMID functionName) arguments ->
    functionName : Prelude.concatMap expressionDirectCalls arguments
  CLMLAM lambda -> lambdaDirectCalls lambda
  _ -> Prelude.concatMap expressionDirectCalls (expressionChildren expression)

lambdaResultCLMType :: CLMLam -> Maybe CLMExpr
lambdaResultCLMType lambda = case lambda of
  CLMLam binders bodyExpr -> expressionRuntimeType
    (Map.fromList binders) bodyExpr
  CLMLamCases{} -> sharedCaseResultType lambda

-- | Interpret one lexical deep handler.  Normal returns use the optional return
-- arm.  An operation arm itself is outside the handler; only an explicit
-- resumption reinstalls it around the captured continuation.
interpretHandler
  :: LowerContext -> CLMHandler -> Maybe (RecursiveWorker, CLMLam) -> CLMExpr
  -> LowerM CLMExpr
interpretHandler context handler worker bodyTree = do
  interpreted <- case worker of
    Nothing -> interpretHandlerCore context handler bodyTree
    Just _ -> interpretHandlerCoreWith False context handler bodyTree
  withFinalizer <- case clmHandlerFinally handler of
    Nothing -> pure interpreted
    Just finalizer -> do
      loweredFinalizer <- reifyExpr context finalizer identityContinuation
      pure (CLMENSURE interpreted loweredFinalizer)
  let withWorker = case worker of
        Nothing -> withFinalizer
        Just (workerInfo, workerLambda) -> CLMPROG
          [ CLMBIND (recursiveWorkerSelf workerInfo) (CLMLAM workerLambda)
          , withFinalizer
          ]
  pure (bindHandlerLets handler withWorker)

interpretHandlerCore :: LowerContext -> CLMHandler -> CLMExpr -> LowerM CLMExpr
interpretHandlerCore = interpretHandlerCoreWith True

interpretHandlerCoreWith
  :: Bool -> LowerContext -> CLMHandler -> CLMExpr -> LowerM CLMExpr
interpretHandlerCoreWith initialApplyReturn context handler =
  go initialApplyReturn Set.empty
  where
    go applyReturn tailContinuations expression = case expression of
      CLMREQUEST request arguments requestContinuation
        | requestMatches handler request ->
            handleRequest applyReturn tailContinuations
              request arguments requestContinuation
        | isCoreSequenceRequest request -> do
            arguments' <- mapM
              (interpretSequenceArgument applyReturn tailContinuations)
              arguments
            continuation' <- mapLambdaBodiesM
              (go applyReturn tailContinuations) requestContinuation
            pure (CLMREQUEST request arguments' continuation')
        | otherwise -> do
            continuation' <- mapLambdaBodiesM
              (go applyReturn tailContinuations) requestContinuation
            pure (CLMREQUEST request arguments continuation')

      CLMAPP (CLMLAM lambda) arguments
        | Just (continuationName, ordinaryArguments, continuationArgument) <-
            generatedContinuationApplication lambda arguments -> do
              ordinaryArguments' <- mapM
                (interpretSharedArgument applyReturn tailContinuations)
                ordinaryArguments
              continuationArgument' <- interpretAdministrativeContinuation
                applyReturn tailContinuations continuationArgument
              lambda' <- mapLambdaBodiesM
                (go applyReturn
                  (Set.insert continuationName tailContinuations)) lambda
              pure (CLMAPP (CLMLAM lambda')
                (ordinaryArguments' ++ [continuationArgument']))
        | otherwise -> do
            arguments' <- mapM
              (interpretSharedArgument applyReturn tailContinuations)
              arguments
            lambda' <- mapLambdaBodiesM
              (go applyReturn tailContinuations) lambda
            pure (CLMAPP (CLMLAM lambda') arguments')

      CLMBIND binder value -> CLMBIND binder <$>
        go False tailContinuations value

      CLMPROG values -> case values of
        [] -> if applyReturn
          then applyHandlerReturn context handler (CLMPROG [])
          else pure (CLMPROG [])
        _ -> do
          prefix <- mapM (go False tailContinuations)
            (Prelude.init values)
          result <- go applyReturn tailContinuations (Prelude.last values)
          pure (CLMPROG (prefix ++ [result]))

      CLMAPP headExpr arguments
        | Just continuationName <- administrativeContinuationName headExpr
        , Set.member continuationName tailContinuations -> do
            arguments' <- mapM
              (interpretStrictOperand False tailContinuations) arguments
            pure (CLMAPP headExpr arguments')

      application@(CLMAPP headExpr arguments)
        | hasReifiedRequest application -> do
            headExpr' <- interpretStrictOperand
              applyReturn tailContinuations headExpr
            arguments' <- mapM
              (interpretStrictOperand applyReturn tailContinuations) arguments
            pure (CLMAPP headExpr' arguments')

      CLMLAM lambda
        | isCompilerEffectLambda lambda ->
            CLMLAM <$> mapLambdaBodiesM
              (go applyReturn tailContinuations) lambda

      CLMCASE checks bodyExpr -> CLMCASE checks <$>
        go applyReturn tailContinuations bodyExpr

      CLMTYPED value valueType -> do
        transformed <- go applyReturn tailContinuations value
        -- A handler return arm changes the computation result type. The
        -- annotation on the handled body describes the pre-handler value and
        -- must not be retained around either a normal transformed return or an
        -- abortive operation result. ElabToCLM keeps the checked EHandleWith
        -- result annotation outside this boundary.
        pure $ case clmHandlerReturn handler of
          Just _ | applyReturn -> transformed
          _ -> CLMTYPED transformed valueType

      CLMENSURE bodyExpr finalizer ->
        CLMENSURE
          <$> go applyReturn tailContinuations bodyExpr
          <*> go applyReturn tailContinuations finalizer

      CLMRESUME{} -> failLowering (EscapedResumption (clmHandlerName handler))

      _ -> if applyReturn
        then applyHandlerReturn context handler expression
        else pure expression

    -- Shared continuation composition can place a reified request beneath an
    -- administrative immediate-lambda argument. Inspect only arguments that
    -- actually contain requests; ordinary closure values remain latent and
    -- do not accidentally capture the surrounding handler.
    interpretSharedArgument applyReturn tailContinuations argument
      | hasReifiedRequest argument = do
          normalized <- reifyExpr context argument identityContinuation
          go applyReturn tailContinuations normalized
      | otherwise = pure argument

    interpretStrictOperand applyReturn tailContinuations operand
      | hasReifiedRequest operand = do
          normalized <- reifyExpr context operand identityContinuation
          go applyReturn tailContinuations normalized
      | otherwise = pure operand

    -- Multi-branch reification passes the rest of the computation as an
    -- explicit administrative continuation. A handler remains installed
    -- through that continuation: transform its terminal result, but do not
    -- transform the value passed to it. Otherwise a return arm is ordered as
    -- return(k(value)) and a later continuation composition can expose the
    -- untransformed value beyond the handler boundary.
    interpretAdministrativeContinuation applyReturn tailContinuations argument =
      case argument of
        CLMLAM lambda -> CLMLAM <$> mapLambdaBodiesM
          (go applyReturn tailContinuations) lambda
        CLMTYPED value valueType -> CLMTYPED
          <$> interpretAdministrativeContinuation
                applyReturn tailContinuations value
          <*> pure valueType
        _ -> interpretSharedArgument applyReturn tailContinuations argument

    administrativeContinuationName expression = case expression of
      CLMID name -> Just name
      CLMTYPED value _ -> administrativeContinuationName value
      _ -> Nothing

    -- Action desugaring carries the rest of the direct-style computation in
    -- Sequence's function argument. Forwarding Sequence through an unrelated
    -- deep handler must therefore keep that compiler continuation in the
    -- handler scope, just as an ordinary request continuation would be.
    interpretSequenceArgument applyReturn tailContinuations argument =
      case argument of
        CLMLAM lambda -> CLMLAM <$> mapLambdaBodiesM
          (go applyReturn tailContinuations) lambda
        CLMTYPED value valueType -> CLMTYPED
          <$> interpretSequenceArgument applyReturn tailContinuations value
          <*> pure valueType
        _ -> pure argument

    handleRequest applyReturn tailContinuations
        request arguments requestContinuation =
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
              resolveProviders context Set.empty providerTree >>=
                go applyReturn tailContinuations
        Just implementation -> do
          clause <- case implementation of
            CLMLAM lambda -> do
              hygienicLambda <- freshenExpandedLambda lambda
              reifyAppliedLambda context hygienicLambda arguments
                identityContinuation
            other -> if Prelude.null arguments
              then do
                hygienic <- freshenNestedBinders other
                reifyExpr context hygienic identityContinuation
              else failLowering (InvalidHandlerOperation
                (clmHandlerName handler) (requestOperation request)
                "operation implementation is not callable")
          expanded <- expandResumptions applyReturn context handler
            requestContinuation clause
          case (clmHandlerMode handler, lowerRecursiveAbort context) of
            (ResumptionAbort, Just abortName) ->
              pure (CLMAPP (CLMID abortName) [expanded])
            _ -> pure expanded

requestMatches :: CLMHandler -> EffectRequest -> Bool
requestMatches handler request =
  clmHandlerSlot handler == requestSlot request
    && Prelude.any ((== requestOperation request) . fst) (clmHandlerOperations handler)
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

expandResumptions
  :: Bool -> LowerContext -> CLMHandler -> CLMLam -> CLMExpr -> LowerM CLMExpr
expandResumptions applyReturn context handler requestContinuation = expand
  where
    expand expression = case expression of
      CLMRESUME value -> do
        let resumed = applyCLMLam requestContinuation [value]
        interpretHandlerCoreWith applyReturn context handler resumed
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
      CLMVECTOR values -> CLMVECTOR <$> mapM expand values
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
  CLMBIND binder value -> CLMBIND binder <$>
    resolveProviders context active value
  CLMAPP headExpr arguments -> CLMAPP
    <$> resolvePotentialRequest headExpr
    <*> mapM resolvePotentialRequest arguments
  CLMIAP headExpr arguments -> CLMIAP
    <$> resolvePotentialRequest headExpr
    <*> mapM resolvePotentialRequest arguments
  CLMPAP headExpr arguments -> CLMPAP
    <$> resolvePotentialRequest headExpr
    <*> mapM resolvePotentialRequest arguments
  CLMCON tag values -> CLMCON tag <$> mapM resolvePotentialRequest values
  CLMTUPLE fields -> CLMTUPLE <$>
    mapM (mapFieldValue resolvePotentialRequest) fields
  CLMFieldAccess field value ->
    CLMFieldAccess field <$> resolvePotentialRequest value
  CLMCASE checks bodyExpr ->
    CLMCASE
      <$> mapM (mapCheckValue resolveLatent) checks
      <*> resolveProviders context active bodyExpr
  CLMPROG values -> CLMPROG <$> mapM resolvePotentialRequest values
  CLMTYPED value valueType -> CLMTYPED
    <$> resolveProviders context active value
    <*> pure valueType
  CLMARRAY values -> CLMARRAY <$> mapM resolvePotentialRequest values
  CLMVECTOR values -> CLMVECTOR <$> mapM resolvePotentialRequest values
  CLMMCALL receiver methodName arguments -> CLMMCALL
    <$> resolvePotentialRequest receiver <*> pure methodName
    <*> mapM resolvePotentialRequest arguments
  CLMSCALL receiver methodName arguments -> CLMSCALL
    <$> resolvePotentialRequest receiver <*> pure methodName
    <*> mapM resolvePotentialRequest arguments
  CLMNEW className arguments ->
    CLMNEW className <$> mapM resolvePotentialRequest arguments
  CLMEFFECT request arguments -> CLMEFFECT request <$>
    mapM resolvePotentialRequest arguments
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
  CLMVECTOR values -> values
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

-- Shared multi-branch reification names its explicit continuation binder.
-- A discharged abortive handler containing one of these lambdas needs a
-- result boundary so an abort cannot mistake the shared internal continuation
-- for the caller outside the handler. Direct trees keep their smaller form.
hasAdministrativeContinuation :: CLMExpr -> Bool
hasAdministrativeContinuation expression = case expression of
  CLMLAM lambda ->
    Prelude.any (("#$effect_continuation_" `isPrefixOf`) . fst)
      (lambdaBindersList lambda)
      || Prelude.any hasAdministrativeContinuation (lambdaBodies lambda)
  _ -> Prelude.any hasAdministrativeContinuation (expressionChildren expression)

lambdaHasReifiedRequest :: CLMLam -> Bool
lambdaHasReifiedRequest = Prelude.any hasReifiedRequest . lambdaBodies

lambdaBodies :: CLMLam -> [CLMExpr]
lambdaBodies (CLMLam _ bodyExpr) = [bodyExpr]
lambdaBodies (CLMLamCases _ alternatives) = alternatives

checkValue :: CLMPatternCheck -> CLMExpr
checkValue (CLMCheckTag _ value) = value
checkValue (CLMCheckLit _ value) = value

markResumptionCalls :: CLMExpr -> CLMExpr
markResumptionCalls = mark . traverseCLMExpr mark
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
