{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE TupleSections #-}

-- | Direct lowering from the closed typed Stage-R representation to CLM.
--
-- Stage-R owns semantic call intent and the one typed-to-runtime telescope
-- layout. This module consumes both directly. Selected target-refinement
-- declarations first cross Stage-R via 'lowerProviderLambda'; they cannot
-- contribute executable semantics through a separate Surface-to-core path.
module ElabToCLM
  ( LoweringProviders(..)
  , emptyLoweringProviders
  , ElabCLMResult(..)
  , LoweredCall(..)
  , ProviderDecision(..)
  , StageRLoweringProblem(..)
  , lowerElabLambda
  , lowerElabLambdaWithHandlers
  , specializeElabLambdaTypes
  ) where

import Control.Monad (foldM)
import Control.Monad.State.Strict (State, get, modify, runState)
import qualified Data.HashMap.Strict as Map
import Data.HashMap.Strict (HashMap)
import Data.List (find, intercalate, nub, sortOn)
import Data.Maybe (catMaybes, fromMaybe, mapMaybe)
import qualified Data.Char
import qualified Data.Set as Set
import Data.Set (Set)

import CLM
import ElabCore
import ElabMetadata
import ElabObligation
import Evidence
import EffectCore
  ( EffectRequest(..)
  , EffectOperationId(..)
  , EffectSlotId(..)
  , ResumptionMode(..)
  , effectSlotId
  , effectTypeHead
  )
import ClassNames (staticMethodImplementationName)
import Logs (SourceInfo(..))
import Monomorphize (resolveImplicitCalls)
import State
import Specialize (mkSpecKey, parseInstanceKey)
import Surface
import qualified Surface as SurfaceExpr
import TypeCheck (resolveStageRLambdaEvidence, substTyVar, toStageRLambda)

data LoweredCall = LoweredCall
  { loweredCallId :: SemanticId
  , loweredCallOrigin :: ElabOrigin
  , loweredCallKind :: ElabCallKind
  } deriving (Show, Eq)

-- | A provider selected for an artifact must close over Stage-R just like
-- ordinary source declarations. There is no Surface-to-runtime-core fallback.
data StageRLoweringProblem = StageRLoweringProblem
  { stageRProblemName :: Name
  , stageRProblemSource :: SourceInfo
  , stageRProblemDetail :: String
  } deriving (Show, Eq)

data ResolvedProvider
  = ResolvedTarget Name Lambda
  | ResolvedCanonical Name

-- | The target capabilities selected by artifact planning.  Stage-R lowering
-- receives this immutable set explicitly; it never consults every target in
-- the mutable compiler environment or guesses backend-owned names.
data LoweringProviders = LoweringProviders
  { loweringProviderInstances :: HashMap Name Lambda
  , loweringProviderHandlers :: HashMap Name Lambda
  , loweringProviderExterns :: Set Name
  , loweringCanonicalStageR :: HashMap Name ElabLambda
  }

emptyLoweringProviders :: LoweringProviders
emptyLoweringProviders = LoweringProviders Map.empty Map.empty Set.empty Map.empty

data DirectCanonicalTarget
  = DirectCanonicalProvider Name Lambda [CLMExpr]
  | DirectCanonicalExpression CLMExpr

-- | Bounded explanation of a canonical-provider decision. Native trace mode
-- reports these summaries per lowered artifact function, which makes evidence
-- retention and target devirtualization observable without dumping whole IR.
data ProviderDecision = ProviderDecision
  { providerDecisionCaller :: Name
  , providerDecisionCanonical :: Name
  , providerDecisionOutcome :: String
  , providerDecisionTarget :: String
  } deriving (Show, Eq)

data ElabCLMResult = ElabCLMResult
  { elabCLMLambda :: CLMLam
  , elabCLMCalls :: [LoweredCall]
  , elabCLMProblems :: [StageRLoweringProblem]
  , elabCLMProviderDecisions :: [ProviderDecision]
  } deriving (Show, Eq)

data LowerState = LowerState
  { lowerCalls :: [LoweredCall]
  , lowerProblems :: [StageRLoweringProblem]
  , lowerHandlerScopes :: Int
  , lowerProviderDecisions :: [ProviderDecision]
  }

data LowerContext = LowerContext
  { lowerEnvironment :: Environment
  , lowerTargetInstances :: HashMap Name Lambda
  , lowerHandlerOps :: HashMap Name Lambda
  , lowerTargetExterns :: Set Name
  , lowerCanonicalStageRMap :: HashMap Name ElabLambda
  , lowerBinderTypes :: HashMap Name Expr
  , lowerCurrentName :: Name
  , lowerEffectSlots :: [(EffectSlotId, Expr)]
  }

type LowerM = State LowerState

emptyLowerState :: LowerState
emptyLowerState = LowerState [] [] 0 []

lowerElabLambda :: Environment -> LoweringProviders -> ElabLambda
                -> ElabCLMResult
lowerElabLambda env providers =
  lowerElabLambdaWithHandlers env providers []

-- | Lower an artifact entry and install deployment defaults as outer lexical
-- handlers. Ordinary helper functions use 'lowerElabLambda': installing a
-- default inside a helper would incorrectly outrank a caller's explicit
-- handler.
lowerElabLambdaWithHandlers :: Environment
                            -> LoweringProviders
                            -> [(EffectSlotId, Expr, Name)]
                            -> ElabLambda
                            -> ElabCLMResult
lowerElabLambdaWithHandlers env providers defaultHandlerNames lam =
  lowerElabLambdaWithHandlersInternal env providers defaultHandlerNames lam

lowerElabLambdaWithHandlersInternal :: Environment
                                    -> LoweringProviders
                                    -> [(EffectSlotId, Expr, Name)]
                                    -> ElabLambda
                                    -> ElabCLMResult
lowerElabLambdaWithHandlersInternal env providers defaultHandlerNames lam =
  let binders = retainedBinders (elabLamBinders lam)
      binderTypes = Map.fromList
        [(elabBinderName binder, elabBinderType binder) | binder <- binders]
      context = LowerContext env
        (loweringProviderInstances providers)
        (loweringProviderHandlers providers)
        (loweringProviderExterns providers)
        (loweringCanonicalStageR providers)
        binderTypes (elabLamName lam) (effectSlotsFromType (elabLamType lam))
      scope = Set.fromList (Prelude.map elabBinderName binders)
      vars = Prelude.map (binderToCLMVar env) binders
      initial = emptyLowerState
      bodyExpr = stripAnn (elabLamBody lam)
      installDefaults loweredBody = foldM
        (\current (slot, effectTy, handlerName) ->
          wrapHandlerCLM context scope current (Just (slot, effectTy))
            (EGlobal (syntheticHandlerRef handlerName)))
        loweredBody defaultHandlerNames
      action = case bodyExpr of
        ECase alternatives _ -> do
          cases <- mapM (lowerAlternative context scope) alternatives
          CLMLamCases vars <$> mapM
            (installDefaults . contextualizeCLMEffectRequests context) cases
        _ -> do
          loweredBody <- lowerExpr context scope (elabLamBody lam)
          CLMLam vars <$> installDefaults
            (contextualizeCLMEffectRequests context loweredBody)
      (lowered, finalState) = runState action initial
  in ElabCLMResult lowered
       (Prelude.reverse (lowerCalls finalState))
       (Prelude.reverse (lowerProblems finalState))
       (Prelude.reverse (lowerProviderDecisions finalState))

syntheticHandlerRef :: Name -> ElabRef
syntheticHandlerRef handlerName =
  let source = SourceInteractive
      semanticId = mkSemanticId DeclarationIdentity Nothing source handlerName 0
  in ElabRef semanticId handlerName (rootOrigin source)

retainedBinders :: [ElabBinder] -> [ElabBinder]
retainedBinders = Prelude.filter
  ((== Runtime) . binderRelevance . elabBinderInfo)

binderToCLMVar :: Environment -> ElabBinder -> CLMVar
binderToCLMVar env binder =
  (elabBinderName binder, typeToCLM env (elabBinderType binder))

stripAnn :: ElabExpr -> ElabExpr
stripAnn (EAnn expression _) = stripAnn expression
stripAnn expression = expression

lowerExpr :: LowerContext -> Set Name -> ElabExpr -> LowerM CLMExpr
lowerExpr context scope expression = case expression of
  EVar ref -> pure (CLMID (elabRefName ref))
  EGlobal ref -> lowerGlobal context scope (elabRefName ref)
  EEvidenceMember witness valueType -> case witness of
    InstanceWitness{witnessKey} ->
      case Map.lookup witnessKey (lowerTargetInstances context) of
        Just provider -> do
          providerValue <- providerFunctionValue context witnessKey
            (enrichWitnessTarget context witness provider)
          pure (materializeEvidenceMember context witness valueType providerValue)
        -- An evidence member is a first-class function value. Applying the
        -- canonical provider would turn a method into its result. Algebra
        -- values are different: they are stored as nullary providers and must
        -- be materialized exactly once at selection.
        Nothing -> pure (materializeEvidenceMember context witness valueType
          (CLMID witnessKey))
    HandlerWitness{witnessMethod} -> lowerGlobal context scope witnessMethod
    LexicalEvidenceWitness{} -> pure $ CLMFieldAccess
      (witnessMethod witness, witnessMemberIndex witness)
      (CLMID (witnessEvidenceName witness))
  ELit literal -> lowerLiteral context scope literal
  EType _ -> pure CLMEMPTY
  EAnn (EHandleWith bodyExpr installations _) valueType -> do
    handled <- lowerHandle context scope bodyExpr installations valueType
    pure (CLMTYPED handled (typeToCLM (lowerEnvironment context) valueType))
  EAnn inner valueType -> CLMTYPED
    <$> lowerExpr context scope inner
    <*> pure (typeToCLM (lowerEnvironment context) valueType)
  ELam binders bodyExpr _ ->
    CLMLAM <$> lowerNestedLambda context scope binders bodyExpr
  EAction binders bodyExpr _ ->
    CLMLAM <$> lowerNestedLambda context scope binders bodyExpr
  ELet bindings bodyExpr -> lowerLets context scope bindings bodyExpr
  EProject field base _ ->
    CLMFieldAccess field <$> lowerExpr context scope base
  EIf condition ifTrue ifFalse _ ->
    lowerIf context scope condition ifTrue ifFalse
  ECase alternatives _ -> do
    cases <- mapM (lowerAlternative context scope) alternatives
    pure (CLMAPP (CLMLAM (CLMLamCases [] cases)) [])
  EPatternGuard check value -> lowerPatternCheck context scope check value
  ECall callId origin kind headExpr arguments layout retTy ->
    lowerCall context scope callId origin kind headExpr arguments layout retTy
  EArray values _ -> CLMARRAY <$> mapM (lowerExpr context scope) values
  EList values -> do
    lowered <- mapM (lowerExpr context scope) values
    pure (CLMLIT (LList (Prelude.map clmLiteralPlaceholder lowered)))
  EVector values -> do
    lowered <- mapM (lowerExpr context scope) values
    pure (CLMVECTOR lowered)
  ETuple fields layout _ -> do
    let retained = retainedElabFields fields layout
    lowered <- mapM (lowerField context scope) retained
    pure (CLMTUPLE lowered)
  EConstructor tag fields layout _ ->
    CLMCON tag <$> mapM (lowerExpr context scope . elabFieldValue)
      (retainedElabFields fields layout)
  EExistentialPack _ _ _ payload _ _ -> lowerExpr context scope payload
  EExistentialUnpack _ payloadBinder package bodyExpr _ _ -> do
    packageCLM <- lowerExpr context scope package
    let payloadName = elabBinderName payloadBinder
        nextContext = withBinderType payloadName (elabBinderType payloadBinder) context
        nextScope = Set.insert payloadName scope
    bodyCLM <- lowerExpr nextContext nextScope bodyExpr
    pure $ CLMAPP (CLMLAM (CLMLam
      [(payloadName, typeToCLM (lowerEnvironment context) (elabBinderType payloadBinder))]
      bodyCLM)) [packageCLM]
  ESequence values -> CLMPROG <$> mapM (lowerExpr context scope) values
  EBinding var value -> CLMBIND (name var) <$> lowerExpr context scope value
  EUnary operator value _ -> do
    lowered <- lowerExpr context scope value
    pure (CLMAPP (CLMID operator) [lowered])
  EBinary operator left right _ -> do
    loweredLeft <- lowerExpr context scope left
    loweredRight <- lowerExpr context scope right
    pure (CLMAPP (CLMID operator) [loweredLeft, loweredRight])
  EReprCast value targetTy _ -> lowerReprCast context scope value targetTy
  ECoerce value _ _ -> lowerExpr context scope value
  ERecordConstruct recordName fields _ ->
    lowerRecordConstruct context scope recordName fields
  ERecordUpdate base fields resultTy ->
    lowerRecordUpdate context scope base fields resultTy
  ERecordPattern recordName fields ->
    lowerRecordConstruct context scope recordName fields
  EHandleWith bodyExpr installations resultType -> do
    handled <- lowerHandle context scope bodyExpr installations resultType
    pure (CLMTYPED handled (typeToCLM (lowerEnvironment context) resultType))
  EActionBlock statements _ -> lowerActionBlock context scope statements
  ETargetSwitch _ _ -> residualStageRError context
    "target selection was not eliminated by artifact planning"
  EOverrideCall headExpr overrides arguments layout retTy ->
    lowerOverrideCall context scope headExpr overrides arguments layout retTy
  EError message -> residualStageRError context
    ("error marker reached lowering: " ++ message)
  EDeclaration declaration -> residualStageRError context
    ("declaration reached executable lowering: " ++ take 160 (show declaration))
  EMarker marker -> residualStageRError context
    ("compile-time marker reached executable lowering: " ++ show marker)

residualStageRError :: LowerContext -> String -> LowerM CLMExpr
residualStageRError context detail = do
  modify (\state -> state
    { lowerProblems = StageRLoweringProblem
        (lowerCurrentName context) SourceInteractive detail : lowerProblems state })
  pure (CLMERR ("[Stage-R -> CLM] " ++ detail) SourceInteractive)

-- Structure functions and structure values share one evidence namespace, but
-- instance storage represents the latter as nullary lambdas. Keep methods
-- first-class while evaluating constants at their semantic selection point.
materializeEvidenceMember :: LowerContext -> SemanticWitness -> Expr -> CLMExpr
                          -> CLMExpr
materializeEvidenceMember context witness valueType provider =
  case structureMemberIsFunction (lowerEnvironment context)
         (witnessMethod witness) of
    Just True -> provider
    Just False -> CLMAPP provider []
    Nothing
      | isFunctionValueType valueType -> provider
      | valueType == UNDEFINED -> provider
      | otherwise -> CLMAPP provider []

-- Member kind is semantic information owned by the checked structure. It
-- cannot be reconstructed reliably from an unresolved Stage-R annotation:
-- both a nullary function and an algebra value may lower through a nullary
-- provider lambda.
structureMemberIsFunction :: Environment -> Name -> Maybe Bool
structureMemberIsFunction env memberName = case nub memberKinds of
  [memberKind] -> Just memberKind
  _ -> Nothing
  where
    memberKinds =
      [ memberKind
      | Structure structureLambda _ <- Map.elems (types env)
      , member <- case body structureLambda of
          DeclBlock members -> members
          _ -> []
      , (nameOfMember, memberKind) <- case member of
          Function signature -> [(lamName signature, True)]
          Value value _ -> [(SurfaceExpr.name value, False)]
          _ -> []
      , nameOfMember == memberName
      ]

isFunctionValueType :: Expr -> Bool
isFunctionValueType valueType = case valueType of
  Pi{} -> True
  Typed _ annotation -> isFunctionValueType annotation
  LevelConstrained _ inner -> isFunctionValueType inner
  _ -> False

lowerNestedLambda :: LowerContext -> Set Name -> [ElabBinder] -> ElabExpr
                  -> LowerM CLMLam
lowerNestedLambda context outerScope binders bodyExpr =
  let runtimeBinders = retainedBinders binders
      scope = Set.union outerScope
        (Set.fromList (Prelude.map elabBinderName runtimeBinders))
      context' = Prelude.foldl
        (\current binder -> withBinderType (elabBinderName binder)
          (elabBinderType binder) current)
        context runtimeBinders
      vars = Prelude.map (binderToCLMVar (lowerEnvironment context)) runtimeBinders
  in case stripAnn bodyExpr of
      ECase alternatives _ ->
        CLMLamCases vars <$> mapM (lowerAlternative context' scope) alternatives
      _ -> CLMLam vars <$> lowerExpr context' scope bodyExpr

lowerAlternative :: LowerContext -> Set Name -> ElabAlt -> LowerM CLMExpr
lowerAlternative context scope alternative = do
  checks <- mapM (lowerExpr context scope) (elabAltChecks alternative)
  bodyExpr <- lowerExpr context scope (elabAltBody alternative)
  pure $ CLMCASE (mapMaybe asPatternCheck checks) bodyExpr
  where
    asPatternCheck (CLMCASE [check] CLMEMPTY) = Just check
    asPatternCheck _ = Nothing

lowerPatternCheck :: LowerContext -> Set Name -> PatternCheck -> ElabExpr
                  -> LowerM CLMExpr
lowerPatternCheck context scope check value = do
  lowered <- lowerExpr context scope value
  let patternCheck = case check of
        PCheckTag tag -> CLMCheckTag tag lowered
        PCheckLit literal -> CLMCheckLit literal lowered
  pure (CLMCASE [patternCheck] CLMEMPTY)

lowerField :: LowerContext -> Set Name -> ElabField
           -> LowerM (Maybe Name, CLMExpr)
lowerField context scope field = do
  value <- lowerExpr context scope (elabFieldValue field)
  let fieldName = elabBinderName (elabFieldBinder field)
      label = if take 8 fieldName == "__field_" then Nothing else Just fieldName
  pure (label, value)

lowerLiteral :: LowerContext -> Set Name -> Literal -> LowerM CLMExpr
lowerLiteral context scope literal = case literal of
  LList values -> do
    lowered <- mapM (lowerSurfaceLiteralExpr context scope) values
    pure (CLMLIT (LList lowered))
  LVec values -> do
    lowered <- mapM (lowerSurfaceLiteralExpr context scope) values
    pure (CLMLIT (LVec lowered))
  LNTuple fields -> do
    lowered <- mapM (\(label, value) -> (label,) <$> lowerSurfaceLiteralExpr context scope value) fields
    pure (CLMLIT (LNTuple lowered))
  _ -> pure (CLMLIT literal)

-- Literal containers retain Surface expressions in the legacy CLM literal
-- shape. Stage-R has already checked them; keep only literal-safe payloads.
lowerSurfaceLiteralExpr :: LowerContext -> Set Name -> Expr -> LowerM Expr
lowerSurfaceLiteralExpr _ _ value = pure value

clmLiteralPlaceholder :: CLMExpr -> Expr
clmLiteralPlaceholder (CLMLIT literal) = Lit literal
clmLiteralPlaceholder _ = UNDEFINED

lowerGlobal :: LowerContext -> Set Name -> Name -> LowerM CLMExpr
lowerGlobal context scope globalName
  | Set.member globalName scope = pure (CLMID globalName)
  | otherwise = case lookupConstructor globalName (lowerEnvironment context) of
      Just (constructor, tagIndex) | Prelude.null (runtimeVars (params constructor)) ->
        pure (CLMCON (ConsTag globalName tagIndex) [])
      _ -> pure (CLMID globalName)

lowerLets :: LowerContext -> Set Name -> [(ElabBinder, ElabExpr)] -> ElabExpr
          -> LowerM CLMExpr
lowerLets context scope bindings bodyExpr = go context scope bindings
  where
    go currentContext currentScope [] = lowerExpr currentContext currentScope bodyExpr
    go currentContext currentScope ((binder, rhs):rest) = do
      rhsCLM <- lowerExpr currentContext currentScope rhs
      let binderName = elabBinderName binder
          nextContext = withBinderType binderName (elabBinderType binder) currentContext
          nextScope = Set.insert binderName currentScope
      bodyCLM <- go nextContext nextScope rest
      pure $ CLMAPP (CLMLAM (CLMLam
        [(binderName, typeToCLM (lowerEnvironment context) (elabBinderType binder))]
        bodyCLM)) [rhsCLM]

lowerIf :: LowerContext -> Set Name -> ElabExpr -> ElabExpr -> ElabExpr
        -> LowerM CLMExpr
lowerIf context scope condition ifTrue ifFalse = do
  conditionCLM <- lowerExpr context scope condition
  trueCLM <- lowerExpr context scope ifTrue
  falseCLM <- lowerExpr context scope ifFalse
  let trueTag = constructorTag "True" 0
      falseTag = constructorTag "False" 1
      conditionName = "#$stage_r_condition"
      matcher = CLMLAM (CLMLamCases [(conditionName, CLMID "Bool")]
        [ CLMCASE [CLMCheckTag trueTag (CLMID conditionName)] trueCLM
        , CLMCASE [CLMCheckTag falseTag (CLMID conditionName)] falseCLM
        ])
  pure (CLMAPP matcher [conditionCLM])
  where
    constructorTag name fallback = case lookupConstructor name (lowerEnvironment context) of
      Just (_, index) -> ConsTag name index
      Nothing -> ConsTag name fallback

lowerCall :: LowerContext -> Set Name -> SemanticId -> ElabOrigin -> ElabCallKind
          -> ElabExpr -> [ElabArg] -> TelescopeLayout -> Expr -> LowerM CLMExpr
lowerCall context scope callId origin kind headExpr arguments layout retTy = do
  modify (\state -> state
    { lowerCalls = LoweredCall callId origin kind : lowerCalls state })
  case kind of
    IntrinsicCall "runtimeTypeRep" -> lowerRuntimeTypeRep context scope arguments layout
    IntrinsicCall "runtimeTypeName" -> lowerRuntimeTypeName context scope arguments layout
    IntrinsicCall functionName | functionName `Prelude.elem` compileTimeOnlyCalls ->
      pure (CLMERR ("compile-time reflection operation '" ++ functionName
        ++ "' escaped derivation/type computation") SourceInteractive)
    _ -> do
      let runtimeArguments = retainedElabArgs arguments layout
      loweredArguments <- mapM (lowerExpr context scope . elabArgExpr) runtimeArguments
      case kind of
        MethodCall methodName -> lowerMethodCall context scope methodName headExpr loweredArguments
        SuperCall methodName -> pure (CLMSCALL (CLMID "self") methodName loweredArguments)
        EvidenceCall witness -> lowerEvidenceCall context scope witness arguments
          loweredArguments retTy
        EvidenceFailureCall failure -> lowerFailedEvidence context scope failure
          headExpr arguments loweredArguments retTy
        EffectCall request -> pure (CLMEFFECT request loweredArguments)
        SemanticCall obligation -> lowerSemanticCall context scope obligation headExpr arguments loweredArguments retTy
        HandlerCall obligation -> lowerSemanticCall context scope obligation headExpr arguments loweredArguments retTy
        IntrinsicCall functionName ->
          lowerSemanticByName context scope functionName Nothing arguments loweredArguments retTy
        DirectCall -> lowerDirectCall context scope headExpr arguments loweredArguments retTy

lowerFailedEvidence :: LowerContext -> Set Name -> EvidenceFailure -> ElabExpr
                    -> [ElabArg] -> [CLMExpr] -> Expr -> LowerM CLMExpr
lowerFailedEvidence context _ failure _ _ _ _ =
  residualStageRError context
    ("failed evidence resolution: " ++ evidenceFailureMessage failure)

-- Runtime reflection is represented by target-neutral semantic metadata. The
-- current closed artifact carries a canonical type-name string; no target
-- layout or provider operation is exposed. The immediate lambda preserves
-- strict evaluation of the reflected value.
lowerRuntimeTypeRep :: LowerContext -> Set Name -> [ElabArg] -> TelescopeLayout
                    -> LowerM CLMExpr
lowerRuntimeTypeRep context scope arguments layout =
  case retainedElabArgs arguments layout of
    [argument] -> do
      let valueExpr = elabArgExpr argument
          valueType = computationValueType (elabExprType context valueExpr)
      value <- lowerExpr context scope valueExpr
      if isOpenRuntimeType valueType
        then pure (CLMERR ("runtime reflection requires a closed type, found "
          ++ show valueType) SourceInteractive)
        else pure (CLMAPP (CLMLAM (CLMLam
          [("#$runtime_reflected_value", typeToCLM (lowerEnvironment context) valueType)]
          (CLMLIT (LString (semanticTypeKey valueType))))) [value])
    _ -> pure (CLMERR "runtimeTypeRep expects one runtime value"
      SourceInteractive)

lowerRuntimeTypeName :: LowerContext -> Set Name -> [ElabArg] -> TelescopeLayout
                     -> LowerM CLMExpr
lowerRuntimeTypeName context scope arguments layout =
  case retainedElabArgs arguments layout of
    [argument] -> lowerExpr context scope (elabArgExpr argument)
    _ -> pure (CLMERR "runtimeTypeName expects one RuntimeTypeRep value"
      SourceInteractive)

compileTimeOnlyCalls :: [Name]
compileTimeOnlyCalls =
  [ "reflect", "typeCode", "typeView", "dataShape", "dataCode"
  , "renameDataType", "renameConstructor", "dropConstructor"
  , "addNullaryConstructor", "replaceFieldType"
  , "requireEvidence", "rejectDerivation"
  , "structuralEq", "structuralCompare", "structuralShow", "structuralHash"
  ]

isOpenRuntimeType :: Expr -> Bool
isOpenRuntimeType expression = case expression of
  Id (first : _) -> first >= 'a' && first <= 'z'
  Id _ -> False
  App function arguments -> isOpenRuntimeType function
    || Prelude.any isOpenRuntimeType arguments
  Pi binder domain codomain -> isOpenRuntimeType domain
    || isOpenRuntimeType (maybe codomain (`replaceBound` codomain) binder)
  Sigma binder domain codomain -> isOpenRuntimeType domain
    || isOpenRuntimeType (maybe codomain (`replaceBound` codomain) binder)
  Telescope fields -> Prelude.any (isOpenRuntimeType . snd) fields
  RecordType fields _ -> Prelude.any (isOpenRuntimeType . snd) fields
  EffType row result -> isOpenRuntimeType row || isOpenRuntimeType result
  RowExtend _ fieldType tailRow ->
    isOpenRuntimeType fieldType || isOpenRuntimeType tailRow
  Typed _ annotation -> isOpenRuntimeType annotation
  LevelConstrained _ inner -> isOpenRuntimeType inner
  Meta _ -> True
  UNDEFINED -> True
  _ -> False
  where
    replaceBound boundName = traverseExpr (\candidate -> case candidate of
      Id name | name == boundName -> Id "ClosedBinder"
      other -> other)

lowerDirectCall :: LowerContext -> Set Name -> ElabExpr -> [ElabArg] -> [CLMExpr]
                -> Expr -> LowerM CLMExpr
lowerDirectCall context scope headExpr allArguments loweredArguments retTy =
  case stripAnn headExpr of
    EProject _ _ _ -> do
      loweredHead <- lowerExpr context scope headExpr
      pure (CLMAPP loweredHead loweredArguments)
    ELam binders bodyExpr _ -> lowerImmediate binders bodyExpr
    EAction binders bodyExpr _ -> lowerImmediate binders bodyExpr
    _ -> case elabHeadName headExpr of
      Just functionName
        | functionName == "downcast" -> lowerDowncast context allArguments loweredArguments
        | Just instanceKey <- recursiveInstanceTarget context functionName ->
            lowerNamedDirect context instanceKey allArguments loweredArguments retTy
        | hasProviderOrInstance context functionName ->
            lowerSemanticByName context scope functionName Nothing allArguments loweredArguments retTy
        | otherwise -> lowerNamedDirect context functionName allArguments loweredArguments retTy
      Nothing -> do
        loweredHead <- lowerExpr context scope headExpr
        pure (CLMAPP loweredHead loweredArguments)
  where
    lowerImmediate binders bodyExpr = do
      let inferredBinders = Prelude.zipWith inferBinder binders allArguments
            ++ Prelude.drop (Prelude.length allArguments) binders
      loweredHead <- CLMLAM <$>
        lowerNestedLambda context scope inferredBinders bodyExpr
      pure (CLMAPP loweredHead loweredArguments)

    inferBinder binder argument
      | elabBinderType binder == UNDEFINED = binder
          { elabBinderType = computationValueType argumentType }
      | otherwise = binder
      where
        expressionType = elabExprType context (elabArgExpr argument)
        argumentType
          | expressionType == UNDEFINED = elabBinderType (elabArgBinder argument)
          | otherwise = expressionType

recursiveInstanceTarget :: LowerContext -> Name -> Maybe Name
recursiveInstanceTarget context functionName =
  let currentName = lowerCurrentName context
      baseMethod = Prelude.takeWhile (/= '\0') currentName
  in if '\0' `Prelude.elem` currentName
        && baseMethod == functionName
        && Map.member currentName (instanceLambdas (lowerEnvironment context))
      then Just currentName
      else Nothing

lowerNamedDirect :: LowerContext -> Name -> [ElabArg] -> [CLMExpr] -> Expr
                 -> LowerM CLMExpr
lowerNamedDirect context functionName allArguments loweredArguments retTy =
  case lookupConstructor functionName (lowerEnvironment context) of
    Just (constructor, tagIndex) ->
      let expected = Prelude.length (runtimeVars (params constructor))
      in if expected == Prelude.length loweredArguments
          then pure (CLMCON (ConsTag functionName tagIndex) loweredArguments)
          else pure (CLMERR
            ("[Stage-R -> CLM] constructor " ++ functionName ++ " expects "
              ++ show expected ++ " runtime arguments, received "
              ++ show (Prelude.length loweredArguments)) SourceInteractive)
    Nothing -> do
      evidence <- materializeCallEvidence context functionName allArguments retTy
      let callArguments = evidence ++ loweredArguments
          expected = runtimeArity context functionName
      pure $ case expected of
        Just arity | Prelude.length callArguments < arity ->
          CLMPAP (CLMID functionName) callArguments
        _ -> CLMAPP (CLMID functionName) callArguments

lowerMethodCall :: LowerContext -> Set Name -> Name -> ElabExpr -> [CLMExpr]
                -> LowerM CLMExpr
lowerMethodCall context scope methodName headExpr arguments =
  case stripAnn headExpr of
    EProject (staticMethod, _) classExpr _
      | Just className <- elabHeadName classExpr
      , Just classMeta <- Map.lookup className
          (classDecls (lowerEnvironment context))
      , Map.member staticMethod (cmStaticMethods classMeta) ->
          pure (CLMAPP
            (CLMID (staticMethodImplementationName className staticMethod))
            arguments)
    EProject ("new", _) classExpr _
      | Just className <- elabHeadName classExpr
      , Map.member className (classDecls (lowerEnvironment context)) ->
          pure (CLMNEW className arguments)
    EProject _ receiver _ -> do
      loweredReceiver <- lowerExpr context scope receiver
      pure (CLMMCALL loweredReceiver methodName arguments)
    _ -> do
      loweredHead <- lowerExpr context scope headExpr
      pure (CLMAPP loweredHead arguments)

lowerEvidenceCall :: LowerContext -> Set Name -> SemanticWitness -> [ElabArg]
                  -> [CLMExpr] -> Expr -> LowerM CLMExpr
lowerEvidenceCall context _ witness allArguments arguments retTy = case witness of
  InstanceWitness{witnessKey} ->
    case Map.lookup witnessKey (lowerTargetInstances context) of
      Just provider -> inlineProvider context witnessKey
        (enrichWitnessTarget context witness provider) arguments
      Nothing -> lowerCanonicalCall context witnessKey allArguments arguments retTy
  HandlerWitness{witnessMethod} ->
    case Map.lookup witnessMethod (lowerHandlerOps context) of
      Just provider -> inlineProvider context witnessMethod provider arguments
      Nothing -> pure (CLMAPP (CLMID witnessMethod) arguments)
  LexicalEvidenceWitness{} ->
    let member = CLMFieldAccess
          (witnessMethod witness, witnessMemberIndex witness)
          (CLMID (witnessEvidenceName witness))
    in pure $ if Prelude.null arguments then member else CLMAPP member arguments

lowerSemanticCall :: LowerContext -> Set Name -> SemanticObligation -> ElabExpr
                  -> [ElabArg] -> [CLMExpr] -> Expr -> LowerM CLMExpr
lowerSemanticCall context scope obligation headExpr allArguments loweredArguments retTy =
  case elabHeadName headExpr of
    Just functionName -> lowerSemanticByName context scope functionName
      (Just obligation) allArguments loweredArguments retTy
    Nothing -> do
      loweredHead <- lowerExpr context scope headExpr
      pure (CLMIAP loweredHead loweredArguments)

lowerSemanticByName :: LowerContext -> Set Name -> Name -> Maybe SemanticObligation
                    -> [ElabArg] -> [CLMExpr] -> Expr -> LowerM CLMExpr
lowerSemanticByName context _ functionName maybeObligation allArguments loweredArguments retTy =
  let candidateKeys = callResolutionKeys context functionName maybeObligation allArguments retTy
      exactProvider = case Map.lookup functionName (lowerTargetInstances context) of
        Just provider -> Just (ResolvedTarget functionName provider)
        Nothing
          | Map.member functionName (instanceLambdas (lowerEnvironment context)) ->
              Just (ResolvedCanonical functionName)
          | otherwise -> Nothing
  in case exactProvider `orElse` resolveProviderByKey context candidateKeys of
      Just (ResolvedTarget providerKey provider) ->
        inlineProvider context providerKey
          (enrichSemanticTarget context providerKey maybeObligation provider)
          loweredArguments
      Just (ResolvedCanonical instanceKey) ->
        lowerCanonicalCall context instanceKey allArguments loweredArguments retTy
      Nothing
        | Set.member functionName (lowerTargetExterns context) -> do
            recordProviderDecision context functionName "direct-extern" functionName
            pure (CLMAPP (CLMID functionName) loweredArguments)
        | otherwise -> case Map.lookup functionName (lowerHandlerOps context) of
            Just provider -> inlineProvider context functionName provider loweredArguments
            Nothing -> case closedArtifactFunction context functionName
                maybeObligation of
              Just artifactName -> do
                recordProviderDecision context functionName
                  "artifact-specialization" artifactName
                lowerNamedDirect context artifactName allArguments
                  loweredArguments retTy
              Nothing -> do
                recordProviderDecision context functionName "implicit-retained"
                  (maybe "no-obligation"
                    (\obligation -> oblClass obligation ++ "(" ++
                      intercalate "," (oblTypeArgs obligation) ++ ")")
                    maybeObligation)
                pure (CLMIAP (CLMID functionName) loweredArguments)

-- Semantic helper calls in portable defaults are specialized during artifact
-- planning. Reconnect the checked obligation to that exact Stage-R identity;
-- RuntimeCore must never receive the generic implicit-dispatch spelling.
closedArtifactFunction
  :: LowerContext -> Name -> Maybe SemanticObligation -> Maybe Name
closedArtifactFunction context functionName maybeObligation = do
  obligation <- maybeObligation
  let typeNames = oblTypeArgs obligation
      artifactName = mkSpecKey functionName typeNames
  if not (Prelude.null typeNames)
      && Prelude.all isConcreteTypeName typeNames
    then case Map.lookup artifactName (lowerCanonicalStageRMap context) of
      Just lambda | Prelude.null (elabLamEvidence lambda) -> Just artifactName
      _ -> Nothing
    else Nothing

-- Target declarations are intentionally allowed to omit types already fixed
-- by the canonical algebra member. Recover those checked types from the exact
-- evidence obligation before the target body crosses Stage-R. This keeps
-- declarative providers concise without letting untyped target-local calls
-- reintroduce open dispatch.
enrichSemanticTarget
  :: LowerContext -> Name -> Maybe SemanticObligation -> Lambda -> Lambda
enrichSemanticTarget _ _ Nothing provider = provider
enrichSemanticTarget context providerKey (Just obligation) provider =
  case resolveEvidenceNames (oblClass obligation) concreteTypeNames
      (oblTag obligation) (lowerEnvironment context) of
    EvidenceResolved evidenceMatch ->
      enrichTargetMethod context (matchedEvidence evidenceMatch)
        (instantiateEvidenceTypeArgs evidenceMatch) (oblMethod obligation) provider
    _ -> provider
  where
    concreteTypeNames = case parseInstanceKey providerKey of
      Just (_, typeNames, _) -> Prelude.map stripSpecializationMarker typeNames
      Nothing -> oblTypeArgs obligation

    stripSpecializationMarker ('$':rest) = rest
    stripSpecializationMarker typeName = typeName

enrichWitnessTarget :: LowerContext -> SemanticWitness -> Lambda -> Lambda
enrichWitnessTarget context witness@InstanceWitness{} provider =
  case matchingEvidence of
    [evidenceMatch] -> enrichTargetMethod context
      (matchedEvidence evidenceMatch)
      (instantiateEvidenceTypeArgs evidenceMatch)
      (witnessMethod witness) provider
    _ -> provider
  where
    env = lowerEnvironment context
    structureNames = nub
      [ evidenceStructure declaration
      | declarations <- Map.elems (evidenceDecls env)
      , declaration <- declarations
      , witnessMethod witness `Prelude.elem` evidenceMethods declaration
      ]
    matchingEvidence =
      [ evidenceMatch
      | structureName <- structureNames
      , EvidenceResolved evidenceMatch <-
          [resolveEvidence structureName (witnessTypeArgs witness)
            (witnessTag witness) env]
      , let declaration = matchedEvidence evidenceMatch
            candidateKey = mkInstanceKey (witnessMethod witness)
              (evidenceProviderTypeNames evidenceMatch)
              (evidenceTag declaration)
      , candidateKey == witnessKey witness
      ]
enrichWitnessTarget _ _ provider = provider

-- A resolved canonical instance may delegate to a target-owned implementation.
-- Select that implementation before emitting the canonical evidence telescope;
-- otherwise every arithmetic call allocates a tuple of method closures only to
-- project one statically known member from it. Calls without an available target
-- provider retain the ordinary first-class evidence representation.
lowerCanonicalCall :: LowerContext -> Name -> [ElabArg] -> [CLMExpr] -> Expr
                   -> LowerM CLMExpr
lowerCanonicalCall context instanceKey allArguments loweredArguments retTy = do
  evidence <- materializeCallEvidence context instanceKey allArguments retTy
  let callArguments = evidence ++ loweredArguments
  direct <- case Map.lookup instanceKey (instanceLambdas (lowerEnvironment context)) of
    Just canonical -> directCanonicalTarget context instanceKey canonical callArguments
    Nothing -> pure Nothing
  case direct of
    Just (DirectCanonicalProvider targetKey targetProvider targetArguments) ->
      inlineProvider context targetKey targetProvider targetArguments
    Just (DirectCanonicalExpression expression) ->
      resolveProviderDispatch context (Set.singleton instanceKey) expression
    Nothing -> pure (CLMAPP (CLMID instanceKey) callArguments)

-- Target selection overlays one exact evidence head. It must not globally
-- outrank a canonical provider for an earlier, more specific candidate.
resolveProviderByKey :: LowerContext -> [Name] -> Maybe ResolvedProvider
resolveProviderByKey context = go
  where
    go [] = Nothing
    go (key:rest) = case Map.lookup key (lowerTargetInstances context) of
      Just provider -> Just (ResolvedTarget key provider)
      Nothing -> case Map.lookup key (instanceLambdas (lowerEnvironment context)) of
        Just _ -> Just (ResolvedCanonical key)
        Nothing -> go rest

callResolutionKeys :: LowerContext -> Name -> Maybe SemanticObligation -> [ElabArg] -> Expr
                   -> [Name]
callResolutionKeys context functionName maybeObligation arguments retTy =
  let tag = maybeObligation >>= oblTag
      declaredTypes = maybe [] oblTypeArgs maybeObligation
      concreteDeclaredTypes = Prelude.filter isConcreteTypeName declaredTypes
      completeObligation = not (Prelude.null declaredTypes)
        && Prelude.length concreteDeclaredTypes == Prelude.length declaredTypes
      argumentTypes = nub $ mapMaybe argumentTypeName arguments
      resultTypes = maybe [] pure (typeHeadName (computationValueType retTy))
      combinedTypes = nub (argumentTypes ++ resultTypes ++ concreteDeclaredTypes)
      key typeNames = mkInstanceKey functionName typeNames tag
  in nub $ if completeObligation
      then [key concreteDeclaredTypes]
      else [key combinedTypes, key argumentTypes]
        ++ [key [typeName] | typeName <- argumentTypes]
        ++ [key [typeName] | typeName <- resultTypes]
  where
    argumentTypeName argument =
      typeHeadName (computationValueType
        (elabExprType context (elabArgExpr argument)))
        `orElse` typeHeadName (computationValueType
          (elabBinderType (elabArgBinder argument)))

inlineProvider :: LowerContext -> Name -> Lambda -> [CLMExpr] -> LowerM CLMExpr
inlineProvider context providerName provider arguments = do
  providerLambda <- lowerProviderLambda context providerName provider
  -- Preserve the exact selected evidence member while closing inherited
  -- defaults. Its carrier types identify artifact-local generic helpers.
  resolveProviderDispatch (context { lowerCurrentName = providerName })
    (Set.fromList [providerName, lowerCurrentName context])
    (applyCLMLam providerLambda arguments)

-- | Close a selected provider over Stage-R before it can contribute runtime
-- semantics. Failure is recorded on the artifact result; no alternative
-- Surface-to-runtime-core converter exists.
lowerProviderLambda :: LowerContext -> Name -> Lambda -> LowerM CLMLam
lowerProviderLambda context providerName provider =
  let prepared = (prepareProviderLambda context provider)
        { lamName = providerName }
  in case toStageRLambda (lowerEnvironment context) Map.empty
       (providerName, prepared) of
      Just (_, stageRLambda) -> lowerStageRProvider context stageRLambda
      Nothing -> do
        recordStageRProblem providerName provider
        pure (CLMLam [] (CLMERR
          ("provider '" ++ providerName ++ "' did not close over Stage-R")
          (lamSrcInfo provider)))

lowerStageRProvider :: LowerContext -> ElabLambda -> LowerM CLMLam
lowerStageRProvider context stageRLambda =
  let binders = retainedBinders (elabLamBinders stageRLambda)
      providerBinderTypes = Map.fromList
        [ (elabBinderName binder, elabBinderType binder)
        | binder <- binders
        ]
      providerContext = context
        { lowerBinderTypes = Map.union providerBinderTypes
            (lowerBinderTypes context)
        , lowerCurrentName = elabLamName stageRLambda
        }
      scope = Set.fromList (Prelude.map elabBinderName binders)
      variables = Prelude.map
        (binderToCLMVar (lowerEnvironment context)) binders
  in case stripAnn (elabLamBody stageRLambda) of
      ECase alternatives _ -> CLMLamCases variables <$>
        mapM (lowerAlternative providerContext scope) alternatives
      EMarker IntrinsicMarker -> pure (CLMLam [] CLMPRIMCALL)
      EMarker DeriveMarker -> pure (CLMLam [] CLMPRIMCALL)
      _ -> CLMLam variables <$>
        lowerExpr providerContext scope (elabLamBody stageRLambda)

-- Provider bodies selected during runtime-core construction recursively cross
-- Stage-R through 'lowerProviderLambda'.
resolveProviderDispatch :: LowerContext -> Set Name -> CLMExpr -> LowerM CLMExpr
resolveProviderDispatch context seen expression = case expression of
  CLMLAM lambda -> CLMLAM <$> resolveProviderLambda context seen lambda
  CLMBIND binder value -> CLMBIND binder <$>
    resolveProviderDispatch context seen value
  CLMAPP (CLMID providerKey) arguments
    | Just provider <- Map.lookup providerKey (lowerTargetInstances context)
    , not (Set.member providerKey seen) -> do
        loweredArguments <- mapM (resolveProviderDispatch context seen) arguments
        providerLambda <- lowerProviderLambda context providerKey provider
        let applied = applyCLMLam providerLambda loweredArguments
        resolveProviderDispatch context (Set.insert providerKey seen) applied
    | Just canonical <- Map.lookup providerKey
        (instanceLambdas (lowerEnvironment context))
    , body canonical /= Intrinsic
    , body canonical /= UNDEFINED
    , not (Set.member providerKey seen) -> do
        loweredArguments <- mapM (resolveProviderDispatch context seen) arguments
        direct <- directCanonicalTarget context providerKey canonical loweredArguments
        case direct of
          Just (DirectCanonicalProvider targetKey targetProvider targetArguments) -> do
            targetLambda <- lowerProviderLambda context targetKey targetProvider
            let targetApplied = applyCLMLam targetLambda targetArguments
            resolveProviderDispatch context
              (Set.insert targetKey (Set.insert providerKey seen)) targetApplied
          Just (DirectCanonicalExpression directExpression) ->
            resolveProviderDispatch context (Set.insert providerKey seen)
              directExpression
          Nothing -> do
            let specialized = prepareProviderLambda context canonical
            canonicalLambda <- lowerProviderLambda context providerKey specialized
            let applied = applyCLMLam canonicalLambda loweredArguments
            resolveProviderDispatch context (Set.insert providerKey seen) applied
    | Just request <- providerEffectRequest context providerKey -> do
        loweredArguments <- mapM (resolveProviderDispatch context seen) arguments
        pure (CLMEFFECT request loweredArguments)
  CLMAPP headExpr arguments -> CLMAPP
    <$> resolveProviderDispatch context seen headExpr
    <*> mapM (resolveProviderDispatch context seen) arguments
  CLMPAP (CLMID providerKey) arguments
    | Just canonical <- Map.lookup providerKey
        (instanceLambdas (lowerEnvironment context))
    , body canonical /= Intrinsic
    , body canonical /= UNDEFINED
    , not (Set.member providerKey seen) -> do
        loweredArguments <- mapM (resolveProviderDispatch context seen) arguments
        direct <- directCanonicalTarget context providerKey canonical loweredArguments
        case direct of
          Just (DirectCanonicalProvider targetKey targetProvider targetArguments) -> do
            targetLambda <- lowerProviderLambda context targetKey targetProvider
            let targetApplied = applyCLMLam targetLambda targetArguments
            resolveProviderDispatch context
              (Set.insert targetKey (Set.insert providerKey seen)) targetApplied
          Just (DirectCanonicalExpression directExpression) ->
            resolveProviderDispatch context (Set.insert providerKey seen)
              directExpression
          Nothing -> pure (CLMPAP (CLMID providerKey) loweredArguments)
  CLMPAP headExpr arguments -> CLMPAP
    <$> resolveProviderDispatch context seen headExpr
    <*> mapM (resolveProviderDispatch context seen) arguments
  CLMIAP (CLMID operationName) arguments -> do
    loweredArguments <- mapM (resolveProviderDispatch context seen) arguments
    case Map.lookup operationName (lowerHandlerOps context) of
      Just provider | not (Set.member operationName seen) -> do
        providerLambda <- lowerProviderLambda context operationName provider
        let applied = applyCLMLam providerLambda loweredArguments
        resolveProviderDispatch context (Set.insert operationName seen) applied
      _ -> case inheritedDefaultArtifact context operationName loweredArguments of
        Just (artifactName, artifactCall) -> do
          recordProviderDecision context operationName
            "portable-default-artifact" artifactName
          pure artifactCall
        Nothing -> case providerEffectRequest context operationName of
          Just request -> pure (CLMEFFECT request loweredArguments)
          Nothing -> pure (CLMIAP (CLMID operationName) loweredArguments)
  CLMIAP headExpr arguments -> CLMIAP
    <$> resolveProviderDispatch context seen headExpr
    <*> mapM (resolveProviderDispatch context seen) arguments
  CLMCON tag values -> CLMCON tag <$>
    mapM (resolveProviderDispatch context seen) values
  CLMTUPLE fields -> CLMTUPLE <$>
    mapM (\(fieldName, value) ->
      (fieldName,) <$> resolveProviderDispatch context seen value) fields
  CLMFieldAccess field value -> CLMFieldAccess field <$>
    resolveProviderDispatch context seen value
  CLMCASE checks bodyExpr -> CLMCASE
    <$> mapM (resolveProviderCheck context seen) checks
    <*> resolveProviderDispatch context seen bodyExpr
  CLMPROG values -> CLMPROG <$>
    mapM (resolveProviderDispatch context seen) values
  CLMTYPED value valueType -> CLMTYPED
    <$> resolveProviderDispatch context seen value
    <*> resolveProviderDispatch context seen valueType
  CLMARRAY values -> CLMARRAY <$>
    mapM (resolveProviderDispatch context seen) values
  CLMVECTOR values -> CLMVECTOR <$>
    mapM (resolveProviderDispatch context seen) values
  CLMMCALL receiver methodName arguments -> CLMMCALL
    <$> resolveProviderDispatch context seen receiver
    <*> pure methodName
    <*> mapM (resolveProviderDispatch context seen) arguments
  CLMSCALL receiver methodName arguments -> CLMSCALL
    <$> resolveProviderDispatch context seen receiver
    <*> pure methodName
    <*> mapM (resolveProviderDispatch context seen) arguments
  CLMNEW className arguments -> CLMNEW className <$>
    mapM (resolveProviderDispatch context seen) arguments
  CLMEFFECT request arguments -> CLMEFFECT (contextualizeHandlerRequest context request) <$>
    mapM (resolveProviderDispatch context seen) arguments
  CLMREQUEST request arguments continuation -> CLMREQUEST
    (contextualizeHandlerRequest context request)
    <$> mapM (resolveProviderDispatch context seen) arguments
    <*> resolveProviderLambda context seen continuation
  CLMRESUME value -> CLMRESUME <$> resolveProviderDispatch context seen value
  CLMHANDLE bodyExpr handler -> CLMHANDLE
    <$> resolveProviderDispatch context seen bodyExpr
    <*> resolveProviderHandler context seen handler
  CLMENSURE bodyExpr finalizer -> CLMENSURE
    <$> resolveProviderDispatch context seen bodyExpr
    <*> resolveProviderDispatch context seen finalizer
  _ -> pure expression

-- Target instances may inherit portable structure defaults. Those defaults
-- have crossed Stage-R, but a generic helper call in the inherited body still
-- carries implicit-dispatch intent while the provider is being inlined. Close
-- it only against a verified specialization in this immutable artifact.
inheritedDefaultArtifact
  :: LowerContext -> Name -> [CLMExpr] -> Maybe (Name, CLMExpr)
inheritedDefaultArtifact context functionName arguments = do
  (_, providerTypes, _) <- parseInstanceKey (lowerCurrentName context)
  let concreteTypes =
        [ stripSpecializationMarker typeName
        | typeName <- providerTypes
        , not (Prelude.null typeName)
        ]
      candidates =
        [ mkSpecKey functionName concreteTypes
        | not (Prelude.null concreteTypes)
        ]
  artifactName <- find closedArtifact candidates
  pure (artifactName, CLMAPP (CLMID artifactName) arguments)
  where
    closedArtifact candidate = case Map.lookup candidate
        (lowerCanonicalStageRMap context) of
      Just lambda -> Prelude.null (elabLamEvidence lambda)
      Nothing -> False

    stripSpecializationMarker ('$':rest) = rest
    stripSpecializationMarker typeName = typeName

-- Recover an effect request from the exact checked slot context carried into
-- lowering. This covers parameterized contracts and repeated operation names;
-- the legacy fallback exists only for one unambiguous non-parameterized
-- operation when no contextual slot was available.
providerEffectRequest :: LowerContext -> Name -> Maybe EffectRequest
providerEffectRequest context sourceName = do
  operationIds <- Map.lookup sourceName (effectOps environment)
  (operationId, slot, effectTy, declaration, operation) <-
    case contextualCandidates operationIds of
      [single] -> Just single
      [] -> legacyCandidate operationIds
      _ -> Nothing
  pure EffectRequest
    { requestOperation = operationId
    , requestSlot = slot
    , requestRowLabel = slotLabel slot
    , requestEffectType = effectTy
    , requestResultType = instantiateOperationResult declaration effectTy operation
    , requestResumption = effectResumptionMode declaration
    }
  where
    environment = lowerEnvironment context

    contextualCandidates operationIds =
      [ (operationId, slot, effectTy, declaration, operation)
      | operationId <- operationIds
      , (slot, effectTy) <- lowerEffectSlots context
      , slotEffect slot == operationEffect operationId
      , effectTypeHead effectTy == Just (operationEffect operationId)
      , Just declaration <- [Map.lookup (operationEffect operationId)
          (effectDecls environment)]
      , operation <- effectOperations declaration
      , lamName operation == operationName operationId
      ]

    legacyCandidate [operationId] = do
      declaration <- Map.lookup (operationEffect operationId)
        (effectDecls environment)
      if Prelude.null (effectParameters declaration)
        then do
          operation <- case [candidate | candidate <- effectOperations declaration,
                                        lamName candidate == operationName operationId] of
            [single] -> Just single
            _ -> Nothing
          let effectTy = Id (operationEffect operationId)
              label = defaultEffectLabel (operationEffect operationId)
          slot <- effectSlotId label effectTy
          pure (operationId, slot, effectTy, declaration, operation)
        else Nothing
    legacyCandidate _ = Nothing

    instantiateOperationResult declaration effectTy operation =
      let effectArguments = case effectTy of
            App (Id _) arguments -> arguments
            _ -> []
          substitutions = Prelude.zip
            (Prelude.map name (effectParameters declaration)) effectArguments
      in Prelude.foldl (\resultTy (binder, argument) ->
           substTyVar binder argument resultTy) (lamType operation) substitutions

    defaultEffectLabel [] = "effect"
    defaultEffectLabel (first:rest) = lowerAscii first : rest
    lowerAscii character
      | character >= 'A' && character <= 'Z' =
          toEnum (fromEnum character + fromEnum 'a' - fromEnum 'A')
      | otherwise = character

-- Handler declarations are reusable recipes, so an unqualified request in a
-- recipe may initially carry its declaration-local default label.  Closing one
-- installation over Stage-R retargets it only when the checked lexical context
-- identifies one exact slot.  Qualified requests retain their selected label,
-- and repeated compatible contracts never fall back to a guess.
contextualizeHandlerRequest :: LowerContext -> EffectRequest -> EffectRequest
contextualizeHandlerRequest context request =
  case exactLabelCandidates of
    [selected] -> select selected
    [] -> case compatibleCandidates of
      [selected] -> select selected
      _ -> request
    _ -> request
  where
    compatibleCandidates =
      [ (slot, effectTy)
      | (slot, effectTy) <- lowerEffectSlots context
      , slotEffect slot == operationEffect (requestOperation request)
      , effectTypeHead effectTy == effectTypeHead (requestEffectType request)
      ]
    exactLabelCandidates =
      [ candidate
      | candidate@(slot, _) <- compatibleCandidates
      , slotLabel slot == requestRowLabel request
      ]
    select (slot, effectTy) = request
      { requestSlot = slot
      , requestRowLabel = slotLabel slot
      , requestEffectType = effectTy
      }

contextualizeCLMEffectRequests :: LowerContext -> CLMExpr -> CLMExpr
contextualizeCLMEffectRequests context = apply . traverseCLMExpr apply
  where
    apply expression = case expression of
      CLMEFFECT request arguments ->
        CLMEFFECT (contextualizeHandlerRequest context request) arguments
      CLMREQUEST request arguments continuation ->
        CLMREQUEST (contextualizeHandlerRequest context request)
          arguments continuation
      other -> other

resolveProviderLambda :: LowerContext -> Set Name -> CLMLam -> LowerM CLMLam
resolveProviderLambda context seen lambda = case lambda of
  CLMLam binders bodyExpr -> CLMLam binders <$>
    resolveProviderDispatch context seen bodyExpr
  CLMLamCases binders alternatives -> CLMLamCases binders <$>
    mapM (resolveProviderDispatch context seen) alternatives

resolveProviderHandler :: LowerContext -> Set Name -> CLMHandler -> LowerM CLMHandler
resolveProviderHandler context seen handler = do
  lets <- mapM (resolveNamedProviderExpr context seen) (clmHandlerLets handler)
  operations <- mapM (\(operation, value) ->
    (operation,) <$> resolveProviderDispatch context seen value)
    (clmHandlerOperations handler)
  returnClause <- case clmHandlerReturn handler of
    Nothing -> pure Nothing
    Just (binder, value) -> Just . (binder,) <$>
      resolveProviderDispatch context seen value
  finalizer <- mapM (resolveProviderDispatch context seen)
    (clmHandlerFinally handler)
  pure handler
    { clmHandlerLets = lets
    , clmHandlerOperations = operations
    , clmHandlerReturn = returnClause
    , clmHandlerFinally = finalizer
    }

resolveProviderCheck :: LowerContext -> Set Name -> CLMPatternCheck
                     -> LowerM CLMPatternCheck
resolveProviderCheck context seen check = case check of
  CLMCheckTag tag value -> CLMCheckTag tag <$>
    resolveProviderDispatch context seen value
  CLMCheckLit literal value -> CLMCheckLit literal <$>
    resolveProviderDispatch context seen value

resolveNamedProviderExpr :: LowerContext -> Set Name -> (Name, CLMExpr)
                         -> LowerM (Name, CLMExpr)
resolveNamedProviderExpr context seen (entryName, value) =
  (entryName,) <$> resolveProviderDispatch context seen value

recordStageRProblem :: Name -> Lambda -> LowerM ()
recordStageRProblem providerName provider =
  modify (\state -> state
    { lowerProblems = StageRLoweringProblem providerName (lamSrcInfo provider)
        "selected provider could not be closed into Stage-R"
        : lowerProblems state })

resolveTargetProvider :: HashMap Name Lambda -> Name -> [Name]
                      -> Maybe (Name, Lambda)
resolveTargetProvider providers functionName typeNames = firstPresent candidateKeys
  where
    uniqueTypes = nub typeNames
    candidateKeys = nub $
      [mkInstanceKey functionName typeNames Nothing,
       mkInstanceKey functionName uniqueTypes Nothing]
      ++ [mkInstanceKey functionName [typeName] Nothing | typeName <- uniqueTypes]
    firstPresent [] = Nothing
    firstPresent (key:rest) = case Map.lookup key providers of
      Just provider -> Just (key, provider)
      Nothing -> firstPresent rest

resolveCanonicalInstance :: LowerContext -> Name -> [Name] -> Maybe Name
                         -> Maybe SemanticObligation -> Maybe Name
resolveCanonicalInstance context functionName typeNames tag maybeObligation =
  let env = lowerEnvironment context
      exactKey = mkInstanceKey functionName typeNames tag
      exact = if Map.member exactKey (instanceLambdas env) then Just exactKey else Nothing
      structured = case maybeObligation of
        Just obligation ->
          case resolveEvidenceNames (oblClass obligation) typeNames tag env of
            EvidenceResolved evidenceMatch
              | functionName `Prelude.elem`
                    evidenceMethods (matchedEvidence evidenceMatch) ->
                  let candidate = matchedEvidence evidenceMatch
                      key = mkInstanceKey functionName
                        (evidenceProviderTypeNames evidenceMatch) (evidenceTag candidate)
                  in if Map.member key (instanceLambdas env) then Just key else Nothing
            _ -> Nothing
        Nothing -> Nothing
      compatibility = resolveCompatibleInstanceKey env functionName typeNames tag
  in structured `orElse` exact `orElse` compatibility

resolveCompatibleInstanceKey :: Environment -> Name -> [Name] -> Maybe Name -> Maybe Name
resolveCompatibleInstanceKey env functionName typeNames tag =
  let keys = sortOn id (Map.keys (instanceLambdas env))
      exactKeys =
        [ mkInstanceKey functionName typeNames tag
        , mkInstanceKey functionName (nub typeNames) tag
        ]
      singleKeys = [mkInstanceKey functionName [typeName] tag | typeName <- nub typeNames]
      candidates = Prelude.filter (`Prelude.elem` keys) (nub (exactKeys ++ singleKeys))
  in case candidates of
      [key] -> Just key
      _ -> Nothing

callTypeNames :: Maybe SemanticObligation -> [ElabArg] -> Expr -> [Name]
callTypeNames maybeObligation arguments retTy =
  let argumentTypes = mapMaybe
        (typeHeadName . computationValueType . elabBinderType . elabArgBinder)
        arguments
      declaredTypes = maybe [] oblTypeArgs maybeObligation
      concreteDeclaredTypes = Prelude.filter isConcreteTypeName declaredTypes
      hasCompleteObligation = not (Prelude.null declaredTypes)
        && Prelude.length concreteDeclaredTypes == Prelude.length declaredTypes
      inferredBase = nub (argumentTypes ++ concreteDeclaredTypes)
      inferredWithResult = case typeHeadName (computationValueType retTy) of
        Just resultType | resultType `Prelude.notElem` inferredBase ->
          inferredBase ++ [resultType]
        _ -> inferredBase
  in if hasCompleteObligation then concreteDeclaredTypes else inferredWithResult

materializeCallEvidence :: LowerContext -> Name -> [ElabArg] -> Expr
                        -> LowerM [CLMExpr]
materializeCallEvidence context functionName arguments retTy =
  case lookupStageRLambda context functionName of
    Nothing -> pure []
    Just callee -> mapM materialize (elabLamEvidence callee)
      where
        ordinaryBinders =
          [ binder
          | binder <- elabLamBinders callee
          , binderRole (elabBinderInfo binder) /= EvidenceRole
          , binderRelevance (elabBinderInfo binder) == Runtime
          ]
        substitutions = Map.fromListWith keepConsistent (Prelude.concat
          [ matchEvidenceTypeVariables typeVariables (elabBinderType binder)
              (argumentType argument)
          | (binder, argument) <- zip ordinaryBinders arguments
          ] ++ matchEvidenceTypeVariables typeVariables
            (elabLamType callee) (computationValueType retTy))
        typeVariables = Prelude.concatMap
          (oblTypeArgs . elabEvidenceObligation) (elabLamEvidence callee)
        materialize evidenceItem =
          let obligation = elabEvidenceObligation evidenceItem
              concreteTypes =
                [ fromMaybe (Id typeName) (Map.lookup typeName substitutions)
                | typeName <- oblTypeArgs obligation
                ]
          in case resolveEvidence (oblClass obligation) concreteTypes
                    (oblTag obligation) (lowerEnvironment context) of
              EvidenceResolved evidenceMatch -> do
                recordProviderDecision context functionName
                  "evidence-materialized"
                  (evidenceHeadText (matchedEvidence evidenceMatch))
                evidenceTuple evidenceMatch
              EvidenceMissing -> pure (CLMERR
                ("missing evidence while calling " ++ functionName
                  ++ ": " ++ oblClass obligation
                  ++ " at " ++ show concreteTypes
                  ++ maybe "" (" as " ++) (oblTag obligation)
                  ++ "; runtime parameter types: "
                  ++ show (Prelude.map elabBinderType ordinaryBinders)
                  ++ "; planning parameter types: "
                  ++ show (Prelude.map typ (params (elabLamSurface callee)))
                  ++ "; requirements: "
                  ++ show (lamRequires (elabLamSurface callee))
                  ++ "; call argument types: "
                  ++ show (Prelude.map argumentType arguments)
                  ++ "; available heads: " ++ intercalate ", "
                    [ evidenceHeadText declaration
                    | declarations <- Map.elems
                        (evidenceDecls (lowerEnvironment context))
                    , declaration <- declarations
                    , evidenceStructure declaration == oblClass obligation
                    ]) SourceInteractive)
              EvidenceAmbiguous candidates -> pure (CLMERR
                ("ambiguous evidence for " ++ oblClass obligation ++ ": "
                  ++ intercalate ", "
                    (Prelude.map (evidenceHeadText . matchedEvidence) candidates))
                SourceInteractive)
        evidenceTuple evidenceMatch =
          let candidate = matchedEvidence evidenceMatch
              concreteTypes = instantiateEvidenceTypeArgs evidenceMatch
              providerNames = evidenceProviderTypeNames evidenceMatch
          in CLMTUPLE <$> mapM
            (evidenceMethod candidate concreteTypes providerNames)
            (evidenceMethods candidate)
        evidenceMethod candidate concreteTypes concreteNames methodName = do
          let key = mkInstanceKey methodName concreteNames (evidenceTag candidate)
          value <- case Map.lookup key (lowerTargetInstances context) of
            Just provider -> providerFunctionValue context key
              (enrichTargetMethod context candidate concreteTypes methodName provider)
            Nothing -> pure $ case Map.lookup key (instanceLambdas (lowerEnvironment context)) of
              Just _ -> CLMID key
              Nothing -> CLMERR
                ("evidence method " ++ methodName ++ " has no implementation for "
                  ++ intercalate ", " concreteNames) SourceInteractive
          pure (Just methodName, value)
        keepConsistent replacement existing
          | replacement == existing = replacement
          | otherwise = existing
        argumentType argument =
          let expressionType = elabExprType context (elabArgExpr argument)
          in if expressionType == UNDEFINED
              then computationValueType (elabBinderType (elabArgBinder argument))
              else computationValueType expressionType

providerFunctionValue :: LowerContext -> Name -> Lambda -> LowerM CLMExpr
providerFunctionValue context providerName provider = do
  providerLambda <- lowerProviderLambda context providerName provider
  CLMLAM <$> resolveProviderLambda context (Set.singleton providerName)
    providerLambda

enrichTargetMethod :: LowerContext -> EvidenceDecl -> [Expr] -> Name -> Lambda
                   -> Lambda
enrichTargetMethod context candidate concreteTypes methodName targetLambda =
  case lookupType (evidenceStructure candidate) (lowerEnvironment context) of
    Just (Structure structureLambda _) ->
      case [signature | Function signature <- structureMembers structureLambda,
                       lamName signature == methodName] of
        (signature:_) ->
          let typeVariables = Prelude.map name (params structureLambda)
              substType ty = Prelude.foldl
                (\result (typeVariable, concreteType) ->
                  substTyVar typeVariable concreteType result)
                ty (zip typeVariables concreteTypes)
              targetParameters =
                [ targetParameter { typ = substType (typ signatureParameter) }
                | (targetParameter, signatureParameter) <-
                    zip (params targetLambda) (params signature)
                ]
          in targetLambda
              { params = targetParameters
              , lamType = substType (lamType signature)
              }
        [] -> targetLambda
    _ -> targetLambda
  where
    structureMembers structureLambda = case body structureLambda of
      DeclBlock members -> members
      _ -> []

matchTypeNames :: Expr -> Expr -> [(Name, Name)]
matchTypeNames (Id typeVariable) actual
  | isTypeVariable typeVariable
  , Just actualName <- typeHeadName actual = [(typeVariable, actualName)]
matchTypeNames (App (Id expectedName) expectedArguments)
               (App (Id actualName) actualArguments)
  | expectedName == actualName = Prelude.concat
      [matchTypeNames expected actual
      | (expected, actual) <- zip expectedArguments actualArguments]
matchTypeNames _ _ = []

lowerReprCast :: LowerContext -> Set Name -> ElabExpr -> Expr -> LowerM CLMExpr
lowerReprCast context scope value targetTy = do
  loweredValue <- lowerExpr context scope value
  let sourceTy = elabExprType context value
  pure $ case resolveReprCast sourceTy targetTy (lowerEnvironment context) of
    Right (ReprToStorage, evidence) -> CLMAPP
      (CLMID (reprToStorageKey evidence)) [loweredValue]
    Right (ReprFromStorage, evidence) -> CLMAPP
      (CLMID (reprFromStorageKey evidence)) [loweredValue]
    Left message -> CLMERR ("[Stage-R -> CLM] " ++ message) SourceInteractive

lowerRecordConstruct :: LowerContext -> Set Name -> Name -> [(Name, ElabExpr)]
                     -> LowerM CLMExpr
lowerRecordConstruct context scope recordName fields =
  case lookupConstructor recordName (lowerEnvironment context) of
    Just (constructor, tagIndex) -> do
      let ordered = orderRecordFields (params constructor) fields
      values <- mapM (lowerExpr context scope . snd) ordered
      pure (CLMCON (ConsTag recordName tagIndex) values)
    Nothing -> do
      values <- mapM (\(fieldName, value) ->
        (Just fieldName,) <$> lowerExpr context scope value) fields
      pure (CLMTUPLE values)

lowerRecordUpdate :: LowerContext -> Set Name -> ElabExpr -> [(Name, ElabExpr)]
                  -> Expr -> LowerM CLMExpr
lowerRecordUpdate context scope base updates resultTy = do
  loweredBase <- lowerExpr context scope base
  case typeHeadName resultTy >>= (\typeName -> recordConstructor typeName (lowerEnvironment context)) of
    Just (recordName, constructor, tagIndex) -> do
      let updateMap = Map.fromList updates
      fields <- mapM (fieldValue updateMap loweredBase) (zip [0..] (params constructor))
      pure (CLMCON (ConsTag recordName tagIndex) fields)
    Nothing -> pure (CLMERR
      ("[Stage-R -> CLM] cannot resolve record update type " ++ show resultTy)
      SourceInteractive)
  where
    fieldValue updateMap loweredBase (index, parameter) =
      case Map.lookup (name parameter) updateMap of
        Just value -> lowerExpr context scope value
        Nothing -> pure (CLMFieldAccess (name parameter, index) loweredBase)

orderRecordFields :: [Var] -> [(Name, ElabExpr)] -> [(Name, ElabExpr)]
orderRecordFields parameters fields =
  let byName = Map.fromList fields
      ordered = mapMaybe (\parameter ->
        (name parameter,) <$> Map.lookup (name parameter) byName) parameters
  in if Prelude.length ordered == Prelude.length fields then ordered else fields

recordConstructor :: Name -> Environment -> Maybe (Name, Lambda, Int)
recordConstructor typeName env =
  case lookupConstructor typeName env of
    Just (constructor, tagIndex) -> Just (typeName, constructor, tagIndex)
    Nothing -> find matchesType
      [(constructorName, constructor, tagIndex)
      | (constructorName, (constructor, tagIndex)) <- Map.toList (constructors env)]
  where
    matchesType (_, constructor, _) = typeHeadName (lamType constructor) == Just typeName

lowerHandle :: LowerContext -> Set Name -> ElabExpr
            -> [ElabHandlerInstallation] -> Expr -> LowerM CLMExpr
lowerHandle context scope bodyExpr installations resultType = do
  loweredBody <- lowerExpr context scope bodyExpr
  install (contextualizeCLMEffectRequests handlerContext loweredBody) installations
  where
    handlerContext = context
      { lowerEffectSlots = mergeEffectSlots
          (handlerEffectSlots resultType installations)
          (lowerEffectSlots context) }

    install current [] = pure current
    install current (installation:rest) = do
      inner <- install current rest
      wrapHandlerCLM handlerContext scope inner
        (Just (elabHandlerSlot installation, elabHandlerEffect installation))
        (elabHandlerValue installation)

handlerEffectSlots :: Expr -> [ElabHandlerInstallation]
                   -> [(EffectSlotId, Expr)]
handlerEffectSlots resultType installations = mergeEffectSlots
  (effectSlotsFromType resultType ++
    [(elabHandlerSlot installation, elabHandlerEffect installation) |
      installation <- installations]) []

mergeEffectSlots :: [(EffectSlotId, Expr)] -> [(EffectSlotId, Expr)]
                 -> [(EffectSlotId, Expr)]
mergeEffectSlots preferred fallback = nubBySlot (preferred ++ fallback)
  where
    nubBySlot [] = []
    nubBySlot (candidate@(slot, _):rest) = candidate
      : nubBySlot [entry | entry@(otherSlot, _) <- rest, otherSlot /= slot]

effectSlotsFromType :: Expr -> [(EffectSlotId, Expr)]
effectSlotsFromType typeExpr = case typeExpr of
  EffType row _ -> effectSlotsFromRow row
  Pi _ _ resultTy -> effectSlotsFromType resultTy
  Typed _ ty -> effectSlotsFromType ty
  LevelConstrained _ ty -> effectSlotsFromType ty
  _ -> []
  where
    effectSlotsFromRow row = case row of
      RowExtend label effectTy rest ->
        let remaining = effectSlotsFromRow rest
        in case effectSlotId label effectTy of
          Just slot -> (slot, effectTy) : remaining
          Nothing -> remaining
      RecordType fields _ -> mapMaybe fieldSlot fields
      _ -> []

    fieldSlot (label, effectTy)
      | effectTy == UNDEFINED = Nothing
      | otherwise = (, effectTy) <$> effectSlotId label effectTy

wrapHandlerCLM :: LowerContext -> Set Name -> CLMExpr
               -> Maybe (EffectSlotId, Expr) -> ElabExpr -> LowerM CLMExpr
wrapHandlerCLM context scope loweredBody checkedSlot handlerExpr =
  case handlerInvocation handlerExpr >>= (\(handlerName, arguments) ->
         (handlerName, arguments,) <$>
           Map.lookup handlerName (effectHandlers (lowerEnvironment context))) of
    Just (handlerName, handlerArguments, handlerInfo) -> do
      handlerScopeName <- freshHandlerScopeName handlerName
      loweredHandlerArguments <- mapM (lowerExpr context scope) handlerArguments
      recordProviderDecision context handlerName "handler-effect-slots"
        (show [(slotLabel slot, slotEffect slot) |
          (slot, _) <- lowerEffectSlots context])
      let declaredEffect = handlerEffectType handlerInfo
          actualEffect = case checkedSlot of
            Just (_, effectTy) -> effectTy
            Nothing -> fromMaybe declaredEffect
              (handlerEffectFromType (elabExprType context handlerExpr))
          selectedSlot = case checkedSlot of
            Just (slot, _) -> slot
            Nothing -> selectUniqueHandlerSlot actualEffect loweredBody
          effectName = maybe "" id (effectTypeHead actualEffect)
          implementations = handlerMembers handlerInfo
          effectDeclaration = Map.lookup effectName
            (effectDecls (lowerEnvironment context))
      let operationNames = case effectDeclaration of
            Just effectInfo -> Prelude.map lamName (effectOperations effectInfo)
            Nothing -> []
          operationLambdas =
            [lambda | Function lambda <- implementations,
                      lamName lambda `Prelude.elem` operationNames]
          localMembers =
            [member | member <- implementations, isHandlerLocal operationNames member]
          returnClauses = [(binder, value) |
            HandlerReturn binder value <- implementations]
          finalizers = [value | HandlerFinally value <- implementations]
          mode = maybe ResumptionAffine effectResumptionMode effectDeclaration
          handlerBindings = runtimeVars (handlerParameters handlerInfo)
            ++ [variable | Value variable _ <- localMembers]
            ++ [Var (lamName helper) UNDEFINED UNDEFINED |
                  Function helper <- localMembers]
      operations <- mapM
        (lowerHandlerLambda context actualEffect handlerBindings) operationLambdas
      lets <- mapM (lowerLocalMember handlerBindings) localMembers
      returnClause <- case returnClauses of
        (binder, value):_ -> do
          lowered <- lowerHandlerSurfaceBody context
            (handlerBindings ++ [binder]) value
          pure (Just (name binder, lowered))
        [] -> pure Nothing
      finalizer <- case finalizers of
        value:_ -> Just <$>
          lowerHandlerSurfaceBody context handlerBindings value
        [] -> pure Nothing
      let bindingRenames = Map.fromList
            [(name binding, CLMID (handlerScopeName ++ name binding)) |
              binding <- handlerBindings]
          renamedBinding binding = case Map.lookup (name binding) bindingRenames of
            Just (CLMID renamed) -> renamed
            _ -> name binding
          renameValue = simultBetaReduce bindingRenames
          renameReturn (binderName, value) =
            (binderName, simultBetaReduce
              (Map.delete binderName bindingRenames) value)
          handler = CLMHandler
            { clmHandlerName = handlerName
            , clmHandlerSlot = selectedSlot
            , clmHandlerEffect = actualEffect
            , clmHandlerMode = mode
            , clmHandlerLets = Prelude.map
                (\(bindingName, value) ->
                  (renameSourceName bindingName bindingRenames, renameValue value)) lets
            , clmHandlerOperations = Prelude.map
                (\(operation, value) -> (operation, renameValue value)) operations
            , clmHandlerReturn = renameReturn <$> returnClause
            , clmHandlerFinally = renameValue <$> finalizer
            }
          handled = CLMHANDLE loweredBody handler
          runtimeParameters = runtimeVars (handlerParameters handlerInfo)
          parameterVars = [(renamedBinding parameter,
            typeToCLM (lowerEnvironment context) (typ parameter)) |
              parameter <- runtimeParameters]
      pure $ if Prelude.null parameterVars
        then handled
        else CLMAPP (CLMLAM (CLMLam parameterVars handled)) loweredHandlerArguments
    Nothing -> pure loweredBody
  where
    isHandlerLocal operationNames (Function helper) =
      lamName helper `Prelude.notElem` operationNames && body helper /= UNDEFINED
    isHandlerLocal _ Value{} = True
    isHandlerLocal _ _ = False

    lowerLocalMember handlerBindings (Function helper) =
      (lamName helper,) <$> inlineProvider context (lamName helper)
        (prepareProviderLambdaWithBindings context handlerBindings helper) []
    lowerLocalMember handlerBindings (Value variable value) =
      (name variable,) <$>
        lowerHandlerSurfaceBody context handlerBindings value
    lowerLocalMember _ _ = pure ("#$invalid_handler_local", CLMEMPTY)

    renameSourceName sourceName renames = case Map.lookup sourceName renames of
      Just (CLMID renamed) -> renamed
      _ -> sourceName

freshHandlerScopeName :: Name -> LowerM Name
freshHandlerScopeName handlerName = do
  state <- get
  let serial = lowerHandlerScopes state
  modify (\current -> current { lowerHandlerScopes = serial + 1 })
  pure ("#$handler_scope_" ++ show serial ++ "_" ++ handlerName ++ "_")

lowerHandlerLambda :: LowerContext -> Expr -> [Var] -> Lambda
                   -> LowerM (EffectOperationId, CLMExpr)
lowerHandlerLambda context actualEffect handlerBindings lambda = do
  let effectName = fromMaybe "" (effectTypeHead actualEffect)
      inheritedLambda = inheritHandlerSignature context actualEffect lambda
      resolvedLambda = prepareProviderLambdaWithBindings
        context handlerBindings inheritedLambda
  lowered <- if body lambda == Intrinsic || body lambda == UNDEFINED
    then pure CLMPRIMCALL
    else CLMLAM <$> lowerProviderLambda context (lamName lambda) resolvedLambda
  resolved <- resolveProviderDispatch context Set.empty lowered
  pure (EffectOperationId effectName (lamName lambda), markResumeCalls resolved)

prepareProviderLambda :: LowerContext -> Lambda -> Lambda
prepareProviderLambda context =
  prepareProviderLambdaWithBindings context []

prepareProviderLambdaWithBindings :: LowerContext -> [Var] -> Lambda -> Lambda
prepareProviderLambdaWithBindings context ambientBindings lambda =
  let typeEnvironment = Map.fromList
        [(name parameter, typeName) |
          parameter <- runtimeVars (ambientBindings ++ params lambda),
          Just typeName <- [typeHeadName (typ parameter)]]
      typedResume expression = case expression of
        App (Id "resume") arguments
          | lamType lambda /= UNDEFINED ->
              Typed (App (Id "resume") arguments) (lamType lambda)
        other -> other
      annotatedBody = traverseExpr typedResume (body lambda)
      resolvedBody = resolveImplicitCalls False MonoFull
        (lowerEnvironment context)
        (lowerTargetInstances context)
        (lowerHandlerOps context)
        typeEnvironment
        (typeHeadName (lamType lambda))
        annotatedBody
  in lambda { body = resolvedBody }

canonicalTargetProvider
  :: LowerContext
  -> Name
  -> Lambda
  -> CLMExpr
  -> Maybe (Name, Lambda, [CLMExpr])
canonicalTargetProvider context providerKey canonical expression = do
  (_method, typeNames, keyTag) <- parseInstanceKey providerKey
  (calledMethod, arguments) <- providerCall expression
  let (targetMethod, targetTypes, delegatedTag) =
        case parseInstanceKey calledMethod of
          Just (methodName, delegatedTypes, methodTag) ->
            ( methodName
            , if Prelude.null delegatedTypes then typeNames else delegatedTypes
            , methodTag
            )
          Nothing -> (calledMethod, typeNames, Nothing)
      candidateTags = nub
        (canonicalEvidenceTags context providerKey canonical
          ++ [delegatedTag, keyTag, Nothing])
      candidates =
        [ (targetKey, provider)
        | requirementTag <- candidateTags
        , let targetKey = mkInstanceKey targetMethod targetTypes requirementTag
        , Just provider <- [Map.lookup targetKey (lowerTargetInstances context)]
        ]
  (targetKey, provider) <- case candidates of
    candidate:_ -> Just candidate
    [] -> Nothing
  pure (targetKey, provider, arguments)
  where
    -- Checked Stage-R makes a `requires` call explicit as a projection from
    -- its evidence binder.  That projection carries the same statically known
    -- member identity as the pre-elaboration named call and must therefore be
    -- eligible for the selected target overlay.  Treating it as an arbitrary
    -- closure call would rebuild an evidence record in every arithmetic hot
    -- path and throw away target devirtualization.
    providerCall candidate = case candidate of
      CLMIAP headExpr callArguments ->
        (, callArguments) <$> providerHead headExpr
      CLMAPP headExpr callArguments ->
        (, callArguments) <$> providerHead headExpr
      CLMPAP headExpr callArguments ->
        (, callArguments) <$> providerHead headExpr
      CLMTYPED inner _ -> providerCall inner
      _ -> Nothing

    providerHead headExpr = case headExpr of
      CLMID methodName -> Just methodName
      CLMFieldAccess (methodName, _) _ -> Just methodName
      CLMTYPED inner _ -> providerHead inner
      _ -> Nothing

canonicalEvidenceTags :: LowerContext -> Name -> Lambda -> [Maybe Name]
canonicalEvidenceTags context providerKey canonical = stageRTags ++ surfaceTags
  where
    stageRTags = case Map.lookup providerKey (lowerCanonicalStageRMap context) of
      Nothing -> []
      Just stageRLambda ->
        [ oblTag (elabEvidenceObligation evidence)
        | evidence <- elabLamEvidence stageRLambda
        ]
    surfaceTags = [Just tag | NamedRef _ tag <- lamRequires canonical]

-- A canonical declaration's evidence argument has no runtime slot in its
-- selected target refinement. Erase it only while discovering the target
-- operation; the requirement tag still selects the exact provider below.
directCanonicalTarget
  :: LowerContext
  -> Name
  -> Lambda
  -> [CLMExpr]
  -> LowerM (Maybe DirectCanonicalTarget)
directCanonicalTarget context providerKey canonical arguments
  -- Do not rediscover a target implementation by recursively lowering the
  -- canonical provider that is already being lowered.  Recursive canonical
  -- instances (for example Convertible(Nat, Int)) must retain their recursive
  -- call to the artifact function; attempting to inline them here expands the
  -- provider without a fixed point and exhausts memory.
  | providerKey == lowerCurrentName context = do
      recordProviderDecision context providerKey "recursive-retained" providerKey
      pure Nothing
  | otherwise = do
      let specialized = prepareProviderLambda context canonical
          providerShapeLambda = specialized { lamRequires = [] }
          -- Stage-R materializes one leading evidence tuple per `requires`
          -- constraint. The selected refinement has no corresponding
          -- ordinary parameter once those constraints are erased, so do not feed
          -- evidence into its value binders while discovering the target method.
          valueArity = Prelude.length (runtimeVars (params providerShapeLambda))
          evidenceArity = case Map.lookup providerKey
              (lowerCanonicalStageRMap context) of
            Just stageRLambda -> Prelude.length (elabLamEvidence stageRLambda)
            Nothing -> Prelude.length (lamRequires canonical)
          suppliedEvidence = min evidenceArity
            (max 0 (Prelude.length arguments - valueArity))
          valueArguments = Prelude.drop suppliedEvidence arguments
      canonicalLambda <- case lookupStageRLambda context providerKey of
        Just stageRLambda -> lowerStageRProvider context stageRLambda
        Nothing -> do
          recordStageRProblem providerKey canonical
          pure (CLMLam [] (CLMERR
            ("provider '" ++ providerKey ++ "' has no closed Stage-R artifact")
            (lamSrcInfo canonical)))
      -- Provider discovery evaluates the checked member projection, not a
      -- runtime dictionary. Supplying one non-emitted placeholder per
      -- retained evidence binder exposes that projection while preserving
      -- the exact structure/tag identity already carried by Stage-R.
      let discoveryArguments = Prelude.replicate evidenceArity CLMEMPTY
            ++ valueArguments
          applied = applyCLMLam canonicalLambda discoveryArguments
      case canonicalTargetProvider context providerKey canonical applied of
        Just (targetKey, targetProvider, targetArguments) -> do
          recordProviderDecision context providerKey "direct-provider" targetKey
          pure $ Just
            (DirectCanonicalProvider targetKey targetProvider targetArguments)
        Nothing -> case canonicalArtifactDefault context providerKey applied of
          Just (artifactName, artifactCall) -> do
            recordProviderDecision context providerKey
              "portable-default-artifact" artifactName
            pure (Just (DirectCanonicalExpression artifactCall))
          Nothing -> case selectedExternCall context applied of
            Just externName -> do
              recordProviderDecision context providerKey "direct-extern" externName
              pure (Just (DirectCanonicalExpression applied))
            Nothing
              | primitiveTerminal applied -> do
                  recordProviderDecision context providerKey
                    "intrinsic-terminal" "primitive"
                  pure Nothing
              | otherwise -> do
                  recordProviderDecision context providerKey "evidence-retained"
                    (providerExpressionHead applied ++ "|tags="
                      ++ show (canonicalEvidenceTags context providerKey canonical))
                  pure Nothing

canonicalArtifactDefault
  :: LowerContext -> Name -> CLMExpr -> Maybe (Name, CLMExpr)
canonicalArtifactDefault context providerKey expression = do
  (_, providerTypes, _) <- parseInstanceKey providerKey
  (functionName, arguments) <- calledOperation expression
  let concreteTypes = Prelude.map stripSpecializationMarker providerTypes
      artifactName = mkSpecKey functionName concreteTypes
  lambda <- Map.lookup artifactName (lowerCanonicalStageRMap context)
  let runtimeArity = Prelude.length (retainedBinders (elabLamBinders lambda))
      runtimeArguments = Prelude.drop
        (max 0 (Prelude.length arguments - runtimeArity)) arguments
  if Prelude.null concreteTypes && not (Prelude.null (elabLamEvidence lambda))
    then Nothing
    else if Prelude.null (elabLamEvidence lambda)
      then Just (artifactName, CLMAPP (CLMID artifactName) runtimeArguments)
      else Nothing
  where
    calledOperation candidate = case candidate of
      CLMIAP headExpr arguments -> (, arguments) <$> operationHead headExpr
      CLMAPP headExpr arguments -> (, arguments) <$> operationHead headExpr
      CLMPAP headExpr arguments -> (, arguments) <$> operationHead headExpr
      CLMTYPED inner _ -> calledOperation inner
      _ -> Nothing

    operationHead headExpr = case headExpr of
      CLMID name -> Just name
      CLMFieldAccess (name, _) _ -> Just name
      CLMTYPED inner _ -> operationHead inner
      _ -> Nothing

    stripSpecializationMarker ('$':rest) = rest
    stripSpecializationMarker typeName = typeName

recordProviderDecision :: LowerContext -> Name -> String -> String -> LowerM ()
recordProviderDecision context canonical outcome target = modify $ \state -> state
  { lowerProviderDecisions = ProviderDecision
      { providerDecisionCaller = lowerCurrentName context
      , providerDecisionCanonical = canonical
      , providerDecisionOutcome = outcome
      , providerDecisionTarget = target
      }
      : lowerProviderDecisions state
  }

selectedExternCall :: LowerContext -> CLMExpr -> Maybe Name
selectedExternCall context expression = case expression of
  CLMAPP (CLMID externName) _
    | Set.member externName (lowerTargetExterns context) -> Just externName
  CLMTYPED inner _ -> selectedExternCall context inner
  _ -> Nothing

primitiveTerminal :: CLMExpr -> Bool
primitiveTerminal expression = case expression of
  CLMPRIMCALL -> True
  CLMAPP function _ -> primitiveTerminal function
  CLMPAP function _ -> primitiveTerminal function
  CLMIAP function _ -> primitiveTerminal function
  CLMTYPED inner _ -> primitiveTerminal inner
  _ -> False

providerExpressionHead :: CLMExpr -> String
providerExpressionHead expression = case expression of
  CLMAPP headExpr _ -> headName headExpr
  CLMPAP headExpr _ -> headName headExpr
  CLMIAP headExpr _ -> headName headExpr
  CLMTYPED inner _ -> providerExpressionHead inner
  _ -> clmNodeName expression
  where
    headName (CLMID name) = name
    headName (CLMFieldAccess (name, index) _) = name ++ "@field" ++ show index
    headName (CLMTYPED inner _) = headName inner
    headName other = clmNodeName other

    clmNodeName candidate = case candidate of
      CLMID _ -> "id"
      CLMLAM _ -> "lambda"
      CLMBIND _ _ -> "bind"
      CLMAPP _ _ -> "app"
      CLMPAP _ _ -> "pap"
      CLMIAP _ _ -> "iap"
      CLMCON _ _ -> "constructor"
      CLMTUPLE _ -> "tuple"
      CLMFieldAccess _ _ -> "field"
      CLMCASE _ _ -> "case"
      CLMPROG _ -> "program"
      CLMTYPED _ _ -> "typed"
      CLMARRAY _ -> "array"
      CLMVECTOR _ -> "vector"
      CLMMCALL _ _ _ -> "method"
      CLMSCALL _ _ _ -> "super"
      CLMNEW _ _ -> "new"
      CLMEFFECT _ _ -> "effect"
      CLMREQUEST _ _ _ -> "request"
      CLMRESUME _ -> "resume"
      CLMHANDLE _ _ -> "handle"
      CLMENSURE _ _ -> "ensure"
      CLMLIT _ -> "literal"
      CLMPRIMCALL -> "primitive"
      CLMERR _ _ -> "error"
      CLMEMPTY -> "empty"
      CLMU _ -> "universe"
      CLMREF _ -> "reference"
      CLMMUTARRAY _ -> "mutable-array"

inheritHandlerSignature :: LowerContext -> Expr -> Lambda -> Lambda
inheritHandlerSignature context actualEffect implementation =
  case Map.lookup effectName (effectDecls (lowerEnvironment context)) >>= findOperation of
    Nothing -> implementation
    Just declaration -> implementation
      { params = mergeParameters
          (params implementation) (Prelude.map substituteVar (params declaration))
      , lamType = if lamType implementation == UNDEFINED
          then substitute (lamType declaration)
          else lamType implementation
      }
  where
    effectName = fromMaybe "" (effectTypeHead actualEffect)
    effectArguments = case actualEffect of
      App (Id _) arguments -> arguments
      _ -> []
    effectParameters' = maybe [] effectParameters
      (Map.lookup effectName (effectDecls (lowerEnvironment context)))
    substitutions = Prelude.zip (Prelude.map name effectParameters') effectArguments
    substitute value = Prelude.foldl
      (\current (binder, argument) -> substTyVar binder argument current)
      value substitutions
    substituteVar parameter = parameter { typ = substitute (typ parameter) }
    findOperation declaration = find
      ((== lamName implementation) . lamName) (effectOperations declaration)
    mergeParameters [] expected = expected
    mergeParameters actual [] = actual
    mergeParameters (actual:rest) (expected:expectedRest) =
      let merged = if typ actual == UNDEFINED
            then actual { typ = typ expected }
            else actual
      in merged : mergeParameters rest expectedRest

lowerHandlerSurfaceBody :: LowerContext -> [Var] -> Expr -> LowerM CLMExpr
lowerHandlerSurfaceBody context parameters expression = do
  let synthetic = mkLambda "#$handler_clause" parameters expression UNDEFINED
      specialized = prepareProviderLambda context synthetic
  loweredLambda <- lowerProviderLambda context "#$handler_clause" specialized
  let lowered = case loweredLambda of
        CLMLam _ value -> markResumeCalls value
        CLMLamCases _ alternatives -> markResumeCalls
          (CLMAPP (CLMLAM (CLMLamCases [] alternatives)) [])
  resolveProviderDispatch context Set.empty lowered

markResumeCalls :: CLMExpr -> CLMExpr
markResumeCalls = mark . traverseCLMExpr mark
  where
    mark (CLMAPP (CLMID "resume") [value]) = CLMRESUME value
    mark (CLMIAP (CLMID "resume") [value]) = CLMRESUME value
    mark expression = expression

handlerInvocation :: ElabExpr -> Maybe (Name, [ElabExpr])
handlerInvocation expression = case expression of
  EAnn inner _ -> handlerInvocation inner
  EGlobal ref -> Just (elabRefName ref, [])
  EVar ref -> Just (elabRefName ref, [])
  ECall _ _ _ headExpr arguments _ _ -> do
    handlerName <- elabHeadName headExpr
    pure (handlerName, Prelude.map elabArgExpr arguments)
  _ -> Nothing

handlerEffectFromType :: Expr -> Maybe Expr
handlerEffectFromType (App (Id "__EffectHandler") [effectType]) = Just effectType
handlerEffectFromType (EffType _ valueType) = handlerEffectFromType valueType
handlerEffectFromType (Typed _ valueType) = handlerEffectFromType valueType
handlerEffectFromType (LevelConstrained _ valueType) = handlerEffectFromType valueType
handlerEffectFromType _ = Nothing

-- Legacy call-site overrides and deployment defaults enter lowering without a
-- source-level installation telescope. Defaults now pass an exact checked
-- slot; this fallback is retained only for an override and succeeds solely
-- when the lowered computation exposes one compatible slot.
selectUniqueHandlerSlot :: Expr -> CLMExpr -> EffectSlotId
selectUniqueHandlerSlot effectTy bodyExpr =
  case nub
    [ requestSlot request
    | request <- collectRequests bodyExpr
    , effectTypeHead (requestEffectType request) == effectTypeHead effectTy
    ] of
      [slot] -> slot
      [] -> fromMaybe invalid (effectSlotId (defaultLabel effectTy) effectTy)
      _ -> invalid
  where
    invalid = EffectSlotId "<ambiguous-handler-override>"
      (fromMaybe "<invalid-effect>" (effectTypeHead effectTy))
    defaultLabel ty = case effectTypeHead ty of
      Just [] -> "effect"
      Just (first:rest) -> Data.Char.toLower first : rest
      Nothing -> "effect"
    collectRequests expression = case expression of
      CLMEFFECT request arguments -> request : concatMap collectRequests arguments
      CLMREQUEST request arguments continuation -> request
        : concatMap collectRequests arguments
        ++ collectLambda continuation
      CLMLAM lambda -> collectLambda lambda
      CLMBIND _ value -> collectRequests value
      CLMAPP headExpr arguments -> collectRequests headExpr
        ++ concatMap collectRequests arguments
      CLMPAP headExpr arguments -> collectRequests headExpr
        ++ concatMap collectRequests arguments
      CLMCON _ arguments -> concatMap collectRequests arguments
      CLMTUPLE fields -> concatMap (collectRequests . snd) fields
      CLMIAP headExpr arguments -> collectRequests headExpr
        ++ concatMap collectRequests arguments
      CLMFieldAccess _ value -> collectRequests value
      CLMCASE checks value -> concatMap collectCheck checks ++ collectRequests value
      CLMPROG values -> concatMap collectRequests values
      CLMTYPED value valueType -> collectRequests value ++ collectRequests valueType
      CLMARRAY values -> concatMap collectRequests values
      CLMVECTOR values -> concatMap collectRequests values
      CLMMCALL receiver _ arguments -> collectRequests receiver
        ++ concatMap collectRequests arguments
      CLMSCALL receiver _ arguments -> collectRequests receiver
        ++ concatMap collectRequests arguments
      CLMNEW _ arguments -> concatMap collectRequests arguments
      CLMRESUME value -> collectRequests value
      CLMHANDLE value handler -> collectRequests value ++ collectHandler handler
      CLMENSURE value finalizer -> collectRequests value ++ collectRequests finalizer
      _ -> []
    collectLambda (CLMLam _ bodyExpr) = collectRequests bodyExpr
    collectLambda (CLMLamCases _ alternatives) = concatMap collectRequests alternatives
    collectCheck (CLMCheckTag _ value) = collectRequests value
    collectCheck (CLMCheckLit _ value) = collectRequests value
    collectHandler handler =
      concatMap (collectRequests . snd) (clmHandlerLets handler)
        ++ concatMap (collectRequests . snd) (clmHandlerOperations handler)
        ++ maybe [] (collectRequests . snd) (clmHandlerReturn handler)
        ++ maybe [] collectRequests (clmHandlerFinally handler)

lowerActionBlock :: LowerContext -> Set Name -> [ElabActionStmt] -> LowerM CLMExpr
lowerActionBlock context scope statements = case statements of
  [] -> pure (CLMTUPLE [])
  [EActionExpr expression] -> lowerExpr context scope expression
  [EActionBind _ expression] -> lowerExpr context scope expression
  [EActionLet _ expression] -> lowerExpr context scope expression
  EActionBind binderName expression : rest -> do
    first <- lowerExpr context scope expression
    let binder = syntheticBinder binderName
          (computationValueType (elabExprType context expression))
    continuation <- lowerNestedLambda context scope [binder]
      (EActionBlock rest UNDEFINED)
    pure (CLMIAP (CLMID "effectBind") [first, CLMLAM continuation])
  EActionLet binderName expression : rest -> do
    first <- lowerExpr context scope expression
    let binder = syntheticBinder binderName
          (computationValueType (elabExprType context expression))
    continuation <- lowerNestedLambda context scope [binder]
      (EActionBlock rest UNDEFINED)
    pure (CLMAPP (CLMLAM continuation) [first])
  EActionExpr expression : rest -> do
    first <- lowerExpr context scope expression
    let binder = syntheticBinder "_"
          (computationValueType (elabExprType context expression))
    continuation <- lowerNestedLambda context scope [binder]
      (EActionBlock rest UNDEFINED)
    pure (CLMIAP (CLMID "effectSeq") [first, CLMLAM continuation])

lowerOverrideCall :: LowerContext -> Set Name -> ElabExpr
                  -> [(Maybe Name, ElabExpr)] -> [ElabArg] -> TelescopeLayout
                  -> Expr -> LowerM CLMExpr
lowerOverrideCall context scope headExpr overrides arguments layout retTy = do
  let syntheticId = obligationSemanticId "override" "call" Nothing []
      syntheticOrigin = rootOrigin SourceInteractive
  inner <- lowerCall context scope syntheticId syntheticOrigin DirectCall
    headExpr arguments layout retTy
  Prelude.foldr wrap (pure inner) overrides
  where
    wrap (_, handlerExpr) accumulated = do
      bodyExpr <- accumulated
      wrapHandlerCLM context scope bodyExpr Nothing handlerExpr

lowerDowncast :: LowerContext -> [ElabArg] -> [CLMExpr] -> LowerM CLMExpr
lowerDowncast context sourceArguments loweredArguments = pure $
  case (sourceArguments, loweredArguments,
        lookupConstructor "Just" env, lookupConstructor "Nothing" env) of
    (targetArg : _, value : _, Just (_, justTag), Just (_, nothingTag))
      | Just targetClass <- elabHeadName (elabArgExpr targetArg)
      , Map.member targetClass (classDecls env) ->
          let valueName = "#$downcast_value"
              accepted = getAllSubclasses targetClass env
              success candidate = case Map.lookup candidate (classDecls env) of
                Just classMetadata -> CLMCASE
                  [CLMCheckTag (ConsTag candidate (cmTag classMetadata)) (CLMID valueName)]
                  (CLMCON (ConsTag "Just" justTag) [CLMID valueName])
                Nothing -> CLMERR
                  ("[Stage-R -> CLM] unknown downcast class " ++ candidate)
                  SourceInteractive
              cases = Prelude.map success accepted
                ++ [CLMCASE [] (CLMCON (ConsTag "Nothing" nothingTag) [])]
          in CLMAPP (CLMLAM (CLMLamCases [(valueName, CLMEMPTY)] cases)) [value]
    _ -> CLMERR "[Stage-R -> CLM] malformed downcast" SourceInteractive
  where
    env = lowerEnvironment context

elabExprType :: LowerContext -> ElabExpr -> Expr
elabExprType context expression = case expression of
  EAnn _ ty -> ty
  EVar ref -> fromMaybe UNDEFINED (Map.lookup (elabRefName ref) (lowerBinderTypes context))
  EGlobal ref -> fromMaybe (globalType (elabRefName ref))
    (Map.lookup (elabRefName ref) (lowerBinderTypes context))
  EProject _ _ ty -> ty
  EIf _ _ _ ty -> ty
  ECase _ ty -> ty
  ECall _ _ _ _ _ _ ty -> ty
  EArray _ ty -> ty
  ETuple _ _ ty -> ty
  EConstructor _ _ _ ty -> ty
  EExistentialPack _ _ _ _ _ ty -> ty
  EExistentialUnpack _ _ _ _ _ ty -> ty
  EUnary _ _ ty -> ty
  EBinary _ _ _ ty -> ty
  EReprCast _ _ ty -> ty
  ECoerce _ _ toTy -> toTy
  ERecordConstruct _ _ ty -> ty
  ERecordUpdate _ _ ty -> ty
  EHandleWith _ _ ty -> ty
  EActionBlock _ ty -> ty
  ETargetSwitch _ ty -> ty
  EOverrideCall _ _ _ _ ty -> ty
  ELit literal -> literalType literal
  _ -> UNDEFINED
  where
    env = lowerEnvironment context
    globalType name = case lookupConstructor name env of
      Just (constructor, _) -> lamType constructor
      Nothing -> maybe UNDEFINED lamType (lookupLambdaRep ElabLambdaRep name env)

literalType :: Literal -> Expr
literalType literal = case literal of
  LInt _ -> Id "Int"
  LFloat _ -> Id "Float64"
  LChar _ -> Id "Char"
  LString _ -> Id "String"
  LInt8 _ -> Id "Int8"
  LInt16 _ -> Id "Int16"
  LInt32 _ -> Id "Int32"
  LInt64 _ -> Id "Int64"
  LWord8 _ -> Id "UInt8"
  LWord16 _ -> Id "UInt16"
  LWord32 _ -> Id "UInt32"
  LWord64 _ -> Id "UInt64"
  _ -> UNDEFINED

typeToCLM :: Environment -> Expr -> CLMExpr
typeToCLM env typeExpr = case typeExpr of
  Id name -> CLMID name
  App headExpr arguments -> CLMAPP (typeToCLM env headExpr)
    (Prelude.map (typeToCLM env) arguments)
  U level -> CLMU level
  Typed _ ty -> typeToCLM env ty
  LevelConstrained _ ty -> typeToCLM env ty
  _ -> CLMEMPTY

elabHeadName :: ElabExpr -> Maybe Name
elabHeadName expression = case expression of
  EGlobal ref -> Just (elabRefName ref)
  EVar ref -> Just (elabRefName ref)
  EAnn inner _ -> elabHeadName inner
  EProject (fieldName, _) _ _ -> Just fieldName
  _ -> Nothing

typeHeadName :: Expr -> Maybe Name
typeHeadName typeExpr = case typeExpr of
  Id name -> Just name
  App headExpr _ -> typeHeadName headExpr
  Typed _ ty -> typeHeadName ty
  LevelConstrained _ ty -> typeHeadName ty
  _ -> Nothing

-- Effects belong to evaluation, not to the carrier selected for structure
-- evidence. A call such as @read() + 1@ therefore dispatches Num/Eq for Int,
-- while preserving the read effect on the enclosing computation.
computationValueType :: Expr -> Expr
computationValueType typeExpr = case typeExpr of
  EffType _ valueType -> computationValueType valueType
  Typed _ ty -> computationValueType ty
  LevelConstrained _ ty -> computationValueType ty
  _ -> typeExpr

runtimeArity :: LowerContext -> Name -> Maybe Int
runtimeArity context functionName =
  case lookupStageRLambda context functionName of
    Just lambda -> Just (Prelude.length (retainedBinders (elabLamBinders lambda)))
    Nothing -> Prelude.length . runtimeVars . params <$>
      lookupLambdaRep ElabLambdaRep functionName (lowerEnvironment context)

lookupStageRLambda :: LowerContext -> Name -> Maybe ElabLambda
lookupStageRLambda context functionName =
  case Map.lookup functionName (lowerCanonicalStageRMap context) of
    -- The artifact map is already closed and specialized by planning. It is
    -- authoritative for exact artifact identities, including the evidence
    -- telescope of generated generic-instance specializations.
    Just artifactStageR -> Just artifactStageR
    Nothing -> case (surfaceLambda, baseStageR) of
      (Just surface, Just stageR) -> Just
        (specializeElabLambdaTypes env functionName surface stageR)
      (_, stageR) -> stageR
  where
    env = lowerEnvironment context
    surfaceLambda = lookupLambdaRep ElabLambdaRep functionName env
      `orElse` lookupInstanceLambdaByKeyRep ElabLambdaRep functionName env
    baseStageR = lookupStageR functionName `orElse`
      (surfaceLambda >>= lookupStageR . lamName)
    lookupStageR name = Map.lookup name (topLambdasR env)
      `orElse` Map.lookup name (instanceLambdasR env)

withBinderType :: Name -> Expr -> LowerContext -> LowerContext
withBinderType binderName binderType context = context
  { lowerBinderTypes = Map.insert binderName binderType (lowerBinderTypes context) }

runtimeVars :: [Var] -> [Var]
runtimeVars = Prelude.filter isRuntimeVar

hasProviderOrInstance :: LowerContext -> Name -> Bool
hasProviderOrInstance context functionName =
  let prefix = functionName ++ "\0"
      matching key = key == functionName || take (Prelude.length prefix) key == prefix
  in Prelude.any matching (Map.keys (lowerTargetInstances context))
      || Prelude.any matching (Map.keys (instanceLambdas (lowerEnvironment context)))
      || Map.member functionName (lowerHandlerOps context)

isConcreteTypeName :: Name -> Bool
isConcreteTypeName [] = False
isConcreteTypeName (first:_) = first >= 'A' && first <= 'Z'

isTypeVariable :: Name -> Bool
isTypeVariable [] = False
isTypeVariable (first:_) = first >= 'a' && first <= 'z'

orElse :: Maybe a -> Maybe a -> Maybe a
orElse (Just value) _ = Just value
orElse Nothing fallback = fallback

syntheticBinder :: Name -> Expr -> ElabBinder
syntheticBinder binderName binderType = ElabBinder
  (obligationSemanticId binderName "action" Nothing [])
  binderName binderType defaultExplicitBinderInfo
  (rootOrigin SourceInteractive)

-- | Apply a specialization signature to an already checked Stage-R body.
-- Types and unresolved obligations are specialized; a resolved witness keeps
-- the selected declaration's provider key. Semantic identities, call intent,
-- source origin, and telescope slot identities remain untouched.
specializeElabLambdaTypes :: Environment -> Name -> Lambda -> ElabLambda -> ElabLambda
specializeElabLambdaTypes env specializedName specializedSurface stageRLambda =
  let stageBinders =
        [ binder
        | binder <- retainedBinders (elabLamBinders stageRLambda)
        , binderRole (elabBinderInfo binder) /= EvidenceRole
        ]
      -- Some planning lambdas materialize checked `requires` dictionaries as
      -- Surface parameters, while declarations that did not pass through the
      -- Stage-R planning projection retain only their source value telescope.
      -- Match evidence by its stable Stage-R binder name instead of assuming
      -- that every `requires` clause contributed a positional parameter.
      evidenceBinderNames =
        [ elabBinderName (elabEvidenceBinder evidenceItem)
        | evidenceItem <- elabLamEvidence stageRLambda
        ]
      surfaceBinders =
        [ binder
        | binder <- runtimeVars (params specializedSurface)
        , name binder `Prelude.notElem` evidenceBinderNames
        ]
      evidenceVariables = nub
        [ typeVariable
        | evidenceItem <- elabLamEvidence stageRLambda
        , typeVariable <- oblTypeArgs (elabEvidenceObligation evidenceItem)
        , isTypeVariable typeVariable
        ]
      keySubstitutions = case parseInstanceKey specializedName of
        Just (_, concreteTypes, _) ->
          let markedTypes =
                [ Id (stripSpecializationMarker concreteType)
                | concreteType <- concreteTypes
                , Prelude.take 1 concreteType == "$"
                ]
              exactTypes = Prelude.map (Id . stripSpecializationMarker)
                concreteTypes
              selectedTypes
                | Prelude.length markedTypes == Prelude.length evidenceVariables =
                    markedTypes
                | Prelude.null markedTypes
                    && Prelude.length exactTypes == Prelude.length evidenceVariables =
                    exactTypes
                | otherwise = []
          in zip evidenceVariables selectedTypes
        Nothing -> []
      substitutions = Map.fromListWith keepConsistent $ Prelude.concat
        [ inferTypeBindings (elabBinderType stageBinder) (typ surfaceBinder)
        | (stageBinder, surfaceBinder) <- zip stageBinders surfaceBinders
        ] ++ inferTypeBindings (elabLamType stageRLambda) (lamType specializedSurface)
          ++ keySubstitutions
      substType ty = Map.foldlWithKey'
        (\current typeVariable replacement ->
          substTyVar typeVariable replacement current) ty substitutions
      substTypeName typeName = case Map.lookup typeName substitutions of
        Just replacement -> semanticTypeKey replacement
        Nothing -> typeName
      substBinder binder = binder { elabBinderType = substType (elabBinderType binder) }
      substObligation obligation = obligation
        { oblTypeArgs = Prelude.map substTypeName (oblTypeArgs obligation)
        , oblExprArgs = Prelude.map substType (oblExprArgs obligation)
        }
      substWitness witness = case witness of
        InstanceWitness{} ->
          let typeTerms = Prelude.map substType (witnessTypeArgs witness)
          in witness
              { witnessTypeArgs = typeTerms }
        HandlerWitness{} -> witness
        LexicalEvidenceWitness{} ->
          let typeTerms = Prelude.map substType (witnessTypeArgs witness)
          in case resolveEvidence (witnessStructure witness) typeTerms
                    (witnessTag witness) env of
              EvidenceResolved evidenceMatch
                | witnessMethod witness `Prelude.elem`
                    evidenceMethods (matchedEvidence evidenceMatch) ->
                    let declaration = matchedEvidence evidenceMatch
                        providerTypes = evidenceProviderTypeNames evidenceMatch
                    in InstanceWitness
                        (witnessMethod witness)
                        (evidenceDeclId declaration)
                        (mkInstanceKey (witnessMethod witness) providerTypes
                          (witnessTag witness))
                        (instantiateEvidenceTypeArgs evidenceMatch)
                        (witnessTag witness)
              _ -> witness { witnessTypeArgs = typeTerms }
      substKind kind = case kind of
        SemanticCall obligation -> SemanticCall (substObligation obligation)
        HandlerCall obligation -> HandlerCall (substObligation obligation)
        EffectCall request -> EffectCall request
          { requestEffectType = substType (requestEffectType request)
          , requestResultType = substType (requestResultType request)
          }
        EvidenceCall witness -> EvidenceCall (substWitness witness)
        EvidenceFailureCall failure -> EvidenceFailureCall (failure
          { evidenceFailureObligation =
              substObligation (evidenceFailureObligation failure)
          , evidenceFailureTypes =
              Prelude.map substType (evidenceFailureTypes failure)
          })
        _ -> kind
      substField field = field
        { elabFieldBinder = substBinder (elabFieldBinder field)
        , elabFieldValue = substExpr (elabFieldValue field)
        }
      substArg argument = argument
        { elabArgExpr = substExpr (elabArgExpr argument)
        , elabArgBinder = substBinder (elabArgBinder argument)
        }
      substAlternative alternative = alternative
        { elabAltChecks = Prelude.map substExpr (elabAltChecks alternative)
        , elabAltBody = substExpr (elabAltBody alternative)
        }
      substStatement statement = case statement of
        EActionBind binderName value -> EActionBind binderName (substExpr value)
        EActionLet binderName value -> EActionLet binderName (substExpr value)
        EActionExpr value -> EActionExpr (substExpr value)
      substExpr expression = case expression of
        EEvidenceMember witness ty -> EEvidenceMember (substWitness witness) (substType ty)
        EType ty -> EType (substType ty)
        EAnn value ty -> EAnn (substExpr value) (substType ty)
        ELam binders bodyExpr retTy -> ELam (Prelude.map substBinder binders)
          (substExpr bodyExpr) (substType retTy)
        EAction binders bodyExpr retTy -> EAction (Prelude.map substBinder binders)
          (substExpr bodyExpr) (substType retTy)
        ELet bindings bodyExpr -> ELet
          [(substBinder binder, substExpr value) | (binder, value) <- bindings]
          (substExpr bodyExpr)
        EProject field value ty -> EProject field (substExpr value) (substType ty)
        EIf condition ifTrue ifFalse ty -> EIf (substExpr condition)
          (substExpr ifTrue) (substExpr ifFalse) (substType ty)
        ECase alternatives ty -> ECase (Prelude.map substAlternative alternatives)
          (substType ty)
        EPatternGuard check value -> EPatternGuard check (substExpr value)
        ECall callId origin kind headExpr arguments layout retTy ->
          ECall callId origin (substKind kind) (substExpr headExpr)
            (Prelude.map substArg arguments) layout (substType retTy)
        EArray values ty -> EArray (Prelude.map substExpr values) (substType ty)
        EList values -> EList (Prelude.map substExpr values)
        EVector values -> EVector (Prelude.map substExpr values)
        ETuple fields layout ty -> ETuple (Prelude.map substField fields) layout
          (substType ty)
        EConstructor tag fields layout ty -> EConstructor tag
          (Prelude.map substField fields) layout (substType ty)
        EExistentialPack witnesses hidden payloadBinders payload layout ty ->
          EExistentialPack (Prelude.map substType witnesses)
            (Prelude.map substBinder hidden) (Prelude.map substBinder payloadBinders)
            (substExpr payload) layout (substType ty)
        EExistentialUnpack hidden payloadBinder package bodyExpr layout ty ->
          EExistentialUnpack (Prelude.map substBinder hidden) (substBinder payloadBinder)
            (substExpr package) (substExpr bodyExpr) layout (substType ty)
        ESequence values -> ESequence (Prelude.map substExpr values)
        EBinding var value -> EBinding (var { typ = substType (typ var) }) (substExpr value)
        EUnary operator value ty -> EUnary operator (substExpr value) (substType ty)
        EBinary operator left right ty -> EBinary operator (substExpr left)
          (substExpr right) (substType ty)
        EReprCast value targetTy ty -> EReprCast (substExpr value)
          (substType targetTy) (substType ty)
        ECoerce value fromTy toTy -> ECoerce (substExpr value)
          (substType fromTy) (substType toTy)
        ERecordConstruct recordName fields ty -> ERecordConstruct recordName
          [(fieldName, substExpr value) | (fieldName, value) <- fields] (substType ty)
        ERecordUpdate base fields ty -> ERecordUpdate (substExpr base)
          [(fieldName, substExpr value) | (fieldName, value) <- fields] (substType ty)
        ERecordPattern recordName fields -> ERecordPattern recordName
          [(fieldName, substExpr value) | (fieldName, value) <- fields]
        EHandleWith bodyExpr installations ty -> EHandleWith (substExpr bodyExpr)
          [installation
            { elabHandlerEffect = substType (elabHandlerEffect installation)
            , elabHandlerValue = substExpr (elabHandlerValue installation)
            } | installation <- installations]
          (substType ty)
        EActionBlock statements ty -> EActionBlock
          (Prelude.map substStatement statements) (substType ty)
        ETargetSwitch branches ty -> ETargetSwitch
          [(target, substExpr value) | (target, value) <- branches] (substType ty)
        EOverrideCall headExpr overrides arguments layout retTy -> EOverrideCall
          (substExpr headExpr)
          [(label, substExpr value) | (label, value) <- overrides]
          (Prelude.map substArg arguments) layout (substType retTy)
        _ -> expression
      substEvidence evidenceItem = evidenceItem
        { elabEvidenceBinder = substBinder (elabEvidenceBinder evidenceItem)
        , elabEvidenceType = substType (elabEvidenceType evidenceItem)
        , elabEvidenceObligation = substObligation
            (elabEvidenceObligation evidenceItem)
        }
      specializedEvidence = Prelude.map substEvidence (elabLamEvidence stageRLambda)
      evidenceCanClose evidenceItem =
        let obligation = elabEvidenceObligation evidenceItem
            fallback = (oblClass obligation,
              Prelude.map Id (oblTypeArgs obligation))
            request = case stripEvidenceType (elabEvidenceType evidenceItem) of
              App (Id structureName) requestedTypes ->
                (structureName, requestedTypes)
              _ -> fallback
        in case request of
            (structureName, requestedTypes) ->
              case resolveEvidence structureName requestedTypes
                    (oblTag obligation) env of
                EvidenceResolved _ -> True
                _ -> False
      stripEvidenceType expression = case expression of
        SurfaceExpr.Implicit inner -> stripEvidenceType inner
        Typed _ annotation -> stripEvidenceType annotation
        LevelConstrained _ inner -> stripEvidenceType inner
        other -> other
      closedEvidenceIds =
        [ elabBinderId (elabEvidenceBinder evidenceItem)
        | evidenceItem <- specializedEvidence
        , evidenceCanClose evidenceItem
        ]
      retainedSpecializedEvidence = Prelude.filter
        (not . evidenceCanClose) specializedEvidence
      retainedSpecializedBinders = Prelude.filter
        (not . (`Prelude.elem` closedEvidenceIds) . elabBinderId)
        (Prelude.map substBinder (elabLamBinders stageRLambda))
      specialized = stageRLambda
        { elabLamName = specializedName
        , elabLamBinders = retainedSpecializedBinders
        , elabLamEvidence = retainedSpecializedEvidence
        , elabLamBody = substExpr (elabLamBody stageRLambda)
        , elabLamType = substType (elabLamType stageRLambda)
        , elabLamSurface = specializedSurface
        , elabLamOrigin = specializationOrigin
        }
      specializationOrigin
        | specializedName == elabLamName stageRLambda = elabLamOrigin stageRLambda
        | otherwise = childOrigin (elabLamOrigin stageRLambda) $
            mkSemanticId DeclarationIdentity (Just (elabLamId stageRLambda))
              (originSource (elabLamOrigin stageRLambda)) specializedName 0
  in resolveStageRLambdaEvidence env (completeStageRLambdaTypes specialized)
  where
    stripSpecializationMarker ('$':rest) = rest
    stripSpecializationMarker typeName = typeName
    keepConsistent replacement existing
      | replacement == existing = replacement
      | otherwise = existing

inferTypeBindings :: Expr -> Expr -> [(Name, Expr)]
inferTypeBindings patternType concreteType = case (patternType, concreteType) of
  (Id typeVariable, actual)
    | isTypeVariable typeVariable -> [(typeVariable, actual)]
  (App patternHead patternArgs, App concreteHead concreteArgs) ->
    inferTypeBindings patternHead concreteHead ++ Prelude.concat
      [inferTypeBindings patternArg concreteArg
      | (patternArg, concreteArg) <- zip patternArgs concreteArgs]
  (Telescope patternFields, Telescope concreteFields) -> Prelude.concat
    [inferTypeBindings patternField concreteField
    | ((_, patternField), (_, concreteField)) <- zip patternFields concreteFields]
  (Pi _ patternDomain patternCodomain, Pi _ concreteDomain concreteCodomain) ->
    inferTypeBindings patternDomain concreteDomain
      ++ inferTypeBindings patternCodomain concreteCodomain
  (Sigma _ patternDomain patternCodomain, Sigma _ concreteDomain concreteCodomain) ->
    inferTypeBindings patternDomain concreteDomain
      ++ inferTypeBindings patternCodomain concreteCodomain
  (RecordType patternFields _, RecordType concreteFields _) -> Prelude.concat
    [inferTypeBindings patternField concreteField
    | ((_, patternField), (_, concreteField)) <- zip patternFields concreteFields]
  (EffType patternRow patternResult, EffType concreteRow concreteResult) ->
    inferTypeBindings patternRow concreteRow
      ++ inferTypeBindings patternResult concreteResult
  (SurfaceExpr.Implicit patternInner, SurfaceExpr.Implicit concreteInner) ->
    inferTypeBindings patternInner concreteInner
  (Typed _ patternTy, actual) -> inferTypeBindings patternTy actual
  (LevelConstrained _ patternTy, actual) -> inferTypeBindings patternTy actual
  (actual, Typed _ concreteTy) -> inferTypeBindings actual concreteTy
  (actual, LevelConstrained _ concreteTy) -> inferTypeBindings actual concreteTy
  _ -> []
