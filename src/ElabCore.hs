{-# LANGUAGE DeriveGeneric #-}

module ElabCore where

import GHC.Generics (Generic)
import Data.Binary (Binary)
import Data.List (nub)
import qualified Data.Map.Strict as Map

import Surface (Name, Expr(..), Lambda, Literal, PatternCheck, ConsTag, Var(..), litTypeName)
import ElabMetadata (BinderInfo(..), Relevance(..), SemanticId(..), ElabOrigin)
import ElabObligation
  ( SemanticObligation, SemanticWitness, EvidenceFailure
  , evidenceFailureMessage
  )
import EffectCore (EffectRequest, EffectSlotId(..), effectTypeHead)
import Compiler.TypeTraversal (residualTypeProblems)

data ElabBinder = ElabBinder
  { elabBinderId :: SemanticId
  , elabBinderName :: Name
  , elabBinderType :: Expr
  , elabBinderInfo :: BinderInfo
  , elabBinderOrigin :: ElabOrigin
  } deriving (Show, Eq, Generic)

instance Binary ElabBinder

-- | One field of an n-ary dependent product. Products and lambda parameter
-- lists deliberately share 'ElabBinder': labels are binder names, field types
-- are binder domains, and relevance/multiplicity have exactly one meaning.
data ElabField = ElabField
  { elabFieldBinder :: ElabBinder
  , elabFieldValue :: ElabExpr
  } deriving (Show, Eq, Generic)

instance Binary ElabField

-- | The sole semantic erasure map from typed telescope positions to retained
-- runtime slots. Backends consume this map; they do not repeat relevance
-- heuristics. A missing runtime index means that the typed field is erased.
data TelescopeSlot = TelescopeSlot
  { telescopeFieldId :: SemanticId
  , telescopeTypedIndex :: Int
  , telescopeRuntimeIndex :: Maybe Int
  } deriving (Show, Eq, Generic)

instance Binary TelescopeSlot

newtype TelescopeLayout = TelescopeLayout
  { telescopeSlots :: [TelescopeSlot]
  } deriving (Show, Eq, Generic)

instance Binary TelescopeLayout

mkTelescopeLayout :: [ElabBinder] -> TelescopeLayout
mkTelescopeLayout binders = TelescopeLayout (go 0 0 binders)
  where
    go _ _ [] = []
    go typedIndex runtimeIndex (binder:rest) =
      let retained = binderRelevance (elabBinderInfo binder) == Runtime
          slot = TelescopeSlot
            (elabBinderId binder)
            typedIndex
            (if retained then Just runtimeIndex else Nothing)
          nextRuntime = if retained then runtimeIndex + 1 else runtimeIndex
      in slot : go (typedIndex + 1) nextRuntime rest

retainedElabFields :: [ElabField] -> TelescopeLayout -> [ElabField]
retainedElabFields fields (TelescopeLayout slots) =
  [ field
  | (field, slot) <- zip fields slots
  , telescopeRuntimeIndex slot /= Nothing
  ]

data ElabRef = ElabRef
  { elabRefId :: SemanticId
  , elabRefName :: Name
  , elabRefOrigin :: ElabOrigin
  } deriving (Show, Eq, Generic)

instance Binary ElabRef

data ElabArg = ElabArg
  { elabArgExpr :: ElabExpr
  , elabArgBinder :: ElabBinder
  } deriving (Show, Eq, Generic)

instance Binary ElabArg

elabArgInfo :: ElabArg -> BinderInfo
elabArgInfo = elabBinderInfo . elabArgBinder

retainedElabArgs :: [ElabArg] -> TelescopeLayout -> [ElabArg]
retainedElabArgs args (TelescopeLayout slots) =
  [ arg
  | (arg, slot) <- zip args slots
  , telescopeRuntimeIndex slot /= Nothing
  ]

data ElabCallKind
  = DirectCall
  | SemanticCall SemanticObligation
  | MethodCall Name
  | SuperCall Name
  | HandlerCall SemanticObligation
  | EffectCall EffectRequest
  | IntrinsicCall Name
  | EvidenceCall SemanticWitness
  | EvidenceFailureCall EvidenceFailure
  deriving (Show, Eq, Generic)

instance Binary ElabCallKind

data ElabAlt = ElabAlt
  { elabAltChecks :: [ElabExpr]
  , elabAltBody   :: ElabExpr
  } deriving (Show, Eq, Generic)

instance Binary ElabAlt

data ElabMarker
  = UndefinedMarker
  | IntrinsicMarker
  | DeriveMarker
  deriving (Show, Eq, Generic)

instance Binary ElabMarker

data ElabActionStmt
  = EActionBind Name ElabExpr
  | EActionLet Name ElabExpr
  | EActionExpr ElabExpr
  deriving (Show, Eq, Generic)

instance Binary ElabActionStmt

-- | One checked field of an ordered handler-installation telescope. The slot
-- identity is resolved by strict checking and survives until shared effect
-- lowering; target providers never repeat row-label selection.
data ElabHandlerInstallation = ElabHandlerInstallation
  { elabHandlerSlot :: EffectSlotId
  , elabHandlerEffect :: Expr
  , elabHandlerValue :: ElabExpr
  } deriving (Show, Eq, Generic)

instance Binary ElabHandlerInstallation

-- | A `requires` clause elaborates to an ordinary typed evidence binder plus
-- its structure/member telescope. The binder is implicit at the surface but
-- remains runtime-relevant until specialization proves it erasable.
data ElabEvidence = ElabEvidence
  { elabEvidenceBinder :: ElabBinder
  , elabEvidenceType :: Expr
  , elabEvidenceObligation :: SemanticObligation
  , elabEvidenceMembers :: [Name]
  } deriving (Show, Eq, Generic)

instance Binary ElabEvidence

data ElabExpr
  = EVar ElabRef
  | EGlobal ElabRef
  | EEvidenceMember SemanticWitness Expr
  | ELit Literal
  | EType Expr
  | EAnn ElabExpr Expr
  | ELam [ElabBinder] ElabExpr Expr
  | EAction [ElabBinder] ElabExpr Expr
  | ELet [(ElabBinder, ElabExpr)] ElabExpr
  | EProject (Name, Int) ElabExpr Expr
  | EIf ElabExpr ElabExpr ElabExpr Expr
  | ECase [ElabAlt] Expr
  | EPatternGuard PatternCheck ElabExpr
  | ECall SemanticId ElabOrigin ElabCallKind ElabExpr [ElabArg] TelescopeLayout Expr
  | EArray [ElabExpr] Expr
  | EList [ElabExpr]
  | EVector [ElabExpr]
  | ETuple [ElabField] TelescopeLayout Expr
  | EConstructor ConsTag [ElabField] TelescopeLayout Expr
  | EExistentialPack [Expr] [ElabBinder] [ElabBinder] ElabExpr TelescopeLayout Expr
  | EExistentialUnpack [ElabBinder] ElabBinder ElabExpr ElabExpr TelescopeLayout Expr
  | ESequence [ElabExpr]
  | EBinding Var ElabExpr
  | EUnary Name ElabExpr Expr
  | EBinary Name ElabExpr ElabExpr Expr
  | EReprCast ElabExpr Expr Expr
  | ECoerce ElabExpr Expr Expr
  | ERecordConstruct Name [(Name, ElabExpr)] Expr
  | ERecordUpdate ElabExpr [(Name, ElabExpr)] Expr
  | ERecordPattern Name [(Name, ElabExpr)]
  | EHandleWith ElabExpr [ElabHandlerInstallation] Expr
  | EActionBlock [ElabActionStmt] Expr
  | ETargetSwitch [(Name, ElabExpr)] Expr
  | EOverrideCall ElabExpr [(Maybe Name, ElabExpr)] [ElabArg] TelescopeLayout Expr
  | EError String
  | EDeclaration Expr
  | EMarker ElabMarker
  deriving (Show, Eq, Generic)

instance Binary ElabExpr

-- | Propagate already-checked expected types through Stage-R's structural
-- nodes. This pass never performs type inference or semantic lookup: it only
-- transfers a type across an annotation, branch, binder telescope, or result
-- position where the checker has already established that relationship.
completeStageRLambdaTypes :: ElabLambda -> ElabLambda
completeStageRLambdaTypes lambda = lambda
  { elabLamBody = completeStageRExprTypes locals (Just (elabLamType lambda))
      (elabLamBody lambda)
  }
  where
    locals = Map.fromList
      [(elabBinderId binder, elabBinderType binder)
      | binder <- elabLamBinders lambda]

completeStageRExprTypes :: Map.Map SemanticId Expr -> Maybe Expr
                        -> ElabExpr -> ElabExpr
completeStageRExprTypes initialLocals initialExpected = go initialLocals initialExpected
  where
    go locals expected expression = case expression of
      EVar _ -> expression
      EGlobal _ -> expression
      EEvidenceMember witness valueType ->
        EEvidenceMember witness (prefer valueType expected)
      ELit _ -> expression
      EType _ -> expression
      EAnn value annotation ->
        let completedAnnotation = prefer annotation expected
        in EAnn (go locals (known completedAnnotation) value) completedAnnotation
      ELam binders body resultType ->
        let (binders', lambdaResult) = completeFunctionBinders expected binders resultType
            locals' = extend binders' locals
        in ELam binders' (go locals' (known lambdaResult) body) lambdaResult
      EAction binders body resultType ->
        let (binders', actionResult) = completeFunctionBinders expected binders resultType
            locals' = extend binders' locals
        in EAction binders' (go locals' (known actionResult) body) actionResult
      ELet bindings body ->
        let (bindings', bodyLocals) = completeBindings locals bindings
        in ELet bindings' (go bodyLocals expected body)
      EProject field value resultType ->
        EProject field (go locals Nothing value) (prefer resultType expected)
      EIf condition trueBranch falseBranch resultType ->
        let completedType = prefer resultType expected
        in EIf (go locals Nothing condition)
             (go locals (known completedType) trueBranch)
             (go locals (known completedType) falseBranch) completedType
      ECase alternatives resultType ->
        let completedType = prefer resultType expected
        in ECase
          [ alternative
              { elabAltChecks = map (go locals Nothing) (elabAltChecks alternative)
              , elabAltBody = go locals (known completedType) (elabAltBody alternative)
              }
          | alternative <- alternatives
          ] completedType
      EPatternGuard check value -> EPatternGuard check (go locals Nothing value)
      ECall callId origin kind callee arguments layout resultType ->
        let completedResult = prefer resultType expected
            completedArguments =
              [ let value' = go locals (known (elabBinderType (elabArgBinder argument)))
                        (elabArgExpr argument)
                    inferred = expressionType locals value'
                    binder = elabArgBinder argument
                    binder' = binder
                      { elabBinderType = prefer (elabBinderType binder) inferred }
                in argument { elabArgExpr = value', elabArgBinder = binder' }
              | argument <- arguments
              ]
            calleeType = foldr
              (\argument codomain -> Pi Nothing
                (elabBinderType (elabArgBinder argument)) codomain)
              completedResult completedArguments
        in ECall callId origin kind (go locals (known calleeType) callee)
             completedArguments layout completedResult
      EArray values resultType -> EArray (map (go locals Nothing) values)
        (prefer resultType expected)
      EList values -> EList (map (go locals Nothing) values)
      EVector values -> EVector (map (go locals Nothing) values)
      ETuple fields layout resultType ->
        let completedType = prefer resultType expected
            expectedFields = telescopeFields completedType
            (fields', _) = completeFields locals expectedFields fields
        in ETuple fields' layout completedType
      EConstructor tag fields layout resultType ->
        let completedType = prefer resultType expected
            (fields', _) = completeFields locals [] fields
        in EConstructor tag fields' layout completedType
      EExistentialPack witnesses hidden payloadBinders payload layout resultType ->
        let hidden' = map completeBinder hidden
            payloadBinders' = map completeBinder payloadBinders
            locals' = extend hidden' locals
        in EExistentialPack witnesses hidden' payloadBinders'
             (go locals' Nothing payload) layout (prefer resultType expected)
      EExistentialUnpack hidden payloadBinder package body layout resultType ->
        let hidden' = map completeBinder hidden
            payloadBinder' = completeBinder payloadBinder
            bodyLocals = extend (hidden' ++ [payloadBinder']) locals
        in EExistentialUnpack hidden' payloadBinder'
             (go locals Nothing package) (go bodyLocals expected body) layout
             (prefer resultType expected)
      ESequence values -> ESequence (completeSequence locals expected values)
      EBinding variable value ->
        let value' = go locals (known (typ variable)) value
            variable' = variable { typ = prefer (typ variable) (expressionType locals value') }
        in EBinding variable' value'
      EUnary operator value resultType ->
        EUnary operator (go locals Nothing value) (prefer resultType expected)
      EBinary operator left right resultType -> EBinary operator
        (go locals Nothing left) (go locals Nothing right) (prefer resultType expected)
      EReprCast value targetType resultType ->
        EReprCast (go locals Nothing value) targetType (prefer resultType expected)
      ECoerce value sourceType targetType ->
        ECoerce (go locals (known sourceType) value) sourceType targetType
      ERecordConstruct name fields resultType -> ERecordConstruct name
        [(field, go locals Nothing value) | (field, value) <- fields]
        (prefer resultType expected)
      ERecordUpdate value fields resultType -> ERecordUpdate
        (go locals Nothing value)
        [(field, go locals Nothing fieldValue) | (field, fieldValue) <- fields]
        (prefer resultType expected)
      ERecordPattern name fields -> ERecordPattern name
        [(field, go locals Nothing value) | (field, value) <- fields]
      EHandleWith value handlers resultType -> EHandleWith
        (go locals expected value)
        [installation { elabHandlerValue = go locals Nothing
            (elabHandlerValue installation) } | installation <- handlers]
        (prefer resultType expected)
      EActionBlock statements resultType -> EActionBlock
        (map (completeStatement locals) statements) (prefer resultType expected)
      ETargetSwitch branches resultType -> ETargetSwitch
        [(target, go locals expected value) | (target, value) <- branches]
        (prefer resultType expected)
      EOverrideCall callee overrides arguments layout resultType ->
        let completedResult = prefer resultType expected
            completedArguments =
              [ argument { elabArgExpr = go locals
                  (known (elabBinderType (elabArgBinder argument)))
                  (elabArgExpr argument) }
              | argument <- arguments
              ]
            calleeType = foldr
              (\argument codomain -> Pi Nothing
                (elabBinderType (elabArgBinder argument)) codomain)
              completedResult completedArguments
        in EOverrideCall (go locals (known calleeType) callee)
             [(label, go locals Nothing value) | (label, value) <- overrides]
             completedArguments layout completedResult
      EError _ -> expression
      EDeclaration _ -> expression
      EMarker _ -> expression

    completeBinder binder = binder
      { elabBinderType = prefer (elabBinderType binder) Nothing }

    completeFunctionBinders expected binders declaredResult =
      case expected >>= functionDomains of
        Just (domains, resultType) ->
          (zipWith complete binders (domains ++ repeat UNDEFINED),
            prefer declaredResult (Just resultType))
        Nothing -> (map completeBinder binders, prefer declaredResult Nothing)
      where
        complete binder domain = binder
          { elabBinderType = prefer (elabBinderType binder) (known domain) }

    functionDomains expression = collect [] expression
      where
        collect domains (Pi _ domain codomain) = collect (domains ++ [domain]) codomain
        collect domains resultType = Just (domains, resultType)

    completeBindings locals [] = ([], locals)
    completeBindings locals ((binder, value):rest) =
      let value' = go locals (known (elabBinderType binder)) value
          binder' = binder
            { elabBinderType = prefer (elabBinderType binder) (expressionType locals value') }
          locals' = extend [binder'] locals
          (rest', finalLocals) = completeBindings locals' rest
      in ((binder', value') : rest', finalLocals)

    completeFields locals expectedTypes fields = loop locals expectedTypes fields
      where
        loop current _ [] = ([], current)
        loop current expectedFields (field:rest) =
          let binder = elabFieldBinder field
              expectedType = case expectedFields of
                (_, fieldType):_ -> Just fieldType
                [] -> Nothing
              binderType = prefer (elabBinderType binder) expectedType
              value' = go current (known binderType) (elabFieldValue field)
              binder' = binder
                { elabBinderType = prefer binderType (expressionType current value') }
              current' = extend [binder'] current
              remainingExpected = case expectedFields of [] -> []; _:xs -> xs
              (rest', finalLocals) = loop current' remainingExpected rest
          in (field { elabFieldBinder = binder', elabFieldValue = value' } : rest',
                finalLocals)

    completeSequence _ _ [] = []
    completeSequence locals expected [value] = [go locals expected value]
    completeSequence locals expected (value:rest) =
      go locals Nothing value : completeSequence locals expected rest

    completeStatement locals statement = case statement of
      EActionBind name value -> EActionBind name (go locals Nothing value)
      EActionLet name value -> EActionLet name (go locals Nothing value)
      EActionExpr value -> EActionExpr (go locals Nothing value)

    expressionType locals expression = case expression of
      EVar ref -> Map.lookup (elabRefId ref) locals
      ELit literal -> Id <$> litTypeName literal
      EType valueType -> Just valueType
      EAnn _ valueType -> known valueType
      ELam binders _ resultType -> known (foldr binderPi resultType binders)
      EAction binders _ resultType -> known (foldr binderPi resultType binders)
      EProject _ _ resultType -> known resultType
      EIf _ _ _ resultType -> known resultType
      ECase _ resultType -> known resultType
      ECall _ _ _ _ _ _ resultType -> known resultType
      EArray _ resultType -> known resultType
      ETuple _ _ resultType -> known resultType
      EConstructor _ _ _ resultType -> known resultType
      EExistentialPack _ _ _ _ _ resultType -> known resultType
      EExistentialUnpack _ _ _ _ _ resultType -> known resultType
      EBinding variable _ -> known (typ variable)
      EUnary _ _ resultType -> known resultType
      EBinary _ _ _ resultType -> known resultType
      EReprCast _ _ resultType -> known resultType
      ECoerce _ _ targetType -> known targetType
      ERecordConstruct _ _ resultType -> known resultType
      ERecordUpdate _ _ resultType -> known resultType
      EHandleWith _ _ resultType -> known resultType
      EActionBlock _ resultType -> known resultType
      ETargetSwitch _ resultType -> known resultType
      EOverrideCall _ _ _ _ resultType -> known resultType
      _ -> Nothing

    binderPi binder resultType = Pi (binderName (elabBinderName binder))
      (elabBinderType binder) resultType
    binderName "" = Nothing
    binderName "_" = Nothing
    binderName name = Just name

    telescopeFields (Telescope fields) = fields
    telescopeFields _ = []

    extend binders locals = foldl
      (\current binder -> Map.insert (elabBinderId binder)
        (elabBinderType binder) current) locals binders

    known UNDEFINED = Nothing
    known value = Just value

    prefer current Nothing = current
    prefer current (Just replacement)
      | residualCount replacement < residualCount current = replacement
      | otherwise = current

    residualCount = length . residualTypeProblems "type"

-- | Validate the closed executable Stage-R boundary. Every escape hatch used
-- while checking or planning is forbidden here; lowering is intentionally not
-- allowed to guess how to repair one.
validateStageRExpr :: ElabExpr -> [String]
validateStageRExpr = go
  where
    go (EDeclaration e) = ["declaration in executable Stage-R body: " ++ take 120 (show e)]
    go (EError message) = ["error marker in executable Stage-R body: " ++ message]
    go (EMarker marker) = ["compile-time marker in executable Stage-R body: " ++ show marker]
    go (ETargetSwitch branches resultType) =
      ["residual target choice in executable Stage-R body"]
        ++ typeProblems "target-switch result" resultType
        ++ concatMap (go . snd) branches
    go (EEvidenceMember _ valueType) = typeProblems "evidence member" valueType
    go (EType valueType) = typeProblems "type value" valueType
    go (EAnn e annotation) = go e ++ typeProblems "annotation" annotation
    go (ELam binders e resultType) =
      validateBinders "lambda" binders ++ go e ++ typeProblems "lambda result" resultType
    go (EAction binders e resultType) =
      validateBinders "action" binders ++ go e ++ typeProblems "action result" resultType
    go (ELet bs e) =
      validateBinders "let" (map fst bs) ++ concatMap (go . snd) bs ++ go e
    go (EProject (fieldName, fieldIndex) e resultType) =
      [ "unresolved projection slot for "
          ++ (if null fieldName then "<positional>" else fieldName)
      | fieldIndex < 0
      ] ++ go e ++ typeProblems "projection result" resultType
    go (EIf c t f resultType) =
      go c ++ go t ++ go f ++ typeProblems "conditional result" resultType
    go (ECase alts resultType) =
      concatMap goAlt alts ++ typeProblems "case result" resultType
    go (EPatternGuard _ e) = go e
    go (ECall _ _ kind f args layout resultType) =
      validateCallKind kind
        ++ goCallHead kind f
        ++ validateBinders "call argument" (map elabArgBinder args)
        ++ validateLayout "call" (map (elabBinderId . elabArgBinder) args) layout
        ++ concatMap (go . elabArgExpr) args
        ++ typeProblems "call result" resultType
    go (EArray es elementType) = concatMap go es ++ typeProblems "array element" elementType
    go (EList es) = concatMap go es
    go (EVector es) = concatMap go es
    go (ETuple fields layout resultType) =
      validateFields "tuple" fields layout
        ++ concatMap (go . elabFieldValue) fields
        ++ typeProblems "tuple result" resultType
    go (EConstructor _ fields layout resultType) =
      validateFields "constructor" fields layout
        ++ concatMap (go . elabFieldValue) fields
        ++ typeProblems "constructor result" resultType
    go (EExistentialPack witnesses hidden payloadBinders payload layout resultType) =
      concatMap (typeProblems "existential witness") witnesses
        ++ validateBinders "existential witness" hidden
        ++ validateBinders "existential payload" payloadBinders
        ++ validateLayout "existential pack"
             (map elabBinderId (hidden ++ payloadBinders)) layout
        ++ go payload ++ typeProblems "existential package" resultType
    go (EExistentialUnpack witnessBinders payloadBinder package body layout resultType) =
      validateBinders "existential witness" witnessBinders
        ++ validateBinders "existential payload" [payloadBinder]
        ++ validateLayout "existential unpack"
             (map elabBinderId witnessBinders ++ [elabBinderId payloadBinder]) layout
        ++ go package ++ go body ++ typeProblems "existential unpack result" resultType
    go (ESequence es) = concatMap go es
    go (EBinding variable e) = typeProblems "binding" (varType variable) ++ go e
    go (EUnary _ e resultType) = go e ++ typeProblems "unary result" resultType
    go (EBinary _ l r resultType) = go l ++ go r ++ typeProblems "binary result" resultType
    go (EReprCast e targetType resultType) =
      go e ++ typeProblems "repr target" targetType ++ typeProblems "repr result" resultType
    go (ECoerce e sourceType targetType) =
      go e ++ typeProblems "coercion source" sourceType ++ typeProblems "coercion target" targetType
    go (ERecordConstruct _ fields resultType) =
      concatMap (go . snd) fields ++ typeProblems "record result" resultType
    go (ERecordUpdate e fields resultType) =
      go e ++ concatMap (go . snd) fields ++ typeProblems "record update result" resultType
    go (ERecordPattern _ fields) = concatMap (go . snd) fields
    go (EHandleWith e handlers resultType) =
      go e ++ concatMap validateHandler handlers ++ typeProblems "handler result" resultType
    go (EActionBlock stmts resultType) =
      concatMap goStmt stmts ++ typeProblems "action block result" resultType
    go (EOverrideCall f overrides args layout resultType) =
      go f ++ concatMap (go . snd) overrides
        ++ validateBinders "override argument" (map elabArgBinder args)
        ++ validateLayout "override call" (map (elabBinderId . elabArgBinder) args) layout
        ++ concatMap (go . elabArgExpr) args
        ++ typeProblems "override result" resultType
    go _ = []

    goAlt alt = concatMap go (elabAltChecks alt) ++ go (elabAltBody alt)
    goStmt (EActionBind _ e) = go e
    goStmt (EActionLet _ e) = go e
    goStmt (EActionExpr e) = go e

    validateHandler installation =
      let slot = elabHandlerSlot installation
          effectTy = elabHandlerEffect installation
          resolvedHead = effectTypeHead effectTy
          identityProblems =
            [ "unresolved handler installation label"
            | null (slotLabel slot)
              || slotLabel slot == "<unresolved-effect-slot>"
            ] ++
            [ "unresolved handler effect contract"
            | slotEffect slot == "<invalid-effect>" || resolvedHead == Nothing
            ] ++
            [ "handler installation slot/effect mismatch: slot names "
                ++ slotEffect slot ++ " but handler implements " ++ actual
            | Just actual <- [resolvedHead]
            , actual /= slotEffect slot
            ]
      in identityProblems
          ++ typeProblems "handler effect" effectTy
          ++ go (elabHandlerValue installation)

    validateCallKind (EvidenceFailureCall failure) =
      ["failed evidence resolution in executable Stage-R body: "
        ++ evidenceFailureMessage failure]
    validateCallKind _ = []

    validateFields owner fields layout =
      let binders = map elabFieldBinder fields
      in validateBinders owner binders
          ++ validateLayout owner (map elabBinderId binders) layout

    validateBinders owner binders =
      duplicateProblems (owner ++ " binder identity") (map elabBinderId binders)
        ++ [owner ++ " binder has an empty semantic identity"
           | binder <- binders, null (semanticIdText (elabBinderId binder))]
        ++ concat
          [ typeProblems (owner ++ " binder " ++ elabBinderName binder)
              (elabBinderType binder)
          | binder <- binders
          ]

    validateLayout owner expectedIds (TelescopeLayout slots) =
      [owner ++ " layout field count does not match its typed telescope"
       | length slots /= length expectedIds]
        ++ [owner ++ " layout typed indices are not dense and ordered"
           | map telescopeTypedIndex slots /= [0 .. length slots - 1]]
        ++ [owner ++ " layout identities do not match its typed telescope"
           | map telescopeFieldId slots /= expectedIds]
        ++ [owner ++ " layout runtime indices are not dense and ordered"
           | [index | slot <- slots, Just index <- [telescopeRuntimeIndex slot]]
               /= [0 .. retainedCount slots - 1]]
        ++ duplicateProblems (owner ++ " layout identity") (map telescopeFieldId slots)

    retainedCount = length . filter ((/= Nothing) . telescopeRuntimeIndex)

    duplicateProblems owner values =
      [owner ++ " is duplicated" | length values /= length (nub values)]

    typeProblems = residualTypeProblems

    varType = typ

    -- Method, constructor, and effect selectors are symbolic call syntax, not
    -- physical projections. Their receiver still has to satisfy the ordinary
    -- Stage-R invariants; a negative slot anywhere else remains invalid.
    goCallHead kind expression = case (kind, expression) of
      (MethodCall _, EAnn inner _) -> goCallHead kind inner
      (MethodCall _, EProject _ receiver _) -> go receiver
      (SuperCall _, EAnn inner _) -> goCallHead kind inner
      (SuperCall _, EProject _ receiver _) -> go receiver
      (EffectCall _, EAnn inner _) -> goCallHead kind inner
      (EffectCall _, EProject _ receiver _) -> go receiver
      _ -> go expression

data ElabLambda = ElabLambda
  { elabLamId :: SemanticId
  , elabLamName :: Name
  , elabLamBinders :: [ElabBinder]
  , elabLamEvidence :: [ElabEvidence]
  , elabLamBody :: ElabExpr
  , elabLamType :: Expr
  , elabLamSurface :: Lambda
  , elabLamOrigin :: ElabOrigin
  } deriving (Show, Eq, Generic)

instance Binary ElabLambda
