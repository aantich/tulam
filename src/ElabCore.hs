{-# LANGUAGE DeriveGeneric #-}

module ElabCore where

import GHC.Generics (Generic)
import Data.Binary (Binary)

import Surface (Name, Expr, Lambda, Literal, PatternCheck, ConsTag, Var)
import ElabMetadata (BinderInfo(..), Relevance(..), SemanticId, ElabOrigin)
import ElabObligation (SemanticObligation, SemanticWitness, EvidenceFailure)
import EffectCore (EffectRequest, EffectSlotId(..), effectTypeHead)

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
  | EExistentialPack [Expr] [ElabBinder] ElabExpr TelescopeLayout Expr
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

-- | Validate invariants that the Haskell type alone cannot express. Stage-R is
-- structurally closed, but declarations are retained for diagnostics and must
-- never appear in an executable lambda body.
validateStageRExpr :: ElabExpr -> [String]
validateStageRExpr = go
  where
    go (EDeclaration e) = ["declaration in executable Stage-R body: " ++ take 120 (show e)]
    go (EEvidenceMember _ _) = []
    go (EAnn e _) = go e
    go (ELam _ e _) = go e
    go (EAction _ e _) = go e
    go (ELet bs e) = concatMap (go . snd) bs ++ go e
    go (EProject (fieldName, fieldIndex) e _) =
      [ "unresolved projection slot for "
          ++ (if null fieldName then "<positional>" else fieldName)
      | fieldIndex < 0
      ] ++ go e
    go (EIf c t f _) = go c ++ go t ++ go f
    go (ECase alts _) = concatMap goAlt alts
    go (EPatternGuard _ e) = go e
    go (ECall _ _ kind f args _ _) =
      goCallHead kind f ++ concatMap (go . elabArgExpr) args
    go (EArray es _) = concatMap go es
    go (EList es) = concatMap go es
    go (EVector es) = concatMap go es
    go (ETuple fields _ _) = concatMap (go . elabFieldValue) fields
    go (EConstructor _ fields _ _) = concatMap (go . elabFieldValue) fields
    go (EExistentialPack _ _ payload _ _) = go payload
    go (EExistentialUnpack _ _ package body _ _) = go package ++ go body
    go (ESequence es) = concatMap go es
    go (EBinding _ e) = go e
    go (EUnary _ e _) = go e
    go (EBinary _ l r _) = go l ++ go r
    go (EReprCast e _ _) = go e
    go (ECoerce e _ _) = go e
    go (ERecordConstruct _ fields _) = concatMap (go . snd) fields
    go (ERecordUpdate e fields _) = go e ++ concatMap (go . snd) fields
    go (ERecordPattern _ fields) = concatMap (go . snd) fields
    go (EHandleWith e handlers _) =
      go e ++ concatMap validateHandler handlers
    go (EActionBlock stmts _) = concatMap goStmt stmts
    go (ETargetSwitch branches _) = concatMap (go . snd) branches
    go (EOverrideCall f overrides args _ _) =
      go f ++ concatMap (go . snd) overrides ++ concatMap (go . elabArgExpr) args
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
      in identityProblems ++ go (elabHandlerValue installation)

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
