{-# LANGUAGE DeriveGeneric #-}

module ElabCore where

import GHC.Generics (Generic)
import Data.Binary (Binary)

import Surface (Name, Expr, Lambda, Literal, PatternCheck, ConsTag, Var)
import ElabMetadata (BinderInfo, SemanticId, ElabOrigin)
import ElabObligation (SemanticObligation, SemanticWitness)

data ElabBinder = ElabBinder
  { elabBinderId :: SemanticId
  , elabBinderName :: Name
  , elabBinderType :: Expr
  , elabBinderInfo :: BinderInfo
  , elabBinderOrigin :: ElabOrigin
  } deriving (Show, Eq, Generic)

instance Binary ElabBinder

data ElabRef = ElabRef
  { elabRefId :: SemanticId
  , elabRefName :: Name
  , elabRefOrigin :: ElabOrigin
  } deriving (Show, Eq, Generic)

instance Binary ElabRef

data ElabArg = ElabArg
  { elabArgExpr :: ElabExpr
  , elabArgInfo :: BinderInfo
  } deriving (Show, Eq, Generic)

instance Binary ElabArg

data ElabCallKind
  = DirectCall
  | SemanticCall SemanticObligation
  | MethodCall Name
  | SuperCall Name
  | HandlerCall SemanticObligation
  | IntrinsicCall Name
  | EvidenceCall SemanticWitness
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

data ElabExpr
  = EVar ElabRef
  | EGlobal ElabRef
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
  | ECall SemanticId ElabOrigin ElabCallKind ElabExpr [ElabArg] Expr
  | EArray [ElabExpr] Expr
  | EList [ElabExpr]
  | EVector [ElabExpr]
  | ETuple [(Maybe Name, ElabExpr)] Expr
  | EConstructor ConsTag [ElabExpr] Expr
  | ESequence [ElabExpr]
  | EBinding Var ElabExpr
  | EUnary Name ElabExpr Expr
  | EBinary Name ElabExpr ElabExpr Expr
  | EReprCast ElabExpr Expr Expr
  | ECoerce ElabExpr Expr Expr
  | ERecordConstruct Name [(Name, ElabExpr)] Expr
  | ERecordUpdate ElabExpr [(Name, ElabExpr)] Expr
  | ERecordPattern Name [(Name, ElabExpr)]
  | EHandleWith ElabExpr ElabExpr Expr
  | EActionBlock [ElabActionStmt] Expr
  | ETargetSwitch [(Name, ElabExpr)] Expr
  | EOverrideCall ElabExpr [(Maybe Name, ElabExpr)] [ElabArg] Expr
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
    go (EAnn e _) = go e
    go (ELam _ e _) = go e
    go (EAction _ e _) = go e
    go (ELet bs e) = concatMap (go . snd) bs ++ go e
    go (EProject _ e _) = go e
    go (EIf c t f _) = go c ++ go t ++ go f
    go (ECase alts _) = concatMap goAlt alts
    go (EPatternGuard _ e) = go e
    go (ECall _ _ _ f args _) = go f ++ concatMap (go . elabArgExpr) args
    go (EArray es _) = concatMap go es
    go (EList es) = concatMap go es
    go (EVector es) = concatMap go es
    go (ETuple fields _) = concatMap (go . snd) fields
    go (EConstructor _ es _) = concatMap go es
    go (ESequence es) = concatMap go es
    go (EBinding _ e) = go e
    go (EUnary _ e _) = go e
    go (EBinary _ l r _) = go l ++ go r
    go (EReprCast e _ _) = go e
    go (ECoerce e _ _) = go e
    go (ERecordConstruct _ fields _) = concatMap (go . snd) fields
    go (ERecordUpdate e fields _) = go e ++ concatMap (go . snd) fields
    go (ERecordPattern _ fields) = concatMap (go . snd) fields
    go (EHandleWith e h _) = go e ++ go h
    go (EActionBlock stmts _) = concatMap goStmt stmts
    go (ETargetSwitch branches _) = concatMap (go . snd) branches
    go (EOverrideCall f overrides args _) =
      go f ++ concatMap (go . snd) overrides ++ concatMap (go . elabArgExpr) args
    go _ = []

    goAlt alt = concatMap go (elabAltChecks alt) ++ go (elabAltBody alt)
    goStmt (EActionBind _ e) = go e
    goStmt (EActionLet _ e) = go e
    goStmt (EActionExpr e) = go e

data ElabLambda = ElabLambda
  { elabLamId :: SemanticId
  , elabLamName :: Name
  , elabLamBinders :: [ElabBinder]
  , elabLamBody :: ElabExpr
  , elabLamType :: Expr
  , elabLamSurface :: Lambda
  , elabLamOrigin :: ElabOrigin
  } deriving (Show, Eq, Generic)

instance Binary ElabLambda
