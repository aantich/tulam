{-# LANGUAGE DeriveGeneric #-}

module ElabMetadata
  ( Visibility(..)
  , SemanticKind(..)
  , SemanticId(..)
  , ElabOrigin(..)
  , mkSemanticId
  , rootOrigin
  , childOrigin
  , Relevance(..)
  , Multiplicity(..)
  , Role(..)
  , BinderInfo(..)
  , ArgInfo(..)
  , defaultExplicitBinderInfo
  , defaultImplicitBinderInfo
  , binderInfoFromVar
  , argInfoFromBinderInfo
  , isSemanticRole
  , isSemanticHiddenArg
  , isNonSemanticHiddenArg
  ) where

import GHC.Generics (Generic)
import Data.Binary (Binary)
import qualified Surface as S
import Surface (Var(..), Expr, Name)
import Logs (SourceInfo(..))

data SemanticKind
  = BinderIdentity
  | DeclarationIdentity
  | InstanceIdentity
  | EffectIdentity
  | OperationIdentity
  | ClassIdentity
  | MethodIdentity
  | ReprIdentity
  | TargetImplementationIdentity
  | CallSiteIdentity
  deriving (Show, Eq, Ord, Enum, Generic)

instance Binary SemanticKind

newtype SemanticId = SemanticId { semanticIdText :: String }
  deriving (Show, Eq, Ord, Generic)

instance Binary SemanticId

data ElabOrigin = ElabOrigin
  { originSource :: SourceInfo
  , originChain :: [SemanticId]
  } deriving (Show, Eq, Generic)

instance Binary ElabOrigin

-- | Deterministic identity used before content-addressed module artifacts
-- exist. Target/provider choices are intentionally absent from this key.
mkSemanticId :: SemanticKind -> Maybe SemanticId -> SourceInfo -> Name -> Int -> SemanticId
mkSemanticId kind owner source name ordinal = SemanticId $
  sourceKey source ++ "|" ++ show kind ++ "|" ++ ownerKey ++ "|"
    ++ name ++ "|" ++ show ordinal
  where
    ownerKey = maybe "<root>" semanticIdText owner
    sourceKey SourceInteractive = "<generated>"
    sourceKey (SourceInfo _ _ file _) = if null file then "<interactive>" else file

rootOrigin :: SourceInfo -> ElabOrigin
rootOrigin source = ElabOrigin source []

childOrigin :: ElabOrigin -> SemanticId -> ElabOrigin
childOrigin parent owner = ElabOrigin (originSource parent) (originChain parent ++ [owner])

data Visibility = Explicit | Implicit
  deriving (Show, Eq, Ord, Generic)

instance Binary Visibility

data Relevance = Runtime | Erased
  deriving (Show, Eq, Ord, Generic)

instance Binary Relevance

data Multiplicity = Zero | One | Affine | Unrestricted
  deriving (Show, Eq, Ord, Generic)

instance Binary Multiplicity

data Role
  = OrdinaryRole
  | EvidenceRole
  | HandlerRole
  | ReflectionRole
  | ReprRole
  | MetaRole
  deriving (Show, Eq, Ord, Generic)

instance Binary Role

data BinderInfo = BinderInfo
  { binderVisibility :: Visibility
  , binderRelevance  :: Relevance
  , binderMultiplicity :: Multiplicity
  , binderRole       :: Role
  } deriving (Show, Eq, Ord, Generic)

instance Binary BinderInfo

data ArgInfo = ArgInfo
  { argVisibility :: Visibility
  , argRelevance  :: Relevance
  , argMultiplicity :: Multiplicity
  , argRole       :: Role
  } deriving (Show, Eq, Ord, Generic)

instance Binary ArgInfo

defaultExplicitBinderInfo :: BinderInfo
defaultExplicitBinderInfo = BinderInfo Explicit Runtime Unrestricted OrdinaryRole

defaultImplicitBinderInfo :: BinderInfo
defaultImplicitBinderInfo = BinderInfo Implicit Erased Zero OrdinaryRole

binderInfoFromVar :: Var -> BinderInfo
binderInfoFromVar (Var n ty _) =
  case ty of
    S.Implicit inner -> classify n inner Implicit Erased
    _ | S.isTypeLevelBinderType ty -> classify n ty Explicit Erased
      | otherwise -> classify n ty Explicit Runtime
  where
    classify :: Name -> Expr -> Visibility -> Relevance -> BinderInfo
    classify nm innerTy vis rel
      | nm == "__refl" = info ReflectionRole
      | nm == "__repr" = info ReprRole
      | take 6 nm == "__meta" = info MetaRole
      | takesHandlerRole nm innerTy = info HandlerRole
      | takesEvidenceRole nm innerTy = info EvidenceRole
      | otherwise = info OrdinaryRole
      where
        info role = BinderInfo vis rel (if rel == Erased then Zero else Unrestricted) role

    takesHandlerRole name' innerTy =
      take 8 name' == "handler__" ||
      take 10 name' == "__handler_" ||
      mentions ["Handler", "Effect"] innerTy

    takesEvidenceRole name' innerTy =
      take 5 name' == "dict_" ||
      take 9 name' == "evidence_" ||
      mentions ["Implicit", "Structure", "Constraint"] innerTy

    mentions :: [Name] -> Expr -> Bool
    mentions ns (S.Id n') = n' `elem` ns
    mentions ns (S.App f args) = mentions ns f || any (mentions ns) args
    mentions ns (S.Pi _ a b) = mentions ns a || mentions ns b
    mentions ns (S.Telescope fields) = any (mentions ns . snd) fields
    mentions ns (S.Sigma _ a b) = mentions ns a || mentions ns b
    mentions ns (S.Implicit e) = mentions ns e
    mentions ns (S.Typed e t) = mentions ns e || mentions ns t
    mentions ns (S.EffType r t) = mentions ns r || mentions ns t
    mentions ns (S.RowExtend _ a b) = mentions ns a || mentions ns b
    mentions _ _ = False

argInfoFromBinderInfo :: BinderInfo -> ArgInfo
argInfoFromBinderInfo bi = ArgInfo
  (binderVisibility bi)
  (binderRelevance bi)
  (binderMultiplicity bi)
  (binderRole bi)

isSemanticRole :: Role -> Bool
isSemanticRole EvidenceRole = True
isSemanticRole HandlerRole = True
isSemanticRole _ = False

isSemanticHiddenArg :: ArgInfo -> Bool
isSemanticHiddenArg ai = argVisibility ai == Implicit && isSemanticRole (argRole ai)

isNonSemanticHiddenArg :: ArgInfo -> Bool
isNonSemanticHiddenArg ai = argVisibility ai == Implicit && not (isSemanticRole (argRole ai))
