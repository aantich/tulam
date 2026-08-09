{-# LANGUAGE DeriveGeneric #-}

module ElabObligation where

import GHC.Generics (Generic)
import Data.Binary (Binary)
import Surface (Name, Expr)
import Logs (SourceInfo(..))
import ElabMetadata (SemanticId, SemanticKind(..), mkSemanticId)
import Data.List (intercalate)

data ObligationOrigin
  = OriginTopLevelImplicit Name
  | OriginLocalLambda Name
  | OriginCallSite
  | OriginSuperclass ObligationOrigin Name
  deriving (Show, Eq, Generic)

instance Binary ObligationOrigin

data SemanticObligation
  = StructureObligation
      { oblMethod :: Name
      , oblId :: SemanticId
      , oblClass  :: Name
      , oblTag    :: Maybe Name
      , oblTypeArgs :: [Name]
      , oblExprArgs :: [Expr]
      , oblOrigin :: ObligationOrigin
      }
  | HandlerObligation
      { oblMethod :: Name
      , oblId :: SemanticId
      , oblClass  :: Name
      , oblTag    :: Maybe Name
      , oblTypeArgs :: [Name]
      , oblExprArgs :: [Expr]
      , oblOrigin :: ObligationOrigin
      }
  deriving (Show, Eq, Generic)

instance Binary SemanticObligation

data SemanticWitness
  = InstanceWitness
      { witnessMethod :: Name
      , witnessId :: SemanticId
      , witnessKey :: Name
      , witnessTypeArgs :: [Expr]
      , witnessTag :: Maybe Name
      }
  | HandlerWitness
      { witnessMethod :: Name
      , witnessId :: SemanticId
      , witnessEffect :: Name
      }
  | LexicalEvidenceWitness
      { witnessMethod :: Name
      , witnessId :: SemanticId
      , witnessEvidenceName :: Name
      , witnessEvidenceId :: SemanticId
      , witnessStructure :: Name
      , witnessTypeArgs :: [Expr]
      , witnessTag :: Maybe Name
      , witnessMemberIndex :: Int
      }
  deriving (Show, Eq, Generic)

instance Binary SemanticWitness

data EvidenceFailureKind
  = EvidenceNotFound
  | EvidenceResolutionAmbiguous
  | EvidenceMethodMissing
  deriving (Show, Eq, Generic)

instance Binary EvidenceFailureKind

-- | A typed evidence obligation that could not be closed. Keeping the full
-- requested types and deterministic candidate heads in Stage-R lets every
-- backend report the same failure before lowering.
data EvidenceFailure = EvidenceFailure
  { evidenceFailureKind :: EvidenceFailureKind
  , evidenceFailureObligation :: SemanticObligation
  , evidenceFailureTypes :: [Expr]
  , evidenceFailureCandidates :: [Name]
  } deriving (Show, Eq, Generic)

instance Binary EvidenceFailure

evidenceFailureMessage :: EvidenceFailure -> String
evidenceFailureMessage failure =
  let obligation = evidenceFailureObligation failure
      headText = oblClass obligation ++ "("
        ++ intercalate ", " (Prelude.map show (evidenceFailureTypes failure)) ++ ")"
        ++ maybe "" (" as " ++) (oblTag obligation)
      candidates = evidenceFailureCandidates failure
  in case evidenceFailureKind failure of
      EvidenceNotFound -> "missing evidence for " ++ headText
        ++ " while resolving method " ++ oblMethod obligation
      EvidenceResolutionAmbiguous -> "ambiguous evidence for " ++ headText
        ++ if Prelude.null candidates then ""
           else "; candidates: " ++ intercalate ", " candidates
      EvidenceMethodMissing -> "evidence for " ++ headText
        ++ " does not provide method " ++ oblMethod obligation

obligationSemanticId :: Name -> Name -> Maybe Name -> [Name] -> SemanticId
obligationSemanticId method owner tag typeArgs =
  mkSemanticId OperationIdentity Nothing SourceInteractive
    (owner ++ "." ++ method ++ maybe "" (('@' :) ) tag ++ concatMap ((':' :) ) typeArgs) 0

witnessSemanticId :: Name -> Name -> [Name] -> SemanticId
witnessSemanticId method key typeArgs =
  mkSemanticId InstanceIdentity Nothing SourceInteractive
    (method ++ "=" ++ key ++ concatMap ((':' :) ) typeArgs) 0
