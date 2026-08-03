{-# LANGUAGE DeriveGeneric #-}

module ElabObligation where

import GHC.Generics (Generic)
import Data.Binary (Binary)
import Surface (Name, Expr)
import Logs (SourceInfo(..))
import ElabMetadata (SemanticId, SemanticKind(..), mkSemanticId)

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
      , witnessTypeArgs :: [Name]
      , witnessTag :: Maybe Name
      }
  | HandlerWitness
      { witnessMethod :: Name
      , witnessId :: SemanticId
      , witnessEffect :: Name
      }
  deriving (Show, Eq, Generic)

instance Binary SemanticWitness

obligationSemanticId :: Name -> Name -> Maybe Name -> [Name] -> SemanticId
obligationSemanticId method owner tag typeArgs =
  mkSemanticId OperationIdentity Nothing SourceInteractive
    (owner ++ "." ++ method ++ maybe "" (('@' :) ) tag ++ concatMap ((':' :) ) typeArgs) 0

witnessSemanticId :: Name -> Name -> [Name] -> SemanticId
witnessSemanticId method key typeArgs =
  mkSemanticId InstanceIdentity Nothing SourceInteractive
    (method ++ "=" ++ key ++ concatMap ((':' :) ) typeArgs) 0
