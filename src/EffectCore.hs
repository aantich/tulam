{-# LANGUAGE DeriveGeneric #-}

module EffectCore
  ( ResumptionMode(..)
  , EffectOperationId(..)
  , EffectSlotId(..)
  , EffectRequest(..)
  , effectOperationKey
  , effectSlotId
  , effectTypeHead
  , resumptionModeFromRequirements
  ) where

import Data.Binary (Binary)
import Data.Hashable (Hashable(..))
import GHC.Generics (Generic)

import Surface (Expr(..), Name)

data ResumptionMode
  = ResumptionAbort
  | ResumptionLinear
  | ResumptionAffine
  | ResumptionMany
  deriving (Show, Eq, Ord, Generic)

instance Binary ResumptionMode

data EffectOperationId = EffectOperationId
  { operationEffect :: Name
  , operationName :: Name
  } deriving (Show, Eq, Ord, Generic)

instance Binary EffectOperationId
instance Hashable EffectOperationId where
  hashWithSalt salt operation =
    salt `hashWithSalt` operationEffect operation
         `hashWithSalt` operationName operation

-- | Checked identity of one effect-row installation requirement. Source labels
-- are resolved together with their contract before Stage-R; downstream passes
-- compare this identity rather than independently selecting by contract.
data EffectSlotId = EffectSlotId
  { slotLabel :: Name
  , slotEffect :: Name
  } deriving (Show, Eq, Ord, Generic)

instance Binary EffectSlotId
instance Hashable EffectSlotId where
  hashWithSalt salt slot =
    salt `hashWithSalt` slotLabel slot
         `hashWithSalt` slotEffect slot

effectSlotId :: Name -> Expr -> Maybe EffectSlotId
effectSlotId label effectTy = EffectSlotId label <$> effectTypeHead effectTy

-- | Fully resolved target-independent operation identity. The row label keeps
-- distinct installations of the same parameterized effect separate.
data EffectRequest = EffectRequest
  { requestOperation :: EffectOperationId
  , requestSlot :: EffectSlotId
  , requestRowLabel :: Name
  , requestEffectType :: Expr
  , requestResultType :: Expr
  , requestResumption :: ResumptionMode
  } deriving (Show, Eq, Generic)

instance Binary EffectRequest

effectOperationKey :: EffectOperationId -> Name
effectOperationKey operation =
  operationEffect operation ++ "." ++ operationName operation

effectTypeHead :: Expr -> Maybe Name
effectTypeHead (Id name) = Just name
effectTypeHead (App (Id name) _) = Just name
effectTypeHead (Typed value _) = effectTypeHead value
effectTypeHead (LevelConstrained _ value) = effectTypeHead value
effectTypeHead _ = Nothing

resumptionModeFromRequirements :: [Expr] -> ResumptionMode
resumptionModeFromRequirements requirements =
  case [mode | requirement <- requirements, Just mode <- [fromRequirement requirement]] of
    mode:_ -> mode
    [] -> ResumptionAffine
  where
    fromRequirement (App (Id "Resumption") [Id "Abort"]) = Just ResumptionAbort
    fromRequirement (App (Id "Resumption") [Id "Linear"]) = Just ResumptionLinear
    fromRequirement (App (Id "Resumption") [Id "Affine"]) = Just ResumptionAffine
    fromRequirement (App (Id "Resumption") [Id "Many"]) = Just ResumptionMany
    fromRequirement _ = Nothing
