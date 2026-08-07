{-# LANGUAGE DeriveGeneric #-}

-- | Immutable, typed input shared by target providers.
--
-- Provider declarations are checked while the compiler environment is still
-- available, then frozen into this value before target lowering.  A provider
-- must not recover representation or operation choices from Surface names.
module Compiler.TargetProvider
  ( TargetProfileId(..)
  , SemanticTypeId(..)
  , ProviderOperationId(..)
  , TypeRepresentation(..)
  , TargetProviderPlan(..)
  , semanticTypeId
  , lookupTypeRepresentation
  , lookupProviderOperation
  ) where

import Data.Hashable (Hashable)
import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as Map
import GHC.Generics (Generic)
import qualified Data.List
import Surface (Expr(..))

newtype TargetProfileId = TargetProfileId { unTargetProfileId :: String }
  deriving (Show, Eq, Ord, Generic)

instance Hashable TargetProfileId

newtype SemanticTypeId = SemanticTypeId { unSemanticTypeId :: String }
  deriving (Show, Eq, Ord, Generic)

instance Hashable SemanticTypeId

newtype ProviderOperationId = ProviderOperationId
  { unProviderOperationId :: String
  } deriving (Show, Eq, Ord, Generic)

instance Hashable ProviderOperationId

-- | Stable structural identity used by provider plans. Parameterized types and
-- telescopes remain one semantic identity; they are never flattened into
-- delimiter-separated pseudo-arguments or nested pairs.
semanticTypeId :: Expr -> SemanticTypeId
semanticTypeId expression = SemanticTypeId (go expression)
  where
    go value = case value of
      Typed inner _ -> go inner
      LevelConstrained _ inner -> go inner
      Id name -> name
      App headExpr arguments -> go headExpr ++ "("
        ++ Data.List.intercalate "," (map go arguments) ++ ")"
      U level -> "U(" ++ show level ++ ")"
      Pi binder domain codomain -> "Pi(" ++ maybe "_" id binder ++ ":"
        ++ go domain ++ ")." ++ go codomain
      Sigma binder domain codomain -> "Sigma(" ++ maybe "_" id binder ++ ":"
        ++ go domain ++ ")." ++ go codomain
      Telescope fields -> "Telescope(" ++ Data.List.intercalate ","
        [maybe "_" id fieldName ++ ":" ++ go fieldType
        | (fieldName, fieldType) <- fields] ++ ")"
      RecordType fields isOpen -> "Record(" ++ Data.List.intercalate ","
        [fieldName ++ ":" ++ go fieldType | (fieldName, fieldType) <- fields]
        ++ (if isOpen then ",.." else "") ++ ")"
      Implicit inner -> "Implicit(" ++ go inner ++ ")"
      NamedRef inner tag -> go inner ++ "@" ++ tag
      EffType row result -> "Eff(" ++ go row ++ ")" ++ go result
      other -> show other

-- | A type can have a value representation distinct from its ABI return
-- representation.  Native Unit, for example, remains a value internally but
-- is returned as C/LLVM void by foreign functions.
data TypeRepresentation storage = TypeRepresentation
  { providerValueStorage :: storage
  , providerReturnStorage :: storage
  } deriving (Show, Eq, Generic)

-- | Everything a target provider needs after the checked-environment adapter
-- has finished.  The operation payload is target-specific (LLVM extern
-- metadata for native, CLR member metadata for .NET, and so on).
data TargetProviderPlan storage operation = TargetProviderPlan
  { providerTargetProfile :: TargetProfileId
  , providerTypeRepresentations :: HashMap SemanticTypeId
      (TypeRepresentation storage)
  , providerDefaultRepresentation :: TypeRepresentation storage
  , providerOperations :: HashMap ProviderOperationId operation
  } deriving (Show, Eq, Generic)

lookupTypeRepresentation
  :: SemanticTypeId
  -> TargetProviderPlan storage operation
  -> TypeRepresentation storage
lookupTypeRepresentation typeId plan = Map.lookupDefault
  (providerDefaultRepresentation plan) typeId
  (providerTypeRepresentations plan)

lookupProviderOperation
  :: ProviderOperationId
  -> TargetProviderPlan storage operation
  -> Maybe operation
lookupProviderOperation operationId = Map.lookup operationId . providerOperations
