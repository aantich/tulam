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
  , LifetimeClass(..)
  , CyclePolicy(..)
  , SharingPolicy(..)
  , FieldOwnership(..)
  , ReuseClass(..)
  , FinalizationPolicy(..)
  , ArgumentOwnership(..)
  , ResultOwnership(..)
  , CallOwnership(..)
  , LifetimeRep(..)
  , MemoryProfile(..)
  , defaultMemoryProfile
  , parseMemoryProfile
  , memoryProfileName
  , immediateLifetime
  , immortalLifetime
  , countedLifetime
  , dynamicLifetime
  , LayoutRep(..)
  , TargetProviderPlan(..)
  , semanticTypeId
  , semanticOperationId
  , literalEqualityOperationId
  , lookupLayoutRep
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

-- | Closed provider vocabulary for physical lifetime management. These values
-- never appear in RuntimeCore or portable reflection.
data LifetimeClass
  = Immediate
  | Immortal
  | Counted
  | Dynamic
  | Region
  | HostManaged
  | Foreign
  deriving (Show, Eq, Ord, Generic)

data CyclePolicy
  = Acyclic
  | CycleCandidate
  | ExternalCyclePolicy
  deriving (Show, Eq, Ord, Generic)

data SharingPolicy
  = Local
  | Shareable
  | Persistent
  deriving (Show, Eq, Ord, Generic)

data FieldOwnership
  = IgnoreField
  | StrongField
  | CheckedField
  | WeakField
  | ForeignField ProviderOperationId
  deriving (Show, Eq, Ord, Generic)

data ReuseClass = ReuseClass
  { reuseAllocationFamily :: String
  , reuseSizeBytes :: Maybe Int
  , reuseAlignmentBytes :: Int
  , reuseEligible :: Bool
  } deriving (Show, Eq, Ord, Generic)

data FinalizationPolicy
  = NoFinalizer
  | ProviderFinalizer ProviderOperationId
  deriving (Show, Eq, Ord, Generic)

data ArgumentOwnership = BorrowForCall | ConsumeArgument | RetainArgument
  deriving (Show, Eq, Ord, Generic)

data ResultOwnership = ImmediateResult | BorrowedResult | OwnedResult
  deriving (Show, Eq, Ord, Generic)

data CallOwnership = CallOwnership
  { callArgumentOwnership :: [ArgumentOwnership]
  , callResultOwnership :: ResultOwnership
  } deriving (Show, Eq, Ord, Generic)

data LifetimeRep = LifetimeRep
  { providerLifetimeClass :: LifetimeClass
  , providerCyclePolicy :: CyclePolicy
  , providerSharingPolicy :: SharingPolicy
  , providerFieldOwnership :: [FieldOwnership]
  , providerReuseClass :: Maybe ReuseClass
  , providerFinalization :: FinalizationPolicy
  , providerCallOwnership :: Maybe CallOwnership
  } deriving (Show, Eq, Ord, Generic)

-- | Target-neutral build policy for bounded automatic reclamation. Providers
-- translate this intent into their own collector or host-runtime controls.
data MemoryProfile
  = MemoryBalanced
  | MemoryThroughput
  | MemoryLowLatency
  | MemoryTight
  deriving (Show, Eq, Ord, Generic)

defaultMemoryProfile :: MemoryProfile
defaultMemoryProfile = MemoryBalanced

parseMemoryProfile :: String -> Maybe MemoryProfile
parseMemoryProfile "balanced" = Just MemoryBalanced
parseMemoryProfile "throughput" = Just MemoryThroughput
parseMemoryProfile "low-latency" = Just MemoryLowLatency
parseMemoryProfile "memory-tight" = Just MemoryTight
parseMemoryProfile _ = Nothing

memoryProfileName :: MemoryProfile -> String
memoryProfileName MemoryBalanced = "balanced"
memoryProfileName MemoryThroughput = "throughput"
memoryProfileName MemoryLowLatency = "low-latency"
memoryProfileName MemoryTight = "memory-tight"

immediateLifetime :: LifetimeRep
immediateLifetime = LifetimeRep
  { providerLifetimeClass = Immediate
  , providerCyclePolicy = Acyclic
  , providerSharingPolicy = Local
  , providerFieldOwnership = []
  , providerReuseClass = Nothing
  , providerFinalization = NoFinalizer
  , providerCallOwnership = Nothing
  }

immortalLifetime :: LifetimeRep
immortalLifetime = immediateLifetime
  { providerLifetimeClass = Immortal
  , providerSharingPolicy = Persistent
  }

countedLifetime :: LifetimeRep
countedLifetime = immediateLifetime
  { providerLifetimeClass = Counted
  , providerSharingPolicy = Shareable
  , providerReuseClass = Just ReuseClass
      { reuseAllocationFamily = "provider-object"
      , reuseSizeBytes = Nothing
      , reuseAlignmentBytes = 8
      , reuseEligible = True
      }
  }

-- | Uniform erased transport whose runtime word may be immediate, immortal,
-- or provider-managed.  It participates in ownership, but every physical
-- operation must validate provenance before touching a managed header.
dynamicLifetime :: LifetimeRep
dynamicLifetime = countedLifetime
  { providerLifetimeClass = Dynamic
  , providerReuseClass = Nothing
  }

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

-- | Stable provider identity for compiler-required semantic operations. The
-- role is target-neutral; each checked provider associates it with its own
-- operation implementation before the environment boundary is crossed.
semanticOperationId :: String -> SemanticTypeId -> ProviderOperationId
semanticOperationId role (SemanticTypeId typeId) =
  ProviderOperationId ("$semantic." ++ role ++ "\0" ++ typeId)

-- | Equality used by literal patterns. This is deliberately distinct from a
-- target symbol: native may select an LLVM instruction or runtime call while
-- future managed providers can select their host equality operation.
literalEqualityOperationId :: SemanticTypeId -> ProviderOperationId
literalEqualityOperationId = semanticOperationId "literal-equality"

-- | A type can have a value representation distinct from its ABI return
-- representation.  Native Unit, for example, remains a value internally but
-- is returned as C/LLVM void by foreign functions.
data LayoutRep storage = LayoutRep
  { providerValueStorage :: storage
  , providerReturnStorage :: storage
  , providerLifetime :: LifetimeRep
  } deriving (Show, Eq, Generic)

-- | Everything a target provider needs after the checked-environment adapter
-- has finished.  The operation payload is target-specific (LLVM extern
-- metadata for native, CLR member metadata for .NET, and so on).
data TargetProviderPlan storage operation = TargetProviderPlan
  { providerTargetProfile :: TargetProfileId
  , providerTypeRepresentations :: HashMap SemanticTypeId
      (LayoutRep storage)
  , providerDefaultRepresentation :: LayoutRep storage
  , providerOperations :: HashMap ProviderOperationId operation
  } deriving (Show, Eq, Generic)

lookupLayoutRep
  :: SemanticTypeId
  -> TargetProviderPlan storage operation
  -> LayoutRep storage
lookupLayoutRep typeId plan = Map.lookupDefault
  (providerDefaultRepresentation plan) typeId
  (providerTypeRepresentations plan)

lookupProviderOperation
  :: ProviderOperationId
  -> TargetProviderPlan storage operation
  -> Maybe operation
lookupProviderOperation operationId = Map.lookup operationId . providerOperations
