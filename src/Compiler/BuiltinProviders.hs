-- | Compiler-shipped provider registrations.
--
-- This is deliberately a small bootstrap seam. Phase 9 replaces command-name
-- lookup with typed target-profile and region planning while retaining backend
-- ownership of each provider descriptor.
module Compiler.BuiltinProviders
  ( builtinProviderRegistry
  , lookupBuiltinProvider
  , loadBuiltinProvider
  ) where

import Backends.LLVM.Bootstrap (llvmNativeBootstrap)
import Compiler.ProviderRegistry
import State (IntState)

builtinProviderRegistry :: ProviderRegistry
builtinProviderRegistry = providerRegistry [llvmNativeBootstrap]

lookupBuiltinProvider :: String -> Maybe ProviderBootstrap
lookupBuiltinProvider = lookupProviderBootstrap builtinProviderRegistry

loadBuiltinProvider :: String -> IntState (Either String ProviderBootstrap)
loadBuiltinProvider requested = case lookupBuiltinProvider requested of
  Nothing -> pure $ Left
    ("Unknown provider '" ++ requested ++ "'. Available provider names: "
      ++ unwords (providerRegistryNames builtinProviderRegistry))
  Just bootstrap -> do
    loadProviderBootstrap bootstrap
    pure (Right bootstrap)

