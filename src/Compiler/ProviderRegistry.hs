-- | Temporary compiler-provider bootstrap registry.
--
-- This module only locates and loads compiler-shipped provider declaration
-- modules.  It does not select placement, capabilities, representations, or
-- target variants; those decisions belong to the typed target planner.
module Compiler.ProviderRegistry
  ( ProviderModule(..)
  , ProviderExtension(..)
  , ProviderBootstrap(..)
  , ProviderRegistry
  , providerRegistry
  , validateProviderRegistry
  , lookupProviderBootstrap
  , providerRegistryNames
  , loadProviderBootstrap
  ) where

import Compiler.TargetProvider (TargetProfileId(..))
import ModuleSystem (loadFileQuiet, resolveModulePath)
import State (IntState, InterpreterState(..), ModuleEnv(..))

import Control.Monad (forM_, unless, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.State.Strict (get)
import Data.List (group, sort)
import qualified Data.HashMap.Strict as Map
import System.FilePath (normalise)

-- | One source module that contributes canonical declarations or target
-- refinements to a compiler-shipped provider.
data ProviderModule = ProviderModule
  { providerModuleKey :: String
  , providerModulePath :: [String]
  , providerModuleFallback :: FilePath
  } deriving (Show, Eq)

-- | Optional provider declarations loaded only after all of their canonical
-- modules are present.  This keeps preview libraries out of the stable Base
-- graph without making the module loader aware of a particular target.
data ProviderExtension = ProviderExtension
  { providerExtensionRequires :: [String]
  , providerExtensionModules :: [ProviderModule]
  } deriving (Show, Eq)

-- | Pre-Phase-9 discovery metadata for a compiler-shipped provider.
--
-- The profile name and aliases are command/project bootstrap names only. They
-- are not a substitute for the future typed Target/Supports planning graph.
data ProviderBootstrap = ProviderBootstrap
  { providerBootstrapProfile :: TargetProfileId
  , providerBootstrapAliases :: [String]
  , providerBootstrapModules :: [ProviderModule]
  , providerBootstrapExtensions :: [ProviderExtension]
  } deriving (Show, Eq)

newtype ProviderRegistry = ProviderRegistry [ProviderBootstrap]
  deriving (Show, Eq)

providerRegistry :: [ProviderBootstrap] -> ProviderRegistry
providerRegistry = ProviderRegistry

providerNames :: ProviderBootstrap -> [String]
providerNames bootstrap =
  unTargetProfileId (providerBootstrapProfile bootstrap)
    : providerBootstrapAliases bootstrap

validateProviderRegistry :: ProviderRegistry -> [String]
validateProviderRegistry (ProviderRegistry bootstraps) =
  [ "duplicate provider bootstrap name: " ++ head duplicates
  | duplicates <- group (sort (concatMap providerNames bootstraps))
  , length duplicates > 1
  ]

lookupProviderBootstrap :: ProviderRegistry -> String -> Maybe ProviderBootstrap
lookupProviderBootstrap (ProviderRegistry bootstraps) requested =
  case [bootstrap | bootstrap <- bootstraps, requested `elem` providerNames bootstrap] of
    bootstrap:_ -> Just bootstrap
    [] -> Nothing

providerRegistryNames :: ProviderRegistry -> [String]
providerRegistryNames (ProviderRegistry bootstraps) =
  sort (concatMap providerNames bootstraps)

-- | Load the provider's required roots and any extension whose canonical
-- modules have already been loaded. Calling this repeatedly is intentional:
-- an interactive session may import an optional canonical module later.
loadProviderBootstrap :: ProviderBootstrap -> IntState ()
loadProviderBootstrap bootstrap = do
  forM_ (providerBootstrapModules bootstrap) loadModule
  forM_ (providerBootstrapExtensions bootstrap) $ \extension -> do
    state <- get
    let loaded = loadedModules (currentModuleEnv state)
        requirements = providerExtensionRequires extension
    when (all (`Map.member` loaded) requirements) $
      forM_ (providerExtensionModules extension) loadModule
  where
    loadModule providerModule = do
      state <- get
      let key = providerModuleKey providerModule
          alreadyLoaded = Map.member key
            (loadedModules (currentModuleEnv state))
      unless alreadyLoaded $ do
        resolved <- liftIO $ resolveModulePath
          (libSearchPaths state) (providerModulePath providerModule)
        let sourcePath = maybe (providerModuleFallback providerModule)
              normalise resolved
        loadFileQuiet sourcePath
