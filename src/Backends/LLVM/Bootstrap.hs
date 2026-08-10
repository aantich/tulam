-- | Discovery metadata for the compiler-shipped LLVM native provider.
--
-- Executable lowering remains in the LLVM backend. This descriptor only tells
-- the generic bootstrap registry which checked Tulam provider modules belong
-- to the target before the Phase 9 typed target planner exists.
module Backends.LLVM.Bootstrap
  ( llvmNativeBootstrap
  ) where

import Compiler.ProviderRegistry
import Compiler.TargetProvider (TargetProfileId(..))

llvmNativeBootstrap :: ProviderBootstrap
llvmNativeBootstrap = ProviderBootstrap
  { providerBootstrapProfile = TargetProfileId "llvm.native"
  , providerBootstrapAliases = ["native"]
  , providerBootstrapModules =
      [ ProviderModule
          { providerModuleKey = "Backend.LLVM.Native.System.Path"
          , providerModulePath = ["Backend", "LLVM", "Native", "System", "Path"]
          , providerModuleFallback = "lib/Backend/LLVM/Native/System/Path.tl"
          }
      , ProviderModule
          { providerModuleKey = "Backend.LLVM.Native.Effect.Core"
          , providerModulePath = ["Backend", "LLVM", "Native", "Effect", "Core"]
          , providerModuleFallback = "lib/Backend/LLVM/Native/Effect/Core.tl"
          }
      , ProviderModule
          { providerModuleKey = "Backend.LLVM.Native.Effect.Console"
          , providerModulePath = ["Backend", "LLVM", "Native", "Effect", "Console"]
          , providerModuleFallback = "lib/Backend/LLVM/Native/Effect/Console.tl"
          }
      , ProviderModule
          { providerModuleKey = "Backend.LLVM.Native.Effect.FileSystem"
          , providerModulePath = ["Backend", "LLVM", "Native", "Effect", "FileSystem"]
          , providerModuleFallback = "lib/Backend/LLVM/Native/Effect/FileSystem.tl"
          }
      , ProviderModule
          { providerModuleKey = "Backend.LLVM.Native"
          , providerModulePath = ["Backend", "LLVM", "Native"]
          , providerModuleFallback = "lib/Backend/LLVM/Native.tl"
          }
      ]
  , providerBootstrapExtensions =
      [ ProviderExtension
          { providerExtensionRequires = ["SIMD"]
          , providerExtensionModules =
              [ ProviderModule
                  { providerModuleKey = "Backend.LLVM.SIMD"
                  , providerModulePath = ["Backend", "LLVM", "SIMD"]
                  , providerModuleFallback = "lib/Backend/LLVM/SIMD.tl"
                  }
              ]
          }
      ]
  }
