-- | LLVM/native target provider boundary.
--
-- This module is intentionally ignorant of parsing, module state, Surface
-- declarations, reachability, evidence selection, and effect lowering.  It
-- accepts one verified 'RuntimeCoreProgram' and lowers that exact artifact to
-- native LIR.
module Backends.LLVM.NativeProvider
  ( NativeLoweringContext(..)
  , NativeLoweredProgram(..)
  , nativeFunctionTypeMap
  , lowerRuntimeCoreToLIR
  ) where

import Backends.LLVM.CLMToLIR
  ( LowerError
  , lowerFunction
  , sanitizeName
  )
import Backends.LLVM.LIR
import Backends.LLVM.ProviderPlan
import Compiler.RuntimeCore
import Surface (Name)

import qualified Data.HashMap.Strict as Map
import Data.HashMap.Strict (HashMap)
import Data.HashSet (HashSet)

data NativeLoweringContext = NativeLoweringContext
  { nativeProviderPlan :: LLVMProviderPlan
  , nativeNullaryConstructors :: HashSet Name
  , nativeClassLayouts :: HashMap Name (Int, Int)
  }

data NativeLoweredProgram = NativeLoweredProgram
  { nativeFunctions :: [LFunction]
  , nativeGlobals :: [LGlobal]
  , nativeFunctionTypes :: HashMap Name (Name, [LType], LType)
  }

nativeFunctionTypeMap :: LLVMProviderPlan
                      -> RuntimeCoreProgram
                      -> HashMap Name (Name, [LType], LType)
nativeFunctionTypeMap providerPlan program = Map.mapWithKey lowerSignature
  (runtimeSignatures program)
  where
    lowerSignature name signature =
      ( "tulam_" ++ sanitizeName name
      , map (llvmValueType providerPlan) (runtimeParamTypes signature)
      , llvmReturnType providerPlan (runtimeResultType signature)
      )

lowerRuntimeCoreToLIR
  :: NativeLoweringContext
  -> RuntimeCoreProgram
  -> IO (Either (Name, LowerError) NativeLoweredProgram)
lowerRuntimeCoreToLIR context program = do
  let providerPlan = nativeProviderPlan context
      typeMap = nativeFunctionTypeMap providerPlan program
      externs = llvmExternMap providerPlan
  lowered <- mapM (lowerOne externs typeMap)
    (Map.toList (runtimeFunctions program))
  pure $ case sequence lowered of
    Left problem -> Left problem
    Right functionGroups ->
      let (functions, globals) = unzip functionGroups
      in Right NativeLoweredProgram
          { nativeFunctions = concat functions
          , nativeGlobals = concat globals
          , nativeFunctionTypes = typeMap
          }
  where
    lowerOne externs typeMap (name, coreLambda) = do
      result <- lowerFunction name coreLambda typeMap
        externs
        (nativeNullaryConstructors context)
        (nativeClassLayouts context)
      pure $ case result of
        Left problem -> Left (name, problem)
        Right lowered -> Right lowered
