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
  , nativeMutableStorageMap
  , lowerRuntimeCoreToLIR
  ) where

import Backends.LLVM.CLMToLIR
  ( LowerError
  , MutableFunctionStorage
  , MutableStorage(..)
  , analyzeNonEscapingParameters
  , lowerFunctionWithStorage
  , sanitizeName
  )
import Backends.LLVM.LIR
import Backends.LLVM.ProviderPlan
import Compiler.RuntimeCore
import Surface (Expr(..), Name)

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

-- | Lift the frozen atomic representation choice through the standard mutable
-- containers found in checked runtime signatures. Native arrays are
-- homogeneous and contiguous, so no second per-element mapping table is
-- needed: their element storage is exactly the provider-selected value
-- storage for @a@.
nativeMutableStorageMap :: LLVMProviderPlan
                        -> RuntimeCoreProgram
                        -> MutableFunctionStorage
nativeMutableStorageMap providerPlan = Map.map lowerSignature . runtimeSignatures
  where
    lowerSignature signature =
      ( map mutableStorage (runtimeParamTypes signature)
      , mutableStorage (runtimeResultType signature)
      )

    mutableStorage expression = case stripComputationType expression of
      App (Id "Ref") [elementType] ->
        Just (RefStorage (llvmValueType providerPlan elementType))
      App (Id "MutArray") [elementType] ->
        Just (ArrayStorage (llvmValueType providerPlan elementType))
      App (Id "Array") [elementType] ->
        Just (ArrayStorage (llvmValueType providerPlan elementType))
      _ -> Nothing

    stripComputationType expression = case expression of
      Typed value _ -> stripComputationType value
      LevelConstrained _ value -> stripComputationType value
      Pi _ _ result -> stripComputationType result
      EffType _ result -> stripComputationType result
      other -> other

lowerRuntimeCoreToLIR
  :: NativeLoweringContext
  -> RuntimeCoreProgram
  -> IO (Either (Name, LowerError) NativeLoweredProgram)
lowerRuntimeCoreToLIR context program = do
  let providerPlan = nativeProviderPlan context
      typeMap = nativeFunctionTypeMap providerPlan program
      mutableStorage = nativeMutableStorageMap providerPlan program
      nestedTypeStorage = llvmCLMValueTypes providerPlan
      externs = llvmExternMap providerPlan
      nonEscapingParams = analyzeNonEscapingParameters
        (runtimeFunctions program)
  lowered <- mapM
    (lowerOne nestedTypeStorage nonEscapingParams mutableStorage externs typeMap)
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
    lowerOne nestedTypeStorage nonEscapingParams mutableStorage externs typeMap
        (name, coreLambda) = do
      result <- lowerFunctionWithStorage nestedTypeStorage nonEscapingParams mutableStorage
        name coreLambda typeMap
        externs
        (nativeNullaryConstructors context)
        (nativeClassLayouts context)
      pure $ case result of
        Left problem -> Left (name, problem)
        Right lowered -> Right lowered
