-- | Native compiler driver.
--
-- The semantic pipeline lives in 'NativeArtifact'; target lowering lives in
-- 'NativeProvider'.  This module only coordinates those layers, emits LLVM,
-- and invokes the host toolchain.
module Backends.LLVM.NativeCompile
  ( compileNative
  , CompileResult(..)
  , NativeConfig(..)
  , NativeDebugInfo(..)
  , defaultNativeConfig
  , fpContractClangArgs
  ) where

import qualified Data.HashMap.Strict as Map
import Control.Exception (evaluate)
import Control.Monad.IO.Class (liftIO)
import Data.List (nubBy)
import System.Directory (doesFileExist)
import System.Exit (ExitCode(..))
import System.Process (readProcessWithExitCode)

import Backends.LLVM.CLMToLIR (LowerError(..), externDeclarations)
import Backends.LLVM.LIR
import Backends.LLVM.LIRToLLVM
  ( EmitOptions(..)
  , addRuntimeExterns
  , defaultEmitOptions
  , emitModuleWithOptions
  )
import Backends.LLVM.NativeArtifact
import Backends.LLVM.NativeProvider
import Backends.LLVM.ProviderPlan (llvmExternMap)
import CLM (CLMExpr(..), CLMLam, pprSummary)
import CLMOptimize (CLMOptResult(..))
import Compiler.RuntimeCore
import Logs
import State
  ( CurrentFlags(..)
  , Environment
  , FPContractMode(..)
  , IntState
  , InterpreterState(..)
  , debugLogPure
  , runRegisteredPass
  )
import Surface (Name)

data CompileResult
  = CompileOK FilePath
  | CompileIR String
  | CompileError String
  | CompileDiagnostic Diagnostic
  deriving (Show)

data NativeConfig = NativeConfig
  { ncOptLevel :: Int
  , ncEmitIR :: Bool
  , ncEntryPoint :: Maybe Name
  , ncOutputPath :: FilePath
  , ncRuntimePath :: FilePath
  , ncFPContract :: FPContractMode
  , ncDebugInfo :: NativeDebugInfo
  } deriving (Show)

data NativeDebugInfo
  = NativeDebugNone
  | NativeDebugLineTables
  | NativeDebugFull
  deriving (Show, Eq)

defaultNativeConfig :: NativeConfig
defaultNativeConfig = NativeConfig
  { ncOptLevel = 3
  , ncEmitIR = False
  , ncEntryPoint = Nothing
  , ncOutputPath = "/tmp/tulam_native"
  , ncRuntimePath = "runtime/LLVM/tlm_runtime.cpp"
  , ncFPContract = FPContractOff
  , ncDebugInfo = NativeDebugNone
  }

fpContractClangArgs :: FPContractMode -> [String]
fpContractClangArgs FPContractOff = ["-ffp-contract=off"]
fpContractClangArgs FPContractFast = ["-ffp-contract=fast"]

debugInfoClangArgs :: NativeDebugInfo -> [String]
debugInfoClangArgs NativeDebugNone = []
debugInfoClangArgs NativeDebugLineTables = ["-gline-tables-only"]
debugInfoClangArgs NativeDebugFull = ["-g"]

compileNative
  :: Environment
  -> InterpreterState
  -> NativeConfig
  -> [Name]
  -> IntState CompileResult
compileNative _ state _ _
  | Just reason <- compilationBlocked state = pure $
      nativeFailure "TLC-PIPE-0001" stageDriver GeneralDiagnostic
        "compilation blocked" reason
compileNative env state config entries =
  buildNativeArtifact env state entries >>= \artifactResult ->
  case artifactResult of
    Left diagnostic -> pure (CompileDiagnostic diagnostic)
    Right artifact -> compileArtifact state config artifact

compileArtifact
  :: InterpreterState
  -> NativeConfig
  -> NativeArtifact
  -> IntState CompileResult
compileArtifact compilerState config artifact = do
  let flags = currentFlags compilerState
      core = nativeArtifactCore artifact
      providerPlan = nativeArtifactProviderPlan artifact
      functionTypes = nativeFunctionTypeMap providerPlan core
  liftIO $ debugLogPure flags $ "native artifact entries: "
    ++ show (runtimeEntryPoints core)
  liftIO $ mapM_ (debugCore flags "runtime core before effect lowering") $
    Map.toList (nativeArtifactCoreBeforeEffects artifact)
  liftIO $ mapM_ (debugOptimizationResult flags) $
    nativeArtifactOptimizationResults artifact
  liftIO $ mapM_ (debugCore flags "verified optimized runtime core") $
    Map.toList (runtimeFunctions core)
  liftIO $ debugLogPure flags "native provider lowering started"

  lowered <- runRegisteredPass (PassId "lir.lower") $ liftIO $
    lowerRuntimeCoreToLIR NativeLoweringContext
      { nativeProviderPlan = providerPlan
      , nativeNullaryConstructors =
          nativeArtifactNullaryConstructors artifact
      , nativeClassLayouts = nativeArtifactClassLayouts artifact
      } core
  case lowered of
    Left (functionName, LowerError problem) ->
      let origin = Map.lookupDefault SourceInteractive functionName
            (runtimeOrigins core)
      in pure $ CompileDiagnostic $
        (mkDiagnostic "TLC-LLVM-0001" stageLIR SeverityError
          TargetDiagnostic origin "LIR lowering failed"
          ("in function '" ++ functionName ++ "': " ++ problem))
          { diagnosticTarget = Just "native" }
    Right loweredProgram ->
      case generateNativeMain (ncEntryPoint config) functionTypes of
        Left problem -> pure $ nativeFailure "TLC-TARGET-0002"
          stageTargetPlanning TargetDiagnostic "invalid native entry point"
          problem
        Right mainFunctions -> do
          liftIO $ debugLogPure flags "LLVM module emission started"
          let lirFunctions = nubBy
                (\left right -> lfuncName left == lfuncName right)
                (nativeFunctions loweredProgram)
              globals = nubBy
                (\left right -> globalName left == globalName right)
                (nativeGlobals loweredProgram)
              llvmModule = addRuntimeExterns $ LModule "tulam_native"
                globals
                (lirFunctions ++ mainFunctions)
                (externDeclarations (llvmExternMap providerPlan))
              emitOptions = defaultEmitOptions
                { emitFPContract = ncFPContract config == FPContractFast }
          llvmIR <- runRegisteredPass (PassId "llvm.emit") $ do
            let emitted = emitModuleWithOptions emitOptions llvmModule
            _ <- liftIO $ evaluate (length emitted)
            pure emitted
          if ncEmitIR config
            then pure (CompileIR llvmIR)
            else runRegisteredPass (PassId "toolchain.clang") $ liftIO $
              compileWithClang config llvmIR

debugCore :: CurrentFlags -> String -> (Name, CLMLam) -> IO ()
debugCore flags label (name, lambda) = debugLogPure flags $
  label ++ ": " ++ name ++ "\n  "
    ++ pprSummary 1200 (CLMLAM lambda)

debugOptimizationResult :: CurrentFlags -> CLMOptResult -> IO ()
debugOptimizationResult flags result = debugLogPure flags $
  "runtime-core optimization " ++ optPassName result ++ ": "
    ++ show (optChangedFunctions result) ++ " function(s), "
    ++ show (optNodesBefore result) ++ " -> "
    ++ show (optNodesAfter result) ++ " nodes"

compileWithClang :: NativeConfig -> String -> IO CompileResult
compileWithClang config llvmIR = do
  let llvmPath = ncOutputPath config ++ ".ll"
  writeFile llvmPath llvmIR
  runtimeExists <- doesFileExist (ncRuntimePath config)
  if not runtimeExists
    then pure $ nativeFailure "TLC-TOOL-0001" stageToolchain
      ToolchainDiagnostic "native runtime was not found"
      (ncRuntimePath config)
    else do
      let optimization = "-O" ++ show (ncOptLevel config)
          arguments =
            ["-std=c++17", optimization, "-flto", "-march=native"]
            ++ fpContractClangArgs (ncFPContract config)
            ++ debugInfoClangArgs (ncDebugInfo config)
            ++ [ llvmPath
               , ncRuntimePath config
               , "-o"
               , ncOutputPath config
               , "-lm"
               ]
      (exitCode, _, standardError) <-
        readProcessWithExitCode "clang++" arguments ""
      case exitCode of
        ExitSuccess -> pure (CompileOK (ncOutputPath config))
        ExitFailure code -> pure $ CompileDiagnostic $
          (mkDiagnostic "TLC-TOOL-0001" stageToolchain SeverityError
            ToolchainDiagnostic SourceInteractive "clang++ failed"
            ("exit " ++ show code ++ ": " ++ standardError))
            { diagnosticTarget = Just "native"
            , diagnosticNotes = ["LLVM input: " ++ llvmPath]
            }

nativeFailure
  :: String
  -> StageId
  -> DiagnosticCategory
  -> String
  -> String
  -> CompileResult
nativeFailure code stage category title detail = CompileDiagnostic $
  (mkDiagnostic code stage SeverityError category SourceInteractive title detail)
    { diagnosticTarget = Just "native" }

generateNativeMain
  :: Maybe Name
  -> Map.HashMap Name (Name, [LType], LType)
  -> Either String [LFunction]
generateNativeMain Nothing _ = Right []
generateNativeMain (Just entryName) functionTypes = do
  (llvmName, parameterTypes, resultType) <-
    case Map.lookup entryName functionTypes of
      Nothing -> Left $ "entry point '" ++ entryName
        ++ "' has no checked runtime signature"
      Just signature -> Right signature
  if not (null parameterTypes)
    then Left $ "entry point '" ++ entryName ++ "' requires "
      ++ show (length parameterTypes) ++ " runtime argument(s)"
    else case resultType of
      LTVoid -> Right [buildMain llvmName resultType]
      LTBool -> Right [buildMain llvmName resultType]
      LTInt64 -> Right [buildMain llvmName resultType]
      LTFloat64 -> Right [buildMain llvmName resultType]
      LTPtr -> Right [buildMain llvmName resultType]
      unsupported -> Left $ "entry point '" ++ entryName
        ++ "' has unsupported process result type " ++ show unsupported
  where
    buildMain llvmName resultType = LFunction "main" [] LTInt32
      [LBlock "entry" (instructions llvmName resultType)
        (LRet (LLitInt 0 LTInt32))]
      False []

    instructions llvmName LTVoid =
      [("_call", LCall llvmName [] LTVoid)]
    instructions llvmName LTBool =
      [ ("result", LCall llvmName [] LTBool)
      , ("result_i32", LZext (LVar "result" LTBool) LTInt32)
      , ("_p", LCall "tlm_print_bool"
          [LVar "result_i32" LTInt32] LTVoid)
      , ("_n", LCall "tlm_print_newline" [] LTVoid)
      ]
    instructions llvmName resultType =
      [ ("result", LCall llvmName [] resultType)
      , printResult resultType
      , ("_n", LCall "tlm_print_newline" [] LTVoid)
      ]

    printResult LTInt64 =
      ("_p", LCall "tlm_print_int" [LVar "result" LTInt64] LTVoid)
    printResult LTFloat64 =
      ("_p", LCall "tlm_print_float" [LVar "result" LTFloat64] LTVoid)
    printResult LTPtr =
      ("_p", LCall "tlm_print_string" [LVar "result" LTPtr] LTVoid)
    printResult _ = error "generateNativeMain: result type checked above"
