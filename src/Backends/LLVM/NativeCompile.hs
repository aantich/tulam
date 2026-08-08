-- | Native compiler driver.
--
-- The semantic pipeline lives in 'NativeArtifact'; target lowering lives in
-- 'NativeProvider'.  This module only coordinates those layers, emits LLVM,
-- and invokes the compiler-shipped toolchain.
module Backends.LLVM.NativeCompile
  ( compileNative
  , compileNativeJITModule
  , compileJITModuleAOT
  , CompileResult(..)
  , NativeJITModule(..)
  , NativeJITDisplay(..)
  , NativeConfig(..)
  , NativeDebugInfo(..)
  , defaultNativeConfig
  , fpContractClangArgs
  ) where

import qualified Data.HashMap.Strict as Map
import Control.Exception (evaluate)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.State.Strict (get)
import Data.List (nubBy)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Exit (ExitCode(..))
import System.FilePath (takeDirectory)
import System.Process (readProcessWithExitCode)

import Backends.LLVM.CLMToLIR (LowerError(..), externDeclarations)
import Backends.LLVM.LIR
import Backends.LLVM.LIRNamespace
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
import Compiler.Toolchain
import ElabMetadata (ElabOrigin(..), SemanticId(..), rootOrigin)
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
import Surface (Expr(..), Name)

data CompileResult
  = CompileOK FilePath
  | CompileIR String
  | CompileError String
  | CompileDiagnostic Diagnostic
  deriving (Show)

-- | How the generated entry trampoline presents its result.  Opaque values
-- are still evaluated; the shell reports their checked type without peeking
-- through the provider representation.
data NativeJITDisplay
  = JITPrintedResult
  | JITOpaqueResult
  | JITUnitResult
  deriving (Show, Eq)

data NativeJITModule = NativeJITModule
  { njmModulePath :: FilePath
  , njmEntrySymbol :: Name
  , njmResultType :: Expr
  , njmDisplay :: NativeJITDisplay
  } deriving (Show, Eq)

data NativeConfig = NativeConfig
  { ncOptLevel :: Int
  , ncEmitIR :: Bool
  , ncEntryPoint :: Maybe Name
  , ncOutputPath :: FilePath
  , ncToolchainBundle :: Maybe ToolchainBundle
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
  , ncToolchainBundle = Nothing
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

compileNativeJITModule
  :: Environment
  -> InterpreterState
  -> NativeConfig
  -> String
  -> Name
  -> IntState (Either Diagnostic NativeJITModule)
compileNativeJITModule _ state _ _ _
  | Just reason <- compilationBlocked state = pure $ Left $
      nativeDiagnostic "TLC-PIPE-0001" stageDriver GeneralDiagnostic
        "compilation blocked" reason
compileNativeJITModule env state config generation entryName =
  buildNativeArtifact env state [entryName] >>= \artifactResult ->
  case artifactResult of
    Left diagnostic -> pure (Left diagnostic)
    Right artifact -> do
      preparedResult <- prepareNativeArtifact state artifact
      case preparedResult of
        Left diagnostic -> pure (Left diagnostic)
        Right prepared -> case buildJITModule generation entryName prepared of
          Left diagnostic -> pure (Left diagnostic)
          Right (llvmModule, entrySymbol, resultType, display) -> do
            llvmIR <- emitLLVMModule config llvmModule
            modulePath <- runRegisteredPass (PassId "jit.module") $ liftIO $
              writeJITModule config llvmIR
            pure $ Right NativeJITModule
                { njmModulePath = modulePath
                , njmEntrySymbol = entrySymbol
                , njmResultType = resultType
                , njmDisplay = display
                }

compileJITModuleAOT
  :: NativeConfig
  -> NativeJITModule
  -> IntState CompileResult
compileJITModuleAOT config jitModule = do
  source <- liftIO $ readFile (njmModulePath jitModule)
  let mainDefinition = unlines
        [ ""
        , "; --- isolated REPL AOT fallback ---"
        , "define i32 @main() {"
        , "entry:"
        , "  call void @" ++ njmEntrySymbol jitModule ++ "()"
        , "  ret i32 0"
        , "}"
        ]
  runRegisteredPass (PassId "toolchain.clang") $ liftIO $
    compileWithClang config (source ++ mainDefinition)

compileArtifact
  :: InterpreterState
  -> NativeConfig
  -> NativeArtifact
  -> IntState CompileResult
compileArtifact compilerState config artifact = do
  preparedResult <- prepareNativeArtifact compilerState artifact
  case preparedResult of
    Left diagnostic -> pure (CompileDiagnostic diagnostic)
    Right prepared ->
      case generateNativeMain (ncEntryPoint config) (preparedFunctionTypes prepared) of
        Left problem -> pure $ nativeFailure "TLC-TARGET-0002"
          stageTargetPlanning TargetDiagnostic "invalid native entry point"
          problem
        Right mainFunctions -> do
          let llvmModule = (preparedModule prepared)
                { lmodFuncs = lmodFuncs (preparedModule prepared) ++ mainFunctions }
          llvmIR <- emitLLVMModule config llvmModule
          if ncEmitIR config
            then pure (CompileIR llvmIR)
            else runRegisteredPass (PassId "toolchain.clang") $ liftIO $
              compileWithClang config llvmIR

data PreparedNativeArtifact = PreparedNativeArtifact
  { preparedCore :: RuntimeCoreProgram
  , preparedFunctionTypes :: Map.HashMap Name (Name, [LType], LType)
  , preparedModule :: LModule
  }

prepareNativeArtifact
  :: InterpreterState
  -> NativeArtifact
  -> IntState (Either Diagnostic PreparedNativeArtifact)
prepareNativeArtifact compilerState artifact = do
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
      , nativeNullaryConstructors = nativeArtifactNullaryConstructors artifact
      , nativeClassLayouts = nativeArtifactClassLayouts artifact
      } core
  pure $ case lowered of
    Left (functionName, LowerError problem) ->
      let origin = Map.lookupDefault (rootOrigin SourceInteractive) functionName
            (runtimeOrigins core)
          originNotes = case originChain origin of
            [] -> []
            chain -> ["Stage-R origin chain: " ++ unwords
              (map semanticIdText chain)]
      in Left $
        (mkDiagnostic "TLC-LLVM-0001" stageLIR SeverityError
          TargetDiagnostic (originSource origin) "LIR lowering failed"
          ("in function '" ++ functionName ++ "': " ++ problem))
          { diagnosticTarget = Just "native"
          , diagnosticNotes = originNotes
          }
    Right loweredProgram ->
      let lirFunctions = nubBy
            (\left right -> lfuncName left == lfuncName right)
            (nativeFunctions loweredProgram)
          globals = nubBy
            (\left right -> globalName left == globalName right)
            (nativeGlobals loweredProgram)
          llvmModule = addRuntimeExterns $ LModule "tulam_native"
            globals lirFunctions (externDeclarations (llvmExternMap providerPlan))
      in Right PreparedNativeArtifact
          { preparedCore = core
          , preparedFunctionTypes = functionTypes
          , preparedModule = llvmModule
          }

emitLLVMModule :: NativeConfig -> LModule -> IntState String
emitLLVMModule config llvmModule = do
  flags <- currentFlags <$> get
  liftIO $ debugLogPure flags "LLVM module emission started"
  runRegisteredPass (PassId "llvm.emit") $ do
    let emitOptions = defaultEmitOptions
          { emitFPContract = ncFPContract config == FPContractFast }
        emitted = emitModuleWithOptions emitOptions llvmModule
    _ <- liftIO $ evaluate (length emitted)
    pure emitted

buildJITModule
  :: String
  -> Name
  -> PreparedNativeArtifact
  -> Either Diagnostic (LModule, Name, Expr, NativeJITDisplay)
buildJITModule generation entryName prepared = do
  (llvmName, parameterTypes, loweredResultType) <- case Map.lookup entryName
      (preparedFunctionTypes prepared) of
    Nothing -> Left $ nativeDiagnostic "TLC-TARGET-0002" stageTargetPlanning
      TargetDiagnostic "invalid JIT entry point"
      ("entry point '" ++ entryName ++ "' has no checked runtime signature")
    Just signature -> Right signature
  if not (null parameterTypes)
    then Left $ nativeDiagnostic "TLC-TARGET-0002" stageTargetPlanning
      TargetDiagnostic "invalid JIT entry point"
      ("entry point '" ++ entryName ++ "' requires runtime arguments")
    else do
      signature <- case Map.lookup entryName
          (runtimeSignatures (preparedCore prepared)) of
        Nothing -> Left $ nativeDiagnostic "TLC-TARGET-0002"
          stageTargetPlanning TargetDiagnostic "invalid JIT entry point"
          ("entry point '" ++ entryName ++ "' has no RuntimeCore signature")
        Just checkedSignature -> Right checkedSignature
      let resultType = runtimeResultType signature
          display = jitDisplay resultType loweredResultType
          rawEntry = "tulam_repl_entry"
          prefix = "tulam_jit_" ++ sanitizeGeneration generation ++ "_"
          entryFunction = generateJITEntry rawEntry llvmName loweredResultType
            display
          moduleWithEntry = (preparedModule prepared)
            { lmodFuncs = lmodFuncs (preparedModule prepared) ++ [entryFunction] }
          namespaced = namespaceLIRModule prefix moduleWithEntry
      Right (namespaced, namespacedSymbol prefix rawEntry, resultType, display)

sanitizeGeneration :: String -> String
sanitizeGeneration = map $ \character ->
  if character `elem` ['a'..'z'] || character `elem` ['A'..'Z']
      || character `elem` ['0'..'9']
    then character else '_'

jitDisplay :: Expr -> LType -> NativeJITDisplay
jitDisplay resultType loweredType
  | isNamedType "Unit" resultType = JITUnitResult
  | loweredType == LTPtr && not (isNamedType "String" resultType) =
      JITOpaqueResult
  | otherwise = JITPrintedResult

isNamedType :: Name -> Expr -> Bool
isNamedType expected expression = case expression of
  Id name -> name == expected
  App (Id name) [] -> name == expected
  Typed value _ -> isNamedType expected value
  LevelConstrained _ value -> isNamedType expected value
  EffType _ value -> isNamedType expected value
  other -> case other of
    Pi _ _ value -> isNamedType expected value
    _ -> False

generateJITEntry :: Name -> Name -> LType -> NativeJITDisplay -> LFunction
generateJITEntry entryName targetName resultType display =
  LFunction entryName [] LTVoid
    [LBlock "entry" (entryInstructions targetName resultType display) LRetVoid]
    False []

entryInstructions :: Name -> LType -> NativeJITDisplay -> [(Name, LInstr)]
entryInstructions targetName LTVoid _ =
  [("_call", LCall targetName [] LTVoid)]
entryInstructions targetName resultType display =
  ("result", LCall targetName [] resultType) : case display of
    JITOpaqueResult -> []
    JITUnitResult -> []
    JITPrintedResult -> printJITResult resultType

printJITResult :: LType -> [(Name, LInstr)]
printJITResult resultType = case resultType of
  LTBool ->
    [ ("result_i32", LZext (LVar "result" LTBool) LTInt32)
    , ("_print", LCall "tlm_print_bool"
        [LVar "result_i32" LTInt32] LTVoid)
    , newline
    ]
  LTChar ->
    [ ("_print", LCall "tlm_print_char" [LVar "result" LTChar] LTVoid)
    , newline
    ]
  LTFloat64 ->
    [ ("_print", LCall "tlm_print_float"
        [LVar "result" LTFloat64] LTVoid)
    , newline
    ]
  LTFloat32 ->
    [ ("result_f64", LFPExt (LVar "result" LTFloat32) LTFloat64)
    , ("_print", LCall "tlm_print_float"
        [LVar "result_f64" LTFloat64] LTVoid)
    , newline
    ]
  LTPtr ->
    [ ("_print", LCall "tlm_print_string" [LVar "result" LTPtr] LTVoid)
    , newline
    ]
  integerType
    | integerType `elem` [LTInt64, LTWord64] ->
        [ ("_print", LCall "tlm_print_int"
            [LVar "result" integerType] LTVoid)
        , newline
        ]
    | integerType `elem` [LTInt32, LTInt16, LTInt8] ->
        [ ("result_i64", LSext (LVar "result" integerType) LTInt64)
        , ("_print", LCall "tlm_print_int"
            [LVar "result_i64" LTInt64] LTVoid)
        , newline
        ]
    | integerType `elem` [LTWord32, LTWord16, LTWord8] ->
        [ ("result_i64", LZext (LVar "result" integerType) LTInt64)
        , ("_print", LCall "tlm_print_int"
            [LVar "result_i64" LTInt64] LTVoid)
        , newline
        ]
  _ -> []
  where
    newline = ("_newline", LCall "tlm_print_newline" [] LTVoid)

writeJITModule :: NativeConfig -> String -> IO FilePath
writeJITModule config llvmIR = do
  let modulePath = ncOutputPath config ++ ".ll"
  createDirectoryIfMissing True (takeDirectory modulePath)
  writeFile modulePath llvmIR
  pure modulePath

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
  bundleResult <- case ncToolchainBundle config of
    Just bundle -> pure (Right bundle)
    Nothing -> discoverToolchainBundle
  case bundleResult of
    Left problem -> pure $ nativeFailure "TLC-TOOL-0001" stageToolchain
      ToolchainDiagnostic "bundled native toolchain was not found" problem
    Right bundle -> do
      runtimeExists <- doesFileExist (toolchainRuntimeArtifact bundle)
      if not runtimeExists
        then pure $ nativeFailure "TLC-TOOL-0001" stageToolchain
          ToolchainDiagnostic "bundled native runtime was not found"
          (toolchainRuntimeArtifact bundle)
        else compile bundle llvmPath
  where
    compile bundle llvmPath = do
      let optimization = "-O" ++ show (ncOptLevel config)
          arguments =
            ["-std=c++17", optimization, "-flto", "-march=native"]
            ++ fpContractClangArgs (ncFPContract config)
            ++ debugInfoClangArgs (ncDebugInfo config)
            ++ toolchainCompileArguments bundle
            ++ ["-fuse-ld=" ++ toolchainLLD bundle]
            ++ map ("-L" ++) (toolchainLinkSearchPaths bundle)
            ++ [ llvmPath
               , toolchainRuntimeArtifact bundle
               , "-o"
               , ncOutputPath config
               ]
            ++ map ("-l" ++) (toolchainLinkLibraries bundle)
      (exitCode, _, standardError) <-
        readProcessWithExitCode (toolchainClangXX bundle) arguments ""
      case exitCode of
        ExitSuccess -> pure (CompileOK (ncOutputPath config))
        ExitFailure code -> pure $ CompileDiagnostic $
          (mkDiagnostic "TLC-TOOL-0001" stageToolchain SeverityError
            ToolchainDiagnostic SourceInteractive "clang++ failed"
            ("exit " ++ show code ++ ": " ++ standardError))
            { diagnosticTarget = Just "native"
            , diagnosticNotes = ["LLVM input: " ++ llvmPath]
            }

nativeDiagnostic
  :: String
  -> StageId
  -> DiagnosticCategory
  -> String
  -> String
  -> Diagnostic
nativeDiagnostic code stage category title detail =
  (mkDiagnostic code stage SeverityError category SourceInteractive title detail)
    { diagnosticTarget = Just "native" }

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
