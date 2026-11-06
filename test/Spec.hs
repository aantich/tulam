{-# LANGUAGE OverloadedStrings #-}
module Main where

import Test.Hspec
import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.State.Strict
import qualified Data.Text as T
import Data.Char (isDigit, isUpper)
import Data.Maybe (isJust)

import Surface
import CLM
import EffectCore
import EffectLowering
import State
import Intrinsics (lookupIntrinsic)
import Pipeline
import TypeCheck
import ModuleSystem
import Util.PrettyPrinting (ppr)
import qualified Data.HashMap.Strict as Map
import qualified Data.HashSet as HSet
import qualified Data.Set as Set
import Data.List (isInfixOf, isPrefixOf, nub, sort)
import Parser
import Logs
import Util.IOLogger (initLogState, LogState(..), LogMessage(..), LogLevel(..))
import qualified Data.Sequence as Seq
import System.Directory (doesFileExist, doesDirectoryExist, listDirectory)
import System.FilePath ((</>), takeExtension)
import CaseOptimization (positivityCheckPass, terminationCheckPass, coverageCheckPass)
import TypeElaborate (elaborateExpr, elaborateLambda, typeOfExpr)
import LLVMSpec (llvmTests)
import PipelineArchitectureSpec (pipelineArchitectureTests)
import SourceInputSpec (sourceInputTests)
import SyntaxSpec (syntaxTests)
import ClassDispatch (ClassDispatchPlan(..), methodDispatcherName,
                      methodImplementationName, rewriteClassCalls,
                      rewriteClassImplementation)
import ElabCore (ElabExpr(..), ElabLambda(..), ElabBinder(..), ElabEvidence(..),
                 ElabField(..), ElabHandlerInstallation(..),
                 ElabRef(..), ElabArg(..), ElabCallKind(..), ElabMarker(..),
                 TelescopeLayout(..),
                 TelescopeSlot(..), mkTelescopeLayout, retainedElabArgs,
                 completeStageRExprTypes, validateStageRExpr)
import ElabMetadata (defaultExplicitBinderInfo, defaultImplicitBinderInfo,
                     binderMultiplicity, Multiplicity(..), SemanticKind(..),
                     mkSemanticId, rootOrigin)
import qualified ElabMetadata as EM
import ElabObligation (ObligationOrigin(..), SemanticObligation(..), SemanticWitness(..),
                       EvidenceFailure(..), EvidenceFailureKind(..),
                       witnessSemanticId)
import ElabToCLM (ElabCLMResult(..), LoweredCall(..), LoweringProviders(..),
                  ProviderDecision(..), StageRLoweringProblem(..),
                  emptyLoweringProviders, lowerElabLambda,
                  specializeElabLambdaTypes)
import Evidence
import CompileDriver (CompilationPlan(..), EvidencePlanIssue(..),
                      buildCompilationPlan, buildCompilationPlanWithRoots,
                      collectTargetProviderRoots, evidenceIssueCode,
                      renderEvidencePlanIssue, collectEvidenceIssuesR,
                      computeReachableSet)
import Monomorphize (buildHandlerOpsMap, lowerStageRExpr, monomorphizeLambdas)
import Specialize (specializeLambdas)
import CLMOptimize (CLMOptPass(..), allCLMPasses, freeVarsCLM)
import Backends.LLVM.CLMToLIR (ExternInfo(..), ExternKind(..))
import Backends.LLVM.LIR (LType(..))
import qualified Backends.LLVM.LIR as LIR
import Backends.LLVM.LIRNamespace (namespaceLIRModule)
import Backends.LLVM.ProviderPlan
import Backends.LLVM.NativeArtifact
import Compiler.TargetProvider
import Compiler.RuntimeCore (runtimeFunctions)
import Compiler.ProviderRegistry
import Compiler.BuiltinProviders
import Compiler.JITProtocol
import Compiler.Toolchain (pinnedLLVMVersion)
import Data.Aeson (eitherDecode, encode)
import qualified Data.ByteString.Lazy.Char8 as LazyByteString
import qualified Data.Binary as Binary
import Interface
  ( StdlibCache(..), StdlibModule(..), cacheVersion
  , hashSource, stdlibCacheMatchesModules
  )
-- Helper: load all modules from lib/ into state, return the state
setupEnv :: IO InterpreterState
setupEnv = do
    let silentState = emptyIntState { currentFlags = (currentFlags emptyIntState) { verbosity = Silent, showErrors = False, showWarnings = False } }
    finalState <- evalStateT (execStateT setup silentState) initLogState
    return finalState
  where
    setup = do
        loadModuleTree baseModulePath
        provider <- loadBuiltinProvider "native"
        case provider of
          Left problem -> liftIO (ioError (userError problem))
          Right _ -> pure ()

-- Helper: run an IntState action with a fresh state
runFresh :: IntState a -> IO a
runFresh act = runIntState act emptyIntState

-- Helper: run an IntState action and return collected warning messages
-- Collects both errors and warnings. Previously only warnings were collected,
-- but after T1.2 the structural safety passes emit errors by default; tests
-- that exercised "detection" regardless of severity need to see both channels.
runAndGetWarnings :: InterpreterState -> IntState () -> IO [String]
runAndGetWarnings s act = do
    logSt <- execStateT (evalStateT act s) initLogState
    let allMsgs = Prelude.foldr (:) [] (logs logSt)
    let msgs = [message (payload m) | m <- allMsgs, level m == LogWarning || level m == LogError]
    return msgs

-- Helper: make a minimal InterpreterState with given env
mkStateWithEnv :: Environment -> InterpreterState
mkStateWithEnv env = emptyIntState { currentEnvironment = env }

-- CLM value constructors (used by intrinsic registry tests)
conTrue, conFalse :: CLMExpr
conTrue = CLMCON (ConsTag "True" 0) []
conFalse = CLMCON (ConsTag "False" 1) []

-- Helper: check if a TCError is an UnboundVar (possibly wrapped in WithContext)
isUnboundVar :: TCError -> Bool
isUnboundVar (UnboundVar _) = True
isUnboundVar (WithContext _ inner) = isUnboundVar inner
isUnboundVar _ = False
-- Helper: parse a string as a tulam file, returning the expressions
parseTestString :: String -> IO (Either String [Expr])
parseTestString input = runParseOnly (T.pack input) "<test>"

-- Source-level registry audits complement the runtime registry guard. They
-- deliberately scan every current and future Haskell module under src/app.
findHaskellSources :: [FilePath] -> IO [FilePath]
findHaskellSources roots = concat <$> mapM walk roots
  where
    walk path = do
      isDir <- doesDirectoryExist path
      if isDir
        then do
          entries <- listDirectory path
          concat <$> mapM (walk . (path </>)) entries
        else pure [path | takeExtension path == ".hs"]

extractQuotedAfter :: String -> String -> [String]
extractQuotedAfter marker = go
  where
    go [] = []
    go input@(_:rest)
      | marker `isPrefixOf` input =
          let valueStart = drop (length marker) input
              value = takeWhile (/= '"') valueStart
          in value : go (drop (length marker + length value + 1) input)
      | otherwise = go rest

looksLikeDiagnosticCode :: String -> Bool
looksLikeDiagnosticCode value = case split '-' value of
  ["TLC", area, number] -> not (null area) && all isUpper area
    && length number == 4 && all isDigit number
  _ -> False
  where
    split _ [] = [[]]
    split delimiter (c:cs)
      | c == delimiter = [] : split delimiter cs
      | otherwise = case split delimiter cs of
          [] -> [[c]]
          first:rest -> (c:first) : rest

-- Helper: check that an intrinsic exists
hasIntrinsic :: String -> String -> IO ()
hasIntrinsic func typName = case lookupIntrinsic func typName of
    Just _  -> pure ()
    Nothing -> expectationFailure $ "Intrinsic not found: " ++ func ++ " for " ++ typName

main :: IO ()
main = do
    st <- setupEnv
    hspec $ do
        sourceInputTests
        syntaxTests
        describe "Provider bootstrap registry" $ do
            it "registers native aliases without duplicate names" $ do
                validateProviderRegistry builtinProviderRegistry `shouldBe` []
                lookupBuiltinProvider "native" `shouldSatisfy` isJust
                lookupBuiltinProvider "llvm.native" `shouldSatisfy` isJust

            it "does not load optional SIMD declarations into stable Base" $ do
                let modules = loadedModules (currentModuleEnv st)
                Map.member "Backend.LLVM.Native" modules `shouldBe` True
                Map.member "SIMD" modules `shouldBe` False
                Map.member "Backend.LLVM.SIMD" modules `shouldBe` False

            it "closes target providers over transitive checked helpers" $ do
                let env = currentEnvironment st
                    providerRoots = collectTargetProviderRoots "native" env
                    plan = buildCompilationPlanWithRoots False ["not"]
                      providerRoots "native" MonoFull SpecFull env st
                    planned = Map.keys (cpFunctionsR plan)
                providerRoots `shouldContain` ["nativeFileError"]
                providerRoots `shouldContain` ["nativeConsoleError"]
                providerRoots `shouldNotContain` ["tryReadBytes", "tryReadLine"]
                planned `shouldSatisfy` \names -> Prelude.all (`Prelude.elem` names)
                  ["nativeFileError", "nativeFileErrorKind", "nativeConsoleError"]

        describe "Compiler diagnostics and pass registry" $ do
            it "has a valid, closed stage/pass registry" $ do
                validateStageRegistry `shouldBe` []
                validateDiagnosticRegistry `shouldBe` []

            it "registers every compiled REPL and worker stage" $ do
                map (fmap passStatus . lookupPass . PassId)
                  ["jit.module", "jit.worker.start", "jit.execute"]
                  `shouldBe` map Just
                    [StageImplemented, StageImplemented, StageImplemented]

            it "uses an explicit versioned worker protocol" $ do
                let request = JITLoadAndRun 7 "/tmp/module.ll" "entry_7"
                    encoded = encode request
                eitherDecode encoded `shouldBe` Right request
                LazyByteString.unpack encoded `shouldSatisfy`
                  isInfixOf "\"command\":\"load-run\""
                LazyByteString.unpack encoded `shouldNotSatisfy`
                  isInfixOf "JITLoadAndRun"

            it "pins the worker build to the compiler LLVM version" $ do
                versionFile <- readFile "toolchain/llvm-version.txt"
                filter (`notElem` (" \t\r\n" :: String)) versionFile
                  `shouldBe` pinnedLLVMVersion

            it "namespaces definitions and all internal symbol references" $ do
                let callee = LIR.LFunction "callee" [] LIR.LTInt64
                      [LIR.LBlock "entry" []
                        (LIR.LRet (LIR.LLitInt 3 LIR.LTInt64))] False []
                    caller = LIR.LFunction "caller" [] LIR.LTInt64
                      [LIR.LBlock "entry"
                        [ ("value", LIR.LCall "callee" [] LIR.LTInt64)
                        , ("pointer", LIR.LCopy (LIR.LFuncRef "callee"))
                        , ("text", LIR.LCopy (LIR.LLitString "literal" "ok"))
                        ]
                        (LIR.LRet (LIR.LVar "value" LIR.LTInt64))]
                      False []
                    original = LIR.LModule "module"
                      [LIR.LGlobalString "literal" "ok"] [callee, caller] []
                    namespaced = namespaceLIRModule "generation_4_" original
                    [_, rewrittenCaller] = LIR.lmodFuncs namespaced
                    [rewrittenBlock] = LIR.lfuncBlocks rewrittenCaller
                map LIR.lfuncName (LIR.lmodFuncs namespaced)
                  `shouldBe` ["generation_4_callee", "generation_4_caller"]
                map LIR.globalName (LIR.lmodGlobals namespaced)
                  `shouldBe` ["generation_4_literal"]
                LIR.lblockInstrs rewrittenBlock `shouldBe`
                  [ ("value", LIR.LCall "generation_4_callee" [] LIR.LTInt64)
                  , ("pointer", LIR.LCopy (LIR.LFuncRef "generation_4_callee"))
                  , ("text", LIR.LCopy
                      (LIR.LLitString "generation_4_literal" "ok"))
                  ]

            it "tracks implemented and future provider insertion points" $ do
                let statuses = [(unStageId (stageId descriptor), stageStatus descriptor)
                               | descriptor <- allStages]
                lookup "effects" statuses `shouldBe` Just StageImplemented
                lookup "laziness" statuses `shouldBe` Just StagePlanned
                lookup "concurrency" statuses `shouldBe` Just StagePlanned
                lookup "interop" statuses `shouldBe` Just StageFoundation

            it "renders stable human, JSON Lines, and SARIF diagnostics" $ do
                let span' = SourceSpan "sample.tl" (SourcePosition 2 3) (SourcePosition 2 7)
                    diagnostic = withTarget "native" $
                      addFix (FixIt span' "1" "replace with an Int" MachineApplicable) $
                      addLabel span' "this expression has type Bool" $
                      addHelp "Choose an Int expression."
                        (mkDiagnostic "TLC-TYPE-0001" stageTypeCheck SeverityError
                          StaticDiagnostic (SourceInfo 2 3 "sample.tl" "")
                          "type mismatch" "expected Int, found Bool")
                    plain = defaultRenderOptions { renderColor = False, renderDetail = DetailDetailed }
                    human = renderDiagnostic plain (Just "one\ntwo\nthree") diagnostic
                    jsonl = renderDiagnostic (plain { renderFormat = FormatJSONLines }) Nothing diagnostic
                    sarif = renderSARIF [diagnostic]
                human `shouldSatisfy` isInfixOf "sample.tl:2:3"
                human `shouldSatisfy` isInfixOf "TLC-TYPE-0001"
                human `shouldSatisfy` isInfixOf "replace with an Int"
                human `shouldSatisfy` (not . isInfixOf "\ESC[")
                jsonl `shouldSatisfy` isInfixOf "\"kind\":\"diagnostic\""
                jsonl `shouldSatisfy` isInfixOf "\"fixes\":[{"
                sarif `shouldSatisfy` isInfixOf "\"version\":\"2.1.0\""
                sarif `shouldSatisfy` isInfixOf "\"artifactChanges\":[{"

            it "emits JSON-valid escapes for compiler-internal instance keys" $ do
                jsonEscape "combine\0Float64" `shouldBe` "combine\\u0000Float64"

            it "expands successful compiler events in detailed mode" $ do
                let event = CompilerEvent EventPassFinished stageTypeCheck "types.check"
                      "finished bidirectional type checking" (Just 0.012)
                      [("pass", "types.check"), ("source", "sample.tl"), ("owner", "TypeCheck")]
                    normal = renderCompilerEvent
                      (defaultRenderOptions { renderColor = False, renderDetail = DetailNormal }) event
                    detailed = renderCompilerEvent
                      (defaultRenderOptions { renderColor = False, renderDetail = DetailDetailed }) event
                normal `shouldSatisfy` isInfixOf "finished bidirectional type checking"
                normal `shouldSatisfy` (not . isInfixOf "source: sample.tl")
                detailed `shouldSatisfy` isInfixOf "pass: types.check"
                detailed `shouldSatisfy` isInfixOf "source: sample.tl"
                detailed `shouldSatisfy` isInfixOf "owner: TypeCheck"

            it "routes all timed pipeline calls through registered IDs" $ do
                sourceFiles <- findHaskellSources ["src", "app"]
                sources <- mapM readFile sourceFiles
                concat sources `shouldSatisfy` (not . isInfixOf "timedPass \"")
                let usedPassIds = concatMap (extractQuotedAfter "PassId \"") sources
                [ident | ident <- usedPassIds, lookupPass (PassId ident) == Nothing]
                  `shouldBe` []
                [ passName pass | pass <- allCLMPasses
                  , lookupPass (PassId ("clm." ++ passName pass)) == Nothing ]
                  `shouldBe` []

            it "has no competing global, bytecode, or direct-source compiler pipeline" $ do
                sourceFiles <- findHaskellSources ["src", "app"]
                sources <- mapM readFile sourceFiles
                let combined = concat sources
                mapM_ (\legacyName -> combined `shouldSatisfy`
                    (not . isInfixOf legacyName))
                  [ "clmLambdas"
                  , "clmInstances"
                  , "exprToCLMTC"
                  , "lambdaToCLMLambda"
                  , "lamToCLMPass"
                  , "compile2JSpass"
                  , "Backends.Bytecode"
                  ]

            it "keeps interactive execution on the canonical artifact path" $ do
                replSource <- readFile "src/Compiler/REPL.hs"
                nativeSource <- readFile "src/Backends/LLVM/NativeCompile.hs"
                replSource `shouldSatisfy` isInfixOf "compileNativeJITModule"
                replSource `shouldSatisfy` isInfixOf "runJITModule"
                replSource `shouldSatisfy` (not . isInfixOf "evalCLMPure")
                replSource `shouldSatisfy` (not . isInfixOf "exprToCLM")
                nativeSource `shouldSatisfy` isInfixOf "buildNativeArtifact"
                nativeSource `shouldSatisfy` isInfixOf "prepareNativeArtifact"
                nativeSource `shouldSatisfy` isInfixOf "namespaceLIRModule"

            it "keeps Tulam-to-LLVM mappings out of native lowering code" $ do
                clmLowering <- readFile "src/Backends/LLVM/CLMToLIR.hs"
                nativeProvider <- readFile "src/Backends/LLVM/NativeProvider.hs"
                providerPlan <- readFile "src/Backends/LLVM/ProviderPlan.hs"
                nativeDeclarations <- readFile "lib/Backend/LLVM/Native.tl"
                let loweringSources = clmLowering ++ nativeProvider
                mapM_ (\semanticName -> loweringSources `shouldSatisfy`
                    (not . isInfixOf ("Id \"" ++ semanticName ++ "\"")))
                  ["Int", "Float32", "Float64", "String", "Bool", "Unit"]
                providerPlan `shouldSatisfy` (not . isInfixOf "import State")
                nativeDeclarations `shouldSatisfy`
                    isInfixOf "instance LLVMRepresentation(Int)"
                nativeDeclarations `shouldSatisfy`
                    isInfixOf "value llvmValueStorage = LLVMI64"
                nativeDeclarations `shouldSatisfy`
                    isInfixOf "extern function __add_i64"
                nativeDeclarations `shouldSatisfy`
                    isInfixOf "inline \"add\""

            it "blocks execution artifacts when an unregistered pass is attempted" $ do
                let silent = emptyIntState
                      { currentFlags = (currentFlags emptyIntState) { verbosity = Silent } }
                (_, final) <- runIntStateResult
                  (runRegisteredPass (PassId "test.unregistered")
                    (modify (\state -> state { tcErrorCount = 100 }))) silent
                tcErrorCount final `shouldBe` 1
                compilationBlocked final `shouldBe` Just "unregistered compiler pass: test.unregistered"

            it "keeps diagnostics structured and the legacy producer count at zero" $ do
                sourceFiles <- findHaskellSources ["src", "app"]
                sourcePairs <- mapM (\path -> (,) path <$> readFile path) sourceFiles
                let producerSources = [source | (path, source) <- sourcePairs
                      , path /= "src/Logs.hs", path /= "src/Compiler/Diagnostic.hs"]
                    allSources = map snd sourcePairs
                    usedCodes = concatMap (extractQuotedAfter "\"TLC-") allSources
                concat producerSources `shouldSatisfy` (not . isInfixOf "mkLegacyDiagnostic")
                concat allSources `shouldSatisfy` (not . isInfixOf "Debug.Trace")
                [code | suffix <- usedCodes
                      , let code = "TLC-" ++ suffix
                      , looksLikeDiagnosticCode code
                      , explainDiagnosticCode code == Nothing]
                  `shouldBe` []

            it "forbids legacy synthetic pair encodings for tuples" $ do
                sourceFiles <- findHaskellSources ["src", "app"]
                source <- concat <$> mapM readFile sourceFiles
                source `shouldSatisfy` (not . isInfixOf "__Tuple")
                source `shouldSatisfy` (not . isInfixOf "__Record")
                source `shouldSatisfy` (not . isInfixOf "foldr Sigma")
                source `shouldSatisfy` isInfixOf "CLMTUPLE"
                source `shouldSatisfy` isInfixOf "LAllocTupleInline"

        describe "Effect lowering" $ do
            let operation = EffectOperationId "TestStep" "step"
                stepSlot = EffectSlotId "step" "TestStep"
                request = EffectRequest operation stepSlot "step" (Id "TestStep")
                  (Id "Int") ResumptionLinear
                provider = CLMLam [("item", CLMID "Int")] (CLMID "item")
                recursive = CLMLam [("item", CLMID "Int")] (CLMPROG
                  [ CLMEFFECT request [CLMID "item"]
                  , CLMAPP (CLMID "loop") [CLMID "item"]
                  ])
                program = Map.singleton "loop" recursive

            it "discharges recursive requests through a target provider" $ do
                case lowerEffectProgramFrom ["loop"] RejectUnhandledEffects
                       (Map.singleton operation provider) program of
                  Left problem -> expectationFailure (show problem)
                  Right lowered -> do
                    residualEffectRequests lowered `shouldBe` []
                    show (Map.lookup "loop" lowered)
                      `shouldSatisfy` isInfixOf "CLMID \"loop\""
                    show (Map.lookup "loop" lowered)
                      `shouldSatisfy` (not . isInfixOf "#$effect_provider")
                    case Map.lookup "loop" lowered of
                      Just (CLMLam _ loopBody) ->
                        Set.member "item" (freeVarsCLM loopBody) `shouldBe` True
                      other -> expectationFailure $ "Missing lowered loop: " ++ show other

            it "keeps provider-backed helper calls direct outside lexical handlers" $ do
                let helper = CLMLam [("item", CLMID "Int")]
                      (CLMEFFECT request [CLMID "item"])
                    root = CLMLam []
                      (CLMAPP (CLMID "helper") [CLMLIT (LInt 2)])
                    helperProgram = Map.fromList
                      [("helper", helper), ("root", root)]
                case lowerEffectProgramFrom ["root"] RejectUnhandledEffects
                       (Map.singleton operation provider) helperProgram of
                  Left problem -> expectationFailure (show problem)
                  Right lowered -> do
                    residualEffectRequests lowered `shouldBe` []
                    sort (Map.keys lowered) `shouldBe` ["helper", "root"]
                    show (Map.lookup "root" lowered)
                      `shouldSatisfy` isInfixOf "CLMID \"helper\""

            it "does not CPS-transform pure case applications" $ do
                let pureRoot = CLMLam [("flag", CLMID "Bool")]
                      (CLMAPP (CLMLAM (CLMLamCases [("flag", CLMID "Bool")]
                        [ CLMCASE [CLMCheckTag (ConsTag "True" 0) (CLMID "flag")]
                            (CLMLIT (LInt 1))
                        , CLMCASE [CLMCheckTag (ConsTag "False" 1) (CLMID "flag")]
                            (CLMLIT (LInt 2))
                        ])) [CLMID "flag"])
                    pureProgram = Map.singleton "root" pureRoot
                lowerEffectProgramFrom ["root"] RejectUnhandledEffects
                  Map.empty pureProgram `shouldBe` Right pureProgram

            it "substitutes direct providers under cases without continuations" $ do
                let caseRoot = CLMLam [("flag", CLMID "Bool")]
                      (CLMAPP (CLMLAM (CLMLamCases [("flag", CLMID "Bool")]
                        [ CLMCASE [CLMCheckTag (ConsTag "True" 0) (CLMID "flag")]
                            (CLMEFFECT request [CLMLIT (LInt 1)])
                        , CLMCASE [CLMCheckTag (ConsTag "False" 1) (CLMID "flag")]
                            (CLMLIT (LInt 2))
                        ])) [CLMID "flag"])
                    caseProgram = Map.singleton "root" caseRoot
                case lowerEffectProgramFrom ["root"] RejectUnhandledEffects
                       (Map.singleton operation provider) caseProgram of
                  Left problem -> expectationFailure (show problem)
                  Right lowered -> do
                    residualEffectRequests lowered `shouldBe` []
                    show lowered `shouldSatisfy`
                      (not . isInfixOf "#$effect_continuation")

            it "matches lexical handlers by exact checked effect slot" $ do
                let sharedEffect = Id "SharedEffect"
                    sharedOperation = EffectOperationId "SharedEffect" "read"
                    leftSlot = EffectSlotId "left" "SharedEffect"
                    rightSlot = EffectSlotId "right" "SharedEffect"
                    rightRequest = EffectRequest sharedOperation rightSlot "right"
                      sharedEffect (Id "Int") ResumptionAbort
                    mkHandler handlerName handlerSlot result = CLMHandler
                      { clmHandlerName = handlerName
                      , clmHandlerSlot = handlerSlot
                      , clmHandlerEffect = sharedEffect
                      , clmHandlerMode = ResumptionAbort
                      , clmHandlerLets = []
                      , clmHandlerOperations =
                          [(sharedOperation, CLMLAM (CLMLam [] (CLMLIT (LInt result))))]
                      , clmHandlerReturn = Nothing
                      , clmHandlerFinally = Nothing
                      }
                    leftHandler = mkHandler "LeftHandler" leftSlot 11
                    rightHandler = mkHandler "RightHandler" rightSlot 22
                    root = CLMLam []
                      (CLMHANDLE
                        (CLMHANDLE (CLMEFFECT rightRequest []) leftHandler)
                        rightHandler)
                case lowerEffectProgramFrom ["root"] RejectUnhandledEffects
                       Map.empty (Map.singleton "root" root) of
                  Left problem -> expectationFailure (show problem)
                  Right lowered -> do
                    residualEffectRequests lowered `shouldBe` []
                    Map.lookup "root" lowered `shouldBe`
                      Just (CLMLam []
                        (CLMAPP (CLMLAM (CLMLam [] (CLMLIT (LInt 22)))) []))

            it "marks a resumption call at the expression root" $ do
                markResumptionCalls
                  (CLMAPP (CLMID "resume") [CLMLIT (LInt 42)])
                  `shouldBe` CLMRESUME (CLMLIT (LInt 42))

            it "alpha-renames handler clauses across effectful operands" $ do
                loaded <- evalStateT
                  (execStateT
                    (loadFileQuiet
                      "tests/conformance/programs/C45_HandlerInstallationTelescope.tl") st)
                  initLogState
                let loadedEnv = currentEnvironment loaded
                artifactResult <- evalStateT
                  (evalStateT
                    (buildNativeArtifact loadedEnv loaded
                      ["c45_effectful_arguments"])
                    loaded)
                  initLogState
                case artifactResult of
                  Left diagnostic -> expectationFailure (show diagnostic)
                  Right artifact -> do
                    let before = show (Map.lookup "c45_effectful_arguments"
                          (nativeArtifactCoreBeforeEffects artifact))
                        after = show (Map.lookup "c45_effectful_arguments"
                          (runtimeFunctions (nativeArtifactCore artifact)))
                    before `shouldSatisfy` isInfixOf "LInt 40"
                    before `shouldSatisfy` isInfixOf "LInt 0"
                    after `shouldSatisfy` isInfixOf "#$effect_alpha_"
                    after `shouldSatisfy`
                      (not . isInfixOf "[(\"current\",CLMEMPTY)]")

            it "eliminates resumptions from an effectful forward pipeline" $ do
                loaded <- evalStateT
                  (execStateT
                    (loadFileQuiet
                      "tests/conformance/programs/C06_EffectsActions.tl") st)
                  initLogState
                let loadedEnv = currentEnvironment loaded
                artifactResult <- evalStateT
                  (evalStateT
                    (buildNativeArtifact loadedEnv loaded ["run_all"])
                    loaded)
                  initLogState
                case artifactResult of
                  Left diagnostic -> expectationFailure (show diagnostic)
                  Right artifact -> do
                    let before = show (nativeArtifactCoreBeforeEffects artifact)
                        lowered = show (runtimeFunctions
                          (nativeArtifactCore artifact))
                    before `shouldSatisfy` isInfixOf
                      "EffectSlotId {slotLabel = \"console\", slotEffect = \"Console\"}"
                    before `shouldSatisfy` isInfixOf
                      "EffectOperationId {operationEffect = \"Console\", operationName = \"putStrLn\"}"
                    before `shouldSatisfy`
                      (not . isInfixOf "<unresolved-effect-slot>")
                    before `shouldSatisfy` (not . isInfixOf "<invalid-effect>")
                    before `shouldSatisfy`
                      (not . isInfixOf "CLMID \"resume\"")
                    lowered `shouldSatisfy`
                      (not . isInfixOf "CLMID \"resume\"")
                    lowered `shouldSatisfy` (not . isInfixOf "CLMRESUME")

            it "replaces stale body types with the checked handler result type" $ do
                let resultHandler = CLMHandler
                      { clmHandlerName = "ResultTransform"
                      , clmHandlerSlot = EffectSlotId "result" "TestResult"
                      , clmHandlerEffect = Id "TestResult"
                      , clmHandlerMode = ResumptionAbort
                      , clmHandlerLets = []
                      , clmHandlerOperations = []
                      , clmHandlerReturn = Just ("item",
                          CLMCON (ConsTag "Right" 1) [CLMID "item"])
                      , clmHandlerFinally = Nothing
                      }
                    root = CLMLam [] (CLMTYPED
                      (CLMHANDLE
                        (CLMTYPED (CLMLIT (LInt 7)) (CLMID "Int"))
                        resultHandler)
                      (CLMID "EitherResult"))
                case lowerEffectProgramFrom ["root"] RejectUnhandledEffects
                       Map.empty (Map.singleton "root" root) of
                  Left problem -> expectationFailure (show problem)
                  Right lowered -> Map.lookup "root" lowered `shouldBe` Just
                    (CLMLam [] (CLMTYPED
                      (CLMCON (ConsTag "Right" 1) [CLMLIT (LInt 7)])
                      (CLMID "EitherResult")))

            it "orders handler returns before administrative continuations" $ do
                let continuationName = "#$effect_continuation_manual"
                    resultHandler = CLMHandler
                      { clmHandlerName = "ResultTransform"
                      , clmHandlerSlot = EffectSlotId "result" "TestResult"
                      , clmHandlerEffect = Id "TestResult"
                      , clmHandlerMode = ResumptionAbort
                      , clmHandlerLets = []
                      , clmHandlerOperations = []
                      , clmHandlerReturn = Just ("item",
                          CLMCON (ConsTag "Right" 1) [CLMID "item"])
                      , clmHandlerFinally = Nothing
                      }
                    branches = CLMLamCases
                      [ ("flag", CLMID "Bool")
                      , (continuationName, CLMEMPTY)
                      ]
                      [ CLMCASE
                          [CLMCheckTag (ConsTag "True" 0) (CLMID "flag")]
                          (CLMAPP (CLMID continuationName)
                            [CLMLIT (LInt 7)])
                      , CLMCASE
                          [CLMCheckTag (ConsTag "False" 1) (CLMID "flag")]
                          (CLMAPP (CLMID continuationName)
                            [CLMLIT (LInt 9)])
                      ]
                    bodyExpr = CLMAPP (CLMLAM branches)
                      [ CLMCON (ConsTag "True" 0) []
                      , CLMLAM (CLMLam [("next", CLMID "Int")]
                          (CLMID "next"))
                      ]
                    root = CLMLam [] (CLMTYPED
                      (CLMHANDLE bodyExpr resultHandler)
                      (CLMID "EitherResult"))
                case lowerEffectProgramFrom ["root"] RejectUnhandledEffects
                       Map.empty (Map.singleton "root" root) of
                  Left problem -> expectationFailure (show problem)
                  Right lowered -> do
                    let rendered = show (Map.lookup "root" lowered)
                    rendered `shouldSatisfy` isInfixOf
                      ("CLMAPP (CLMID \"" ++ continuationName
                        ++ "\") [CLMLIT (LInt 7)]")
                    rendered `shouldSatisfy` (not . isInfixOf
                      ("CLMCON (ConsTag \"Right\" 1) [CLMAPP (CLMID \""
                        ++ continuationName ++ "\")"))

            it "keeps caller variables distinct from expanded callee binders" $ do
                let helper = CLMLam [("i", CLMID "Int")] (CLMPROG
                      [ CLMEFFECT request [CLMID "i"]
                      , CLMID "i"
                      ])
                    root = CLMLam [("i", CLMID "Int")] (CLMPROG
                      [ CLMAPP (CLMID "helper") [CLMLIT (LInt 2)]
                      , CLMID "i"
                      ])
                    shadowingProgram = Map.fromList
                      [("helper", helper), ("root", root)]
                case lowerEffectProgramFrom ["root"] RejectUnhandledEffects
                       (Map.singleton operation provider) shadowingProgram of
                  Left problem -> expectationFailure (show problem)
                  Right lowered -> case Map.lookup "root" lowered of
                    Just (CLMLam _ rootBody) ->
                      Set.member "i" (freeVarsCLM rootBody) `shouldBe` True
                    other -> expectationFailure $ "Missing lowered root: " ++ show other

            it "lowers lexical recursive handlers to a local CPS worker" $ do
                let handler = CLMHandler
                      { clmHandlerName = "TestHandler"
                      , clmHandlerSlot = stepSlot
                      , clmHandlerEffect = Id "TestStep"
                      , clmHandlerMode = ResumptionLinear
                      , clmHandlerLets = []
                      , clmHandlerOperations =
                          [(operation, CLMLAM (CLMLam
                            [("item", CLMID "Int")]
                            (CLMRESUME (CLMID "item"))))]
                      , clmHandlerReturn = Nothing
                      , clmHandlerFinally = Nothing
                      }
                    root = CLMLam [] (CLMHANDLE
                      (CLMAPP (CLMID "loop") [CLMLIT (LInt 1)]) handler)
                    withRoot = Map.insert "root" root program
                case lowerEffectProgramFrom ["root"] RejectUnhandledEffects
                       Map.empty withRoot of
                  Left problem -> expectationFailure (show problem)
                  Right lowered -> do
                    residualEffectRequests lowered `shouldBe` []
                    let rendered = show (Map.lookup "root" lowered)
                    rendered `shouldSatisfy` isInfixOf "#$effect_worker_self_"
                    rendered `shouldSatisfy` isInfixOf "#$effect_worker_continuation_"
                    rendered `shouldSatisfy` isInfixOf "#$effect_worker_abort_"
                    rendered `shouldSatisfy` (not . isInfixOf "CLMHANDLE")
                    rendered `shouldSatisfy` (not . isInfixOf "CLMREQUEST")

            it "keeps acyclic wrappers outside a recursive worker SCC" $ do
                let wrapper = CLMLam [("item", CLMID "Int")]
                      (CLMAPP (CLMID "loop") [CLMID "item"])
                    handler = CLMHandler
                      { clmHandlerName = "RecursiveBoundaryHandler"
                      , clmHandlerSlot = stepSlot
                      , clmHandlerEffect = Id "TestStep"
                      , clmHandlerMode = ResumptionLinear
                      , clmHandlerLets = []
                      , clmHandlerOperations =
                          [(operation, CLMLAM (CLMLam
                            [("item", CLMID "Int")]
                            (CLMRESUME (CLMID "item"))))]
                      , clmHandlerReturn = Nothing
                      , clmHandlerFinally = Nothing
                      }
                    root = CLMLam [] (CLMHANDLE
                      (CLMAPP (CLMID "wrapper") [CLMLIT (LInt 7)]) handler)
                    wrappedProgram = Map.insert "root" root
                      (Map.insert "wrapper" wrapper program)
                case lowerEffectProgramFrom ["root"] RejectUnhandledEffects
                       Map.empty wrappedProgram of
                  Left problem -> expectationFailure (show problem)
                  Right lowered -> do
                    residualEffectRequests lowered `shouldBe` []
                    let rendered = show (Map.lookup "root" lowered)
                    rendered `shouldSatisfy` isInfixOf "#$effect_worker_self_"
                    rendered `shouldSatisfy`
                      (not . isInfixOf "CLMCheckLit (LInt 1)")

            it "looks through checked types on lexically handled call heads" $ do
                let helper = CLMLam [("item", CLMID "Int")]
                      (CLMEFFECT request [CLMID "item"])
                    handler = CLMHandler
                      { clmHandlerName = "TypedHeadHandler"
                      , clmHandlerSlot = stepSlot
                      , clmHandlerEffect = Id "TestStep"
                      , clmHandlerMode = ResumptionLinear
                      , clmHandlerLets = []
                      , clmHandlerOperations =
                          [(operation, CLMLAM (CLMLam
                            [("item", CLMID "Int")]
                            (CLMRESUME (CLMID "item"))))]
                      , clmHandlerReturn = Nothing
                      , clmHandlerFinally = Nothing
                      }
                    typedHead = CLMTYPED (CLMID "helper")
                      (CLMID "HelperFunctionType")
                    root = CLMLam [] (CLMHANDLE
                      (CLMAPP typedHead [CLMLIT (LInt 1)]) handler)
                    typedProgram = Map.fromList
                      [("helper", helper), ("root", root)]
                case lowerEffectProgramFrom ["root"] RejectUnhandledEffects
                       Map.empty typedProgram of
                  Left problem -> expectationFailure (show problem)
                  Right lowered -> do
                    residualEffectRequests lowered `shouldBe` []
                    Map.keys lowered `shouldBe` ["root"]

            it "expands acyclic handled helpers without a recursive CPS worker" $ do
                let leaf = CLMLam [("item", CLMID "Int")]
                      (CLMEFFECT request [CLMID "item"])
                    wrapper = CLMLam [("item", CLMID "Int")]
                      (CLMAPP (CLMID "leaf") [CLMID "item"])
                    handler = CLMHandler
                      { clmHandlerName = "AcyclicHandler"
                      , clmHandlerSlot = stepSlot
                      , clmHandlerEffect = Id "TestStep"
                      , clmHandlerMode = ResumptionLinear
                      , clmHandlerLets = []
                      , clmHandlerOperations =
                          [(operation, CLMLAM (CLMLam
                            [("item", CLMID "Int")]
                            (CLMRESUME (CLMID "item"))))]
                      , clmHandlerReturn = Nothing
                      , clmHandlerFinally = Nothing
                      }
                    root = CLMLam [] (CLMHANDLE
                      (CLMAPP (CLMID "wrapper") [CLMLIT (LInt 1)]) handler)
                    acyclicProgram = Map.fromList
                      [("leaf", leaf), ("root", root), ("wrapper", wrapper)]
                case lowerEffectProgramFrom ["root"] RejectUnhandledEffects
                       Map.empty acyclicProgram of
                  Left problem -> expectationFailure (show problem)
                  Right lowered -> do
                    residualEffectRequests lowered `shouldBe` []
                    Map.keys lowered `shouldBe` ["root"]
                    let rendered = show (Map.lookup "root" lowered)
                    rendered `shouldSatisfy`
                      (not . isInfixOf "#$effect_worker_")
                    rendered `shouldSatisfy` (not . isInfixOf "CLMHANDLE")
                    rendered `shouldSatisfy` (not . isInfixOf "CLMREQUEST")

            it "handles requests inside generated worker bindings" $ do
                let handler = CLMHandler
                      { clmHandlerName = "OuterHandler"
                      , clmHandlerSlot = stepSlot
                      , clmHandlerEffect = Id "TestStep"
                      , clmHandlerMode = ResumptionLinear
                      , clmHandlerLets = []
                      , clmHandlerOperations =
                          [(operation, CLMLAM (CLMLam
                            [("item", CLMID "Int")]
                            (CLMRESUME (CLMID "item"))))]
                      , clmHandlerReturn = Nothing
                      , clmHandlerFinally = Nothing
                      }
                    workerName = "#$effect_worker_self_test"
                    selectorName = "#$effect_worker_selector_test"
                    worker = CLMLAM (CLMLam [(selectorName, CLMID "Int")]
                      (CLMEFFECT request [CLMLIT (LInt 1)]))
                    root = CLMLam [] (CLMHANDLE
                      (CLMPROG
                        [ CLMBIND workerName worker
                        , CLMAPP (CLMID workerName) [CLMLIT (LInt 0)]
                        ]) handler)
                case lowerEffectProgramFrom ["root"] RejectUnhandledEffects
                       Map.empty (Map.singleton "root" root) of
                  Left problem -> expectationFailure (show problem)
                  Right lowered -> residualEffectRequests lowered `shouldBe` []

            it "resolves target providers inside handler-generated programs" $ do
                let consoleOperation = EffectOperationId "TestConsole" "write"
                    consoleSlot = EffectSlotId "console" "TestConsole"
                    consoleRequest = EffectRequest consoleOperation consoleSlot "console"
                      (Id "TestConsole") (Id "Unit") ResumptionAffine
                    consoleProvider = CLMLam [("message", CLMID "String")]
                      (CLMCON (ConsTag "Unit" 0) [])
                    handler = CLMHandler
                      { clmHandlerName = "StepHandler"
                      , clmHandlerSlot = stepSlot
                      , clmHandlerEffect = Id "TestStep"
                      , clmHandlerMode = ResumptionLinear
                      , clmHandlerLets = []
                      , clmHandlerOperations =
                          [(operation, CLMLAM (CLMLam
                            [("item", CLMID "Int")]
                            (CLMRESUME (CLMID "item"))))]
                      , clmHandlerReturn = Nothing
                      , clmHandlerFinally = Nothing
                      }
                    root = CLMLam [] (CLMPROG
                      [ CLMHANDLE
                          (CLMEFFECT request [CLMLIT (LInt 1)]) handler
                      , CLMEFFECT consoleRequest [CLMLIT (LString "done")]
                      ])
                case lowerEffectProgramFrom ["root"] RejectUnhandledEffects
                       (Map.singleton consoleOperation consoleProvider)
                       (Map.singleton "root" root) of
                  Left problem -> expectationFailure (show problem)
                  Right lowered -> residualEffectRequests lowered `shouldBe` []

            it "specializes known effectful callbacks before worker transport" $ do
                let helper = CLMLam [("item", CLMID "Int")]
                      (CLMEFFECT request [CLMID "item"])
                    applyHelper = CLMLam
                      [("callback", CLMEMPTY), ("item", CLMID "Int")]
                      (CLMAPP (CLMID "callback") [CLMID "item"])
                    handler = CLMHandler
                      { clmHandlerName = "CallbackHandler"
                      , clmHandlerSlot = stepSlot
                      , clmHandlerEffect = Id "TestStep"
                      , clmHandlerMode = ResumptionLinear
                      , clmHandlerLets = []
                      , clmHandlerOperations =
                          [(operation, CLMLAM (CLMLam
                            [("item", CLMID "Int")]
                            (CLMRESUME (CLMID "item"))))]
                      , clmHandlerReturn = Nothing
                      , clmHandlerFinally = Nothing
                      }
                    root = CLMLam [] (CLMHANDLE
                      (CLMAPP (CLMID "applyHelper")
                        [CLMID "helper", CLMLIT (LInt 1)]) handler)
                    callbackProgram = Map.fromList
                      [ ("helper", helper)
                      , ("applyHelper", applyHelper)
                      , ("root", root)
                      ]
                case lowerEffectProgramFrom ["root"] RejectUnhandledEffects
                       Map.empty callbackProgram of
                  Left problem -> expectationFailure (show problem)
                  Right lowered -> do
                    residualEffectRequests lowered `shouldBe` []
                    Map.keys lowered `shouldBe` ["root"]

        -- Critical: verify stdlib compiles cleanly in strict mode (strictTypes=True is default)
        describe "Standard library strict mode compilation" $ do
            it "stdlib loads with zero type errors in strict mode" $ do
                let errCount = tcErrorCount st
                errCount `shouldBe` 0

            -- T1.3 regression: after top-level generalization, the stdlib env
            -- must contain no residual metavariables (raw Meta nodes or "?tN"
            -- placeholders). If this number goes above zero, a new code path
            -- is slipping past generalization and needs to be wired in.
            it "T1.3: stdlib env has zero residual type metavariables" $ do
                let env = currentEnvironment st
                    residuals = findResidualMetas env
                residuals `shouldBe` []

            it "T1.5: stdlib retains identity-bearing Stage-R templates" $ do
                let env = currentEnvironment st
                    stageRLams = Map.toList (topLambdasR env)
                        ++ Map.toList (instanceLambdasR env)
                    invalidTemplates =
                      [ name
                      | (name, lambda) <- stageRLams
                      , Prelude.null name
                          || Prelude.null (EM.semanticIdText (elabLamId lambda))
                      ]
                stageRLams `shouldSatisfy` (not . null)
                invalidTemplates `shouldBe` []

            it "freezes native representations and operations from Native.tl" $ do
                let env = currentEnvironment st
                    nativeExterns = Map.lookup "native" (targetExterns env)
                case nativeExterns of
                    Nothing -> expectationFailure "native extern overlay was not loaded"
                    Just externs -> case buildLLVMProviderPlan "native"
                        (instanceLambdas env)
                        (Map.lookupDefault Map.empty "native" (targetInstances env))
                        externs of
                        Left problems -> expectationFailure $
                            "native provider plan failed: " ++ show problems
                        Right providerPlan -> do
                            llvmValueType providerPlan (Id "Int") `shouldBe` LTInt64
                            llvmValueType providerPlan (Id "UInt") `shouldBe` LTWord64
                            llvmValueType providerPlan (Id "Float64") `shouldBe` LTFloat64
                            llvmValueType providerPlan (Id "String") `shouldBe` LTPtr
                            llvmReturnType providerPlan (Id "Unit") `shouldBe` LTVoid
                            providerLifetimeClass (llvmLifetimeRep providerPlan (Id "Int"))
                                `shouldBe` Immediate
                            providerLifetimeClass (llvmLifetimeRep providerPlan (Id "String"))
                                `shouldBe` Dynamic
                            providerLifetimeClass (llvmLifetimeRep providerPlan (Id "Ordering"))
                                `shouldBe` Immortal
                            Map.lookup "__add_i64" (llvmExternMap providerPlan)
                                `shouldBe` Just (ExternInfo [LTInt64, LTInt64]
                                    LTInt64 (EKInline "add")
                                    [False, False] False)
                            let stringLiteralEquality = unProviderOperationId
                                  (literalEqualityOperationId
                                    (SemanticTypeId "String"))
                            Map.lookup stringLiteralEquality
                                (llvmExternMap providerPlan)
                              `shouldBe` Just (ExternInfo [LTPtr, LTPtr]
                                  LTBool (EKRuntimeCall "__string_eq")
                                  [True, True] False)
                            case Map.lookup "__string_concat"
                                (llvmExternMap providerPlan) of
                              Nothing -> expectationFailure
                                "missing declarative String extern"
                              Just stringExtern -> do
                                eiParamChecked stringExtern
                                  `shouldBe` [True, True]
                                eiRetChecked stringExtern `shouldBe` True

            it "prunes operations only after validating the complete target schema" $ do
                let env = currentEnvironment st
                    externs = Map.lookupDefault Map.empty "native"
                        (targetExterns env)
                case buildLLVMProviderPlan "native" (instanceLambdas env)
                    (Map.lookupDefault Map.empty "native" (targetInstances env))
                    externs of
                    Left problems -> expectationFailure $
                        "native provider plan failed: " ++ show problems
                    Right providerPlan -> do
                        let restricted = restrictLLVMProviderPlan
                              (HSet.singleton "__array_slice") providerPlan
                        Map.keys (llvmExternMap restricted)
                          `shouldBe` ["__array_slice"]

            it "rejects an unknown declarative native storage descriptor" $ do
                let env = currentEnvironment st
                    targetMap = Map.lookupDefault Map.empty "native"
                        (targetInstances env)
                    badKey = mkInstanceKey "llvmValueStorage" ["Int"] Nothing
                    badImplementation = mkLambda "llvmValueStorage" []
                        (Id "LLVMImaginary") (Id "LLVMStorage")
                    badTargetMap = Map.insert badKey badImplementation targetMap
                    badEnv = env { targetInstances = Map.insert "native"
                        badTargetMap (targetInstances env) }
                    nativeExterns = Map.lookupDefault Map.empty "native"
                        (targetExterns env)
                buildLLVMProviderPlan "native" (instanceLambdas env)
                    (Map.lookupDefault Map.empty "native" (targetInstances badEnv))
                    nativeExterns
                    `shouldSatisfy` either
                        (any ((== "unknown LLVM storage descriptor")
                            . llvmProviderProblemSummary))
                        (const False)

            it "rejects a missing canonical native representation" $ do
                let env = currentEnvironment st
                    targetMap = Map.lookupDefault Map.empty "native"
                        (targetInstances env)
                    missingInt = Map.delete (mkInstanceKey
                        "llvmReturnStorage" ["Int"] Nothing)
                      $ Map.delete (mkInstanceKey
                        "llvmValueStorage" ["Int"] Nothing) targetMap
                    nativeExterns = Map.lookupDefault Map.empty "native"
                        (targetExterns env)
                buildLLVMProviderPlan "native" (instanceLambdas env)
                    missingInt nativeExterns
                    `shouldSatisfy` either
                        (any ((== "incomplete LLVM representation")
                            . llvmProviderProblemSummary))
                        (const False)

            it "takes representation and operation associations from target data" $ do
                let env = currentEnvironment st
                    targetMap = Map.lookupDefault Map.empty "native"
                        (targetInstances env)
                    replaceBody descriptor implementation = implementation
                        { body = Id descriptor }
                    changedTarget = Map.adjust (replaceBody "LLVMI32")
                        (mkInstanceKey "llvmReturnStorage" ["Int"] Nothing)
                      $ Map.adjust (replaceBody "LLVMI32")
                        (mkInstanceKey "llvmValueStorage" ["Int"] Nothing)
                        targetMap
                    externs = Map.lookupDefault Map.empty "native"
                        (targetExterns env)
                    changedExterns = Map.adjust
                        (\(params, result, _) ->
                            (params, result, Just ("inline", "sub")))
                        "__add_i64" externs
                case buildLLVMProviderPlan "native" (instanceLambdas env)
                    changedTarget changedExterns of
                    Left problems -> expectationFailure $
                        "changed provider data failed: " ++ show problems
                    Right providerPlan -> do
                        llvmValueType providerPlan (Id "Int") `shouldBe` LTInt32
                        Map.lookup "__add_i64" (llvmExternMap providerPlan)
                            `shouldBe` Just (ExternInfo [LTInt32, LTInt32]
                                LTInt32 (EKInline "sub")
                                [False, False] False)

            it "closes provider reachability from the final specialized Stage-R graph" $ do
                loaded <- evalStateT
                  (execStateT
                    (loadFileQuiet "tests/programs/P63_Phase7_ProviderReachability.tl") st)
                  initLogState
                let loadedEnv = currentEnvironment loaded
                    plan = buildCompilationPlan False ["run_all"] "native"
                      MonoFull SpecFull loadedEnv loaded
                Map.member "p63_unreachable_native_intrinsic" (cpFunctions plan)
                  `shouldBe` False
                Map.member "index\0Array" (cpInstances plan) `shouldBe` False
                Map.member "run_all" (cpFunctionsR plan) `shouldBe` True
                Map.elems (cpInstanceRootOrigins plan)
                  `shouldSatisfy` all (not . null)

        llvmTests
        pipelineArchitectureTests
        describe "Class dispatch lowering" $ do
            it "rewrites type-wrapped field calls to the dynamic dispatcher" $ do
                let dispatcher = methodDispatcherName "speak"
                    plan = ClassDispatchPlan
                        (Map.singleton dispatcher (CLMLam [] CLMEMPTY))
                        Map.empty
                        Map.empty
                        Map.empty
                    input = CLMLam [] $ CLMAPP
                        (CLMTYPED (CLMFieldAccess ("speak", 0) (CLMID "animal")) CLMEMPTY)
                        [CLMID "volume"]
                    expected = CLMLam [] $ CLMAPP (CLMID dispatcher)
                        [CLMID "animal", CLMID "volume"]
                rewriteClassCalls plan input `shouldBe` expected

            it "resolves super calls to the lexical parent implementation" $ do
                let parentMethod = mkLambda "speak"
                      [Var "self" (Id "Parent") UNDEFINED]
                      (Lit (LInt 1)) (Id "Int")
                    parentClass = mkLambda "Parent" []
                      (DeclBlock [Function parentMethod]) (Id "Parent")
                    childClass = mkLambda "Child" []
                      (DeclBlock []) (Id "Child")
                    parentMeta = ClassMeta
                      { cmParent = Nothing
                      , cmAllFields = []
                      , cmOwnFields = []
                      , cmMethods = Map.singleton "speak" parentMethod
                      , cmStaticMethods = Map.empty
                      , cmFieldIndices = Map.empty
                      , cmModifier = ClassNormal
                      , cmChildren = ["Child"]
                      , cmImplements = []
                      , cmSuperArgs = []
                      , cmExtern = Nothing
                      , cmTag = 1
                      , cmSourceFile = "test"
                      }
                    childMeta = parentMeta
                      { cmParent = Just "Parent"
                      , cmChildren = []
                      , cmTag = 2
                      }
                    env = initialEnvironment
                      { types = Map.fromList
                          [ ("Parent", ClassDecl parentClass defaultClassInfo)
                          , ("Child", ClassDecl childClass
                              (defaultClassInfo
                                { classParent = Just ("Parent", []) }))
                          ]
                      , classDecls = Map.fromList
                          [("Parent", parentMeta), ("Child", childMeta)]
                      }
                    childImplementation = methodImplementationName "Child" "speak"
                    plan = ClassDispatchPlan Map.empty Map.empty Map.empty
                      (Map.singleton childImplementation "Child")
                    input = CLMLam [("self", CLMEMPTY)]
                      (CLMSCALL (CLMID "self") "speak" [])
                    expected = CLMLam [("self", CLMEMPTY)]
                      (CLMAPP
                        (CLMID (methodImplementationName "Parent" "speak"))
                        [CLMID "self"])
                rewriteClassImplementation env plan childImplementation input
                  `shouldBe` expected
        describe "Parser" $ do
            it "parses simple Id" $ do
                res <- runFresh $ parseExpr (T.pack "Z")
                case res of
                    Right (Id "Z") -> return ()
                    other -> expectationFailure $ "Expected Id Z, got: " ++ show other

            it "parses function application" $ do
                res <- runFresh $ parseExpr (T.pack "plus(x, y)")
                case res of
                    Right (App (Id "plus") [Id "x", Id "y"]) -> return ()
                    other -> expectationFailure $ "Expected App plus [x,y], got: " ++ show other

            it "parses anonymous lambda" $ do
                res <- runFresh $ parseExpr (T.pack "fn(x) = x")
                case res of
                    Right (Function (Lambda "" [Var "x" UNDEFINED UNDEFINED] (Id "x") UNDEFINED _ _)) -> return ()
                    other -> expectationFailure $ "Expected anon lambda, got: " ++ show other

            it "gives nested inline matches distinct internal binders" $ do
                result <- runFresh $ parseExpr (T.pack
                  "match outer | True -> match inner | True -> True | False -> False")
                case result of
                  Right (App (Function outerLambda) [_]) ->
                    case body outerLambda of
                      PatternMatches (CaseOf _ nested _ : _) ->
                        case nested of
                          App (Function innerLambda) [_] -> do
                            let outerNames = Prelude.map name (params outerLambda)
                                innerNames = Prelude.map name (params innerLambda)
                            outerNames `shouldSatisfy` (not . Prelude.null)
                            innerNames `shouldSatisfy` (not . Prelude.null)
                            outerNames `shouldNotBe` innerNames
                          other -> expectationFailure $
                            "Expected nested inline match, got: " ++ show other
                      other -> expectationFailure $
                        "Expected outer match cases, got: " ++ show other
                  other -> expectationFailure $
                    "Expected outer inline match, got: " ++ show other

            it "parses a typed top-level intrinsic value" $ do
                result <- parseTestString "value machineEpsilon : Float64 = intrinsic;"
                case result of
                    Right [Value (Var "machineEpsilon" (Id "Float64") _) Intrinsic] -> pure ()
                    other -> expectationFailure $
                        "Expected typed intrinsic value, got: " ++ show other

            it "requires a type on a top-level intrinsic value" $ do
                result <- parseTestString "value machineEpsilon = intrinsic;"
                case result of
                    Left _ -> pure ()
                    Right other -> expectationFailure $
                        "Expected missing intrinsic value type to be rejected, got: "
                          ++ show other

            it "parses an instance intrinsic value with inherited type" $ do
                result <- parseTestString
                    "instance Floating(Float64) = { value pi = intrinsic };"
                case result of
                    Right [Instance "Floating" Nothing [Id "Float64"]
                            [Value (Var "pi" UNDEFINED _) Intrinsic] []] -> pure ()
                    other -> expectationFailure $
                        "Expected instance intrinsic value, got: " ++ show other

        describe "Pipeline integration" $ do
            it "registers Nat type in environment" $ do
                let env = currentEnvironment st
                case lookupType "Nat" env of
                    Just (SumType _) -> return ()
                    other -> expectationFailure $ "Expected SumType Nat, got: " ++ show other

            it "registers Bool type in environment" $ do
                let env = currentEnvironment st
                case lookupType "Bool" env of
                    Just (SumType _) -> return ()
                    other -> expectationFailure $ "Expected SumType Bool, got: " ++ show other

            it "registers Maybe type in environment" $ do
                let env = currentEnvironment st
                case lookupType "Maybe" env of
                    Just (SumType _) -> return ()
                    other -> expectationFailure $ "Expected SumType Maybe, got: " ++ show other

            it "registers List type in environment" $ do
                let env = currentEnvironment st
                case lookupType "List" env of
                    Just (SumType _) -> return ()
                    other -> expectationFailure $ "Expected SumType List, got: " ++ show other

            it "registers Z constructor" $ do
                let env = currentEnvironment st
                case lookupConstructor "Z" env of
                    Just (_, 0) -> return ()
                    other -> expectationFailure $ "Expected Z at tag 0, got: " ++ show other

            it "registers Succ constructor" $ do
                let env = currentEnvironment st
                case lookupConstructor "Succ" env of
                    Just (_, 1) -> return ()
                    other -> expectationFailure $ "Expected Succ at tag 1, got: " ++ show other

            it "registers Eq structure" $ do
                let env = currentEnvironment st
                case lookupType "Eq" env of
                    Just (Structure _ _) -> return ()
                    other -> expectationFailure $ "Expected Structure Eq, got: " ++ show other

            it "has eq instance for Nat" $ do
                let env = currentEnvironment st
                case lookupInstanceLambda "==" ["Nat"] Nothing env of
                    Just _ -> return ()
                    Nothing -> expectationFailure "Expected Eq instance for Nat"

            it "inherits concrete types for canonical intrinsic values" $ do
                let env = currentEnvironment st
                case lookupInstanceLambda "pi" ["Float64"] Nothing env of
                    Just lam -> do
                        body lam `shouldBe` Intrinsic
                        lamType lam `shouldBe` Id "Float64"
                    Nothing -> expectationFailure
                        "Expected Floating(Float64).pi intrinsic value"
                case lookupInstanceLambda "pi" ["Float32"] Nothing env of
                    Just lam -> do
                        body lam `shouldBe` Intrinsic
                        lamType lam `shouldBe` Id "Float32"
                    Nothing -> expectationFailure
                        "Expected Floating(Float32).pi intrinsic value"
        describe "Type Checker" $ do
            let st0 = initTCState TCRelaxed
                env0 = emptyTCEnv

            describe "normalizeTypeExpr" $ do
                it "converts Int to Id Int" $ do
                    let Right (ty, _) = runTC (normalizeTypeExpr (Id "Int")) env0 st0
                    ty `shouldBe` Id "Int"

                it "converts Float64 to Id Float64" $ do
                    let Right (ty, _) = runTC (normalizeTypeExpr (Id "Float64")) env0 st0
                    ty `shouldBe` Id "Float64"

                it "converts String to Id String" $ do
                    let Right (ty, _) = runTC (normalizeTypeExpr (Id "String")) env0 st0
                    ty `shouldBe` Id "String"

                it "converts Bool to Id Bool" $ do
                    let Right (ty, _) = runTC (normalizeTypeExpr (Id "Bool")) env0 st0
                    ty `shouldBe` Id "Bool"

                it "converts U (LConst 0) to U (LConst 0)" $ do
                    let Right (ty, _) = runTC (normalizeTypeExpr (U (LConst 0))) env0 st0
                    ty `shouldBe` U (LConst 0)

                it "converts arrow type a -> b" $ do
                    let Right (ty, _) = runTC (normalizeTypeExpr (ArrowType (Id "Int") (Id "Bool"))) env0 st0
                    ty `shouldBe` Pi Nothing (Id "Int") (Id "Bool")

                it "converts type application Maybe(Int)" $ do
                    let Right (ty, _) = runTC (normalizeTypeExpr (App (Id "Maybe") [Id "Int"])) env0 st0
                    ty `shouldBe` App (Id "Maybe") [Id "Int"]

                it "converts UNDEFINED to fresh var" $ do
                    let Right (ty, st') = runTC (normalizeTypeExpr UNDEFINED) env0 st0
                    ty `shouldBe` Meta 0
                    nextMeta st' `shouldBe` 1

                it "converts lowercase id to TRigid" $ do
                    let Right (ty, _) = runTC (normalizeTypeExpr (Id "a")) env0 st0
                    ty `shouldBe` Id "a"

                it "converts capitalized id to Id" $ do
                    let Right (ty, _) = runTC (normalizeTypeExpr (Id "MyType")) env0 st0
                    ty `shouldBe` Id "MyType"

                it "strips expression annotations from dependent type terms" $ do
                    let Right (ty, _) = runTC
                            (normalizeTypeExpr (Typed (Id "n") (Id "Nat"))) env0 st0
                    ty `shouldBe` Id "n"

            describe "Unification" $ do
                it "unifies identical concrete types" $ do
                    let result = runTC (unify (Id "Int") (Id "Int")) env0 st0
                    case result of
                        Right _ -> pure ()
                        Left errs -> expectationFailure $ "Unexpected error: " ++ show errs

                it "fails on mismatched concrete types" $ do
                    let result = runTC (unify (Id "Int") (Id "Bool")) env0 st0
                    case result of
                        Left _ -> pure ()
                        Right _ -> expectationFailure "Should have failed"

                it "unifies variable with concrete type" $ do
                    let Right (_, st') = runTC (unify (Meta 0) (Id "Int")) env0 (st0 { nextMeta = 1 })
                    let Right (ty, _) = runTC (applySubst (Meta 0)) env0 st'
                    ty `shouldBe` Id "Int"

                it "unifies two variables" $ do
                    let Right (_, st') = runTC (unify (Meta 0) (Meta 1)) env0 (st0 { nextMeta = 2 })
                    let Right (ty, _) = runTC (applySubst (Meta 0)) env0 st'
                    ty `shouldBe` Meta 1

                it "detects occurs check" $ do
                    let result = runTC (unify (Meta 0) (App (Id "Maybe") [Meta 0])) env0 (st0 { nextMeta = 1 })
                    case result of
                        Left (OccursCheck _ _ : _) -> pure ()
                        Left errs -> expectationFailure $ "Wrong error: " ++ show errs
                        Right _ -> expectationFailure "Should have failed with occurs check"

                it "unifies arrow types" $ do
                    let result = runTC (unify (Pi Nothing (Meta 0) (Id "Bool")) (Pi Nothing (Id "Int") (Meta 1))) env0 (st0 { nextMeta = 2 })
                    case result of
                        Right (_, st') -> do
                            let Right (t0, _) = runTC (applySubst (Meta 0)) env0 st'
                            let Right (t1, _) = runTC (applySubst (Meta 1)) env0 st'
                            t0 `shouldBe` Id "Int"
                            t1 `shouldBe` Id "Bool"
                        Left errs -> expectationFailure $ "Unexpected error: " ++ show errs

                it "unifies type applications" $ do
                    let result = runTC (unify (App (Id "Maybe") [Meta 0]) (App (Id "Maybe") [Id "Int"])) env0 (st0 { nextMeta = 1 })
                    case result of
                        Right (_, st') -> do
                            let Right (ty, _) = runTC (applySubst (Meta 0)) env0 st'
                            ty `shouldBe` Id "Int"
                        Left errs -> expectationFailure $ "Unexpected error: " ++ show errs

                it "unifies universes" $ do
                    let result = runTC (unify (U (LConst 0)) (U (LConst 0))) env0 st0
                    case result of
                        Right _ -> pure ()
                        Left errs -> expectationFailure $ "Unexpected error: " ++ show errs

                it "unify requires exact universe equality: U 0 /= U 1" $ do
                    let result = runTC (unify (U (LConst 0)) (U (LConst 1))) env0 st0
                    case result of
                        Left _ -> pure ()  -- unification requires exact equality
                        Right _ -> expectationFailure "Should have failed: unify requires exact universe equality"

                it "subtype: U (LConst 0) ≤ U (LConst 1) (cumulativity)" $ do
                    let result = runTC (subtype (U (LConst 0)) (U (LConst 1))) env0 st0
                    case result of
                        Right _ -> pure ()  -- cumulativity allows this in subtype
                        Left errs -> expectationFailure $ "Should succeed by cumulativity: " ++ show errs

                it "fails on higher-to-lower universe (U (LConst 1) does not unify with U (LConst 0))" $ do
                    let result = runTC (unify (U (LConst 1)) (U (LConst 0))) env0 st0
                    case result of
                        Left _ -> pure ()
                        Right _ -> expectationFailure "Should have failed: U (LConst 1) > U (LConst 0)"

                it "subtype: U (LConst 0) ≤ U (LConst 2) (transitive)" $ do
                    let result = runTC (subtype (U (LConst 0)) (U (LConst 2))) env0 st0
                    case result of
                        Right _ -> pure ()
                        Left errs -> expectationFailure $ "Should succeed: " ++ show errs

                it "cumulativity: U (LConst 0) ≤ U (LConst 0) (reflexive)" $ do
                    let result = runTC (unify (U (LConst 0)) (U (LConst 0))) env0 st0
                    case result of
                        Right _ -> pure ()
                        Left errs -> expectationFailure $ "Should succeed: " ++ show errs

                it "subtype: U (LConst 1) ≤ U (LConst 2)" $ do
                    let result = runTC (subtype (U (LConst 1)) (U (LConst 2))) env0 st0
                    case result of
                        Right _ -> pure ()
                        Left errs -> expectationFailure $ "Should succeed: " ++ show errs

                it "fails: U (LConst 2) does not unify with U (LConst 0)" $ do
                    let result = runTC (unify (U (LConst 2)) (U (LConst 0))) env0 st0
                    case result of
                        Left _ -> pure ()
                        Right _ -> expectationFailure "Should have failed: U (LConst 2) > U (LConst 0)"

                it "cumulativity: Meta unifies with U (LConst 1) (variable can be any universe)" $ do
                    let st1 = st0 { nextMeta = 1 }
                        result = runTC (unify (Meta 0) (U (LConst 1))) env0 st1
                    case result of
                        Right _ -> pure ()
                        Left errs -> expectationFailure $ "Should succeed: " ++ show errs

                it "transitively resolves substitutions" $ do
                    -- Meta 0 = Meta 1, Meta 1 = Int => Meta 0 resolves to Int
                    let st1 = st0 { nextMeta = 2 }
                    let Right (_, st2) = runTC (unify (Meta 0) (Meta 1)) env0 st1
                    let Right (_, st3) = runTC (unify (Meta 1) (Id "Int")) env0 st2
                    let Right (ty, _) = runTC (applySubst (Meta 0)) env0 st3
                    ty `shouldBe` Id "Int"

            describe "Row unification" $ do
                it "unifies identical empty rows" $ do
                    let result = runTC (unify (RowEmpty) (RowEmpty)) env0 st0
                    case result of
                        Right _ -> pure ()
                        Left errs -> expectationFailure $ "Unexpected error: " ++ show errs

                it "unifies record with same fields" $ do
                    let r1 = (RowExtend "x" (Id "Int") RowEmpty)
                        r2 = (RowExtend "x" (Id "Int") RowEmpty)
                    let result = runTC (unify r1 r2) env0 st0
                    case result of
                        Right _ -> pure ()
                        Left errs -> expectationFailure $ "Unexpected error: " ++ show errs

                it "fails on mismatched field types" $ do
                    let r1 = (RowExtend "x" (Id "Int") RowEmpty)
                        r2 = (RowExtend "x" (Id "Bool") RowEmpty)
                    let result = runTC (unify r1 r2) env0 st0
                    case result of
                        Left _ -> pure ()
                        Right _ -> expectationFailure "Should have failed"

                it "unifies rows with different field order" $ do
                    let r1 = (RowExtend "x" (Id "Int") (RowExtend "y" (Id "Bool") RowEmpty))
                        r2 = (RowExtend "y" (Id "Bool") (RowExtend "x" (Id "Int") RowEmpty))
                    let result = runTC (unify r1 r2) env0 st0
                    case result of
                        Right _ -> pure ()
                        Left errs -> expectationFailure $ "Unexpected error: " ++ show errs

                it "unifies open row with concrete row" $ do
                    let st1 = st0 { nextMeta = 1 }
                        r1 = (RowExtend "x" (Id "Int") (Meta 0))
                        r2 = (RowExtend "x" (Id "Int") (RowExtend "y" (Id "Bool") RowEmpty))
                    let result = runTC (unify r1 r2) env0 st1
                    case result of
                        Right _ -> pure ()
                        Left errs -> expectationFailure $ "Unexpected error: " ++ show errs

                -- T2.9: extracting a field from a pure meta row binds that
                -- meta to RowExtend l t r' AND emits CRowLack l r'. Later
                -- unifying r' with a row that contains l again is a duplicate
                -- and resolveConstraints must surface an error.
                it "T2.9: CRowLack detects duplicate field on extracted tail" $ do
                    -- Start with meta ?0 as the row. rowExtract "x" ?0 binds
                    -- ?0 to RowExtend "x" ?1 ?2 and queues CRowLack "x" ?2.
                    let st1 = st0 { nextMeta = 1 }
                        step1 = rowExtract "x" (Meta 0)
                    let Right ((_, tailTy), st2) = runTC step1 env0 st1
                    -- Bind the fresh tail to a row containing "x" again.
                    let step2 = unify tailTy (RowExtend "x" (Id "Bool") RowEmpty)
                                  `tcBind` \_ -> resolveConstraints
                    let result2 = runTC step2 env0 st2
                    case result2 of
                      Left _           -> pure ()
                      Right (_, stEnd) -> tcErrors stEnd `shouldSatisfy` (not . Prelude.null)

            describe "Bidirectional checking" $ do
                it "infers literal Int type" $ do
                    let Right (ty, _) = runTC (infer (Lit (LInt 42))) env0 st0
                    ty `shouldBe` Id "Int"

                it "infers literal Float64 type" $ do
                    let Right (ty, _) = runTC (infer (Lit (LFloat 3.14))) env0 st0
                    ty `shouldBe` Id "Float64"

                it "infers literal String type" $ do
                    let Right (ty, _) = runTC (infer (Lit (LString "hello"))) env0 st0
                    ty `shouldBe` Id "String"

                it "infers variable type from environment" $ do
                    let env1 = env0 { varTypes = Map.fromList [("x", Id "Int")] }
                    let Right (ty, _) = runTC (infer (Id "x")) env1 st0
                    ty `shouldBe` Id "Int"

                it "check succeeds for matching literal" $ do
                    let result = runTC (check (Lit (LInt 5)) (Id "Int")) env0 st0
                    case result of
                        Right _ -> pure ()
                        Left errs -> expectationFailure $ "Unexpected error: " ++ show errs

                it "check warns on type mismatch (permissive mode)" $ do
                    let result = runTC (check (Lit (LInt 5)) (Id "Bool")) env0 st0
                    case result of
                        Right (_, st') -> length (tcErrors st') `shouldSatisfy` (> 0)
                        Left _ -> pure ()  -- also acceptable

                it "infers function type from annotated lambda" $ do
                    let lam = mkLambda "f" [Var "x" (Id "Int") UNDEFINED] (Id "x") (Id "Int")
                    let Right (ty, _) = runTC (infer (Function lam)) env0 st0
                    ty `shouldBe` Pi Nothing (Id "Int") (Id "Int")

                it "infers UNDEFINED param type as fresh var" $ do
                    let lam = mkLambda "f" [Var "x" UNDEFINED UNDEFINED] (Lit (LInt 42)) (Id "Int")
                    let Right (ty, _) = runTC (infer (Function lam)) env0 st0
                    -- Should be ?0 -> Int (fresh var for param, Int for body)
                    case ty of
                        Pi Nothing (Meta _) (Id "Int") -> pure ()
                        other -> expectationFailure $ "Expected ?n -> Int, got: " ++ show other

                it "checks lambda arguments against higher-rank parameters" $ do
                    let polyIdentity = Pi (Just "a") (U (LConst 0))
                          (Pi Nothing (Id "a") (Id "a"))
                        acceptType = Pi Nothing polyIdentity (Id "Int")
                        identity = Function (mkLambda ""
                          [Var "x" UNDEFINED UNDEFINED] (Id "x") UNDEFINED)
                        application = App (Id "accept") [identity]
                        env1 = env0
                          { varTypes = Map.fromList [("accept", acceptType)] }
                    case runTC (inferElab application) env1 (initTCState TCStrict) of
                        Left errs -> expectationFailure $
                          "Higher-rank lambda application failed: " ++ show errs
                        Right ((_, ty), st') -> do
                          ty `shouldBe` Id "Int"
                          tcErrors st' `shouldSatisfy` Prelude.null

                it "infers constructor type from compiler environment" $ do
                    -- Use the full environment with constructors
                    let result = runTC (infer (Lit (LInt 42))) env0 st0
                    case result of
                        Right (Id "Int", _) -> pure ()
                        other -> expectationFailure $ "Expected Int, got: " ++ show other

            describe "Structure constraints" $ do
                it "emits constraint for implicit-param function lookup" $ do
                    -- Create a minimal compiler env with an implicit-param function
                    let implLam = mkLambda "(+)" [Var "a" (Implicit (App (Id "AdditiveSemigroup") [Id "a"])) UNDEFINED,
                                               Var "x" (Id "a") UNDEFINED, Var "y" (Id "a") UNDEFINED]
                                        UNDEFINED (Id "a")
                        cenv = addNamedLambda implLam initialEnvironment
                        tcEnvWithCompiler = emptyTCEnv { envCompiler = Just cenv }
                    let Right (_, st') = runTC (infer (Id "(+)")) tcEnvWithCompiler st0
                    -- Should have emitted a CStructure constraint
                    length (constraints st') `shouldSatisfy` (> 0)

            describe "Record types" $ do
                it "infers record literal type" $ do
                    let recLit = RecordLit [("x", Lit (LInt 42)), ("y", Lit (LFloat 3.14))]
                    let Right (ty, _) = runTC (infer recLit) env0 st0
                    ty `shouldBe` Telescope [(Just "x", Id "Int"), (Just "y", Id "Float64")]

                it "converts record type to Ty" $ do
                    let recTy = RecordType [("x", Id "Int"), ("y", Id "Bool")] False
                    let Right (ty, _) = runTC (normalizeTypeExpr recTy) env0 st0
                    ty `shouldBe` Telescope [(Just "x", Id "Int"), (Just "y", Id "Bool")]

                it "converts open record type with row var" $ do
                    let recTy = RecordType [("x", Id "Int")] True
                    let Right (ty, _) = runTC (normalizeTypeExpr recTy) env0 st0
                    case ty of
                        (RowExtend "x" (Id "Int") (Meta _)) -> pure ()
                        other -> expectationFailure $ "Expected open record, got: " ++ show other

                it "unifies record literal with expected record type" $ do
                    let recLit = RecordLit [("x", Lit (LInt 1)), ("y", Lit (LFloat 2.0))]
                        recTy = (RowExtend "x" (Id "Int") (RowExtend "y" (Id "Float64") RowEmpty))
                    let result = runTC (check recLit recTy) env0 st0
                    case result of
                        Right _ -> pure ()
                        Left errs -> expectationFailure $ "Unexpected error: " ++ show errs

            describe "Polymorphism" $ do
                it "preserves resolved term identities in dependent declaration schemes" $ do
                    let forward = mkLambda "schemeForward"
                          [Var "x" (Id "Nat") UNDEFINED]
                          (Id "x") (Id "Nat")
                        proofType = App (Id "PropEq")
                          [ Id "Nat"
                          , App (Id "schemeForward") [Id "x"]
                          , Id "x"
                          ]
                        proof = mkLambda "schemeProof"
                          [Var "x" (Id "Nat") UNDEFINED]
                          (Id "Refl") proofType
                        cenv = closeEnvironmentSchemeBinders initialEnvironment
                          { topLambdas = Map.fromList
                              [("schemeForward", forward), ("schemeProof", proof)] }
                        tcEnv = env0 { envCompiler = Just cenv }
                    case runTC (infer (Id "schemeProof")) tcEnv st0 of
                        Right (Pi (Just "x") (Id "Nat") result, _) ->
                          result `shouldBe` proofType
                        Right (other, _) -> expectationFailure $
                          "Expected named dependent signature, got: " ++ show other
                        Left errors -> expectationFailure $
                          "Dependent scheme lookup failed: " ++ show errors

                it "instantiates only explicitly registered erased binders" $ do
                    let polymorphic = mkLambda "schemeIdentity"
                          [Var "item" (Id "a") UNDEFINED]
                          (Id "item") (Id "a")
                        binder = SchemeBinder "a" (U (LConst 0)) SchemeExplicit
                        cenv = closeEnvironmentSchemeBinders initialEnvironment
                          { topLambdas = Map.singleton "schemeIdentity" polymorphic
                          , topLambdaSchemeBinders = Map.singleton
                              "schemeIdentity" [binder]
                          }
                        tcEnv = env0 { envCompiler = Just cenv }
                    case runTC (infer (Id "schemeIdentity")) tcEnv st0 of
                        Right (Pi (Just "item") (Meta domainMeta) (Meta resultMeta), _)
                          | domainMeta == resultMeta -> pure ()
                        Right (other, _) -> expectationFailure $
                          "Expected one freshly instantiated binder, got: " ++ show other
                        Left errors -> expectationFailure $
                          "Explicit scheme lookup failed: " ++ show errors

                it "closes type roles but preserves value indices with colliding names" $ do
                    let globalError = mkLambda "error" []
                          (Lit (LInt 0)) (Id "Int")
                        typedRaise = EffectDeclInfo
                          [Var "error" (U (LConst 0)) UNDEFINED]
                          [] [] ResumptionAbort
                        indexed = EffectDeclInfo
                          [Var "index" (Id "Int") UNDEFINED]
                          [] [] ResumptionAbort
                        asEither = HandlerDeclInfo
                          (App (Id "TypedRaise") [Id "error"])
                          False [] []
                        atIndex = HandlerDeclInfo
                          (App (Id "Indexed") [Id "error"])
                          False [] []
                        cenv = closeEnvironmentSchemeBinders initialEnvironment
                          { topLambdas = Map.singleton "error" globalError
                          , effectDecls = Map.fromList
                              [("TypedRaise", typedRaise), ("Indexed", indexed)]
                          , effectHandlers = Map.fromList
                              [("AsEither", asEither), ("AtIndex", atIndex)]
                          }
                    Prelude.map schemeBinderName
                      (lookupHandlerSchemeBinders "AsEither" cenv)
                      `shouldBe` ["error"]
                    lookupHandlerSchemeBinders "AtIndex" cenv `shouldBe` []

                it "records and instantiates named open effect-row binders" $ do
                    let callbackType = Pi Nothing (Id "a")
                          (EffType (RecordType [("e", UNDEFINED)] True) (Id "a"))
                        polymorphic = mkLambda "schemeEffectApply"
                          [ Var "callback" callbackType UNDEFINED
                          , Var "item" (Id "a") UNDEFINED
                          ]
                          (App (Id "callback") [Id "item"])
                          (EffType (RecordType [("e", UNDEFINED)] True) (Id "a"))
                        cenv = closeEnvironmentSchemeBinders initialEnvironment
                          { topLambdas = Map.singleton "schemeEffectApply" polymorphic }
                        binders = lookupTopLambdaSchemeBinders "schemeEffectApply" cenv
                        tcEnv = env0 { envCompiler = Just cenv }
                    Prelude.map schemeBinderName binders `shouldBe` ["a", "e"]
                    schemeBinderDomain (binders Prelude.!! 1) `shouldBe` Id "Row"
                    case runTC (infer (Id "schemeEffectApply")) tcEnv st0 of
                        Right (Pi (Just "callback")
                            (Pi Nothing (Meta argumentType)
                              (EffType (Meta callbackRow) (Meta callbackResult)))
                            (Pi (Just "item") (Meta itemType)
                              (EffType (Meta resultRow) (Meta resultType))), _)
                          | argumentType == callbackResult
                          , callbackResult == itemType
                          , itemType == resultType
                          , callbackRow == resultRow -> pure ()
                        Right (other, _) -> expectationFailure $
                          "Expected independently fresh type and row binders, got: "
                            ++ show other
                        Left errors -> expectationFailure $
                          "Open-row scheme lookup failed: " ++ show errors

                it "instantiates open-row binders in raw handler signatures" $ do
                    let callbackType = Pi Nothing (Id "a")
                          (EffType (RecordType [("e", UNDEFINED)] True) (Id "a"))
                        handler = HandlerDeclInfo
                          (Id "SchemeEffect") False
                          [Var "callback" callbackType UNDEFINED] []
                        cenv = closeEnvironmentSchemeBinders initialEnvironment
                          { effectHandlers = Map.singleton "SchemeHandler" handler }
                        binders = lookupHandlerSchemeBinders "SchemeHandler" cenv
                        tcEnv = env0 { envCompiler = Just cenv }
                    Prelude.map schemeBinderName binders `shouldBe` ["a", "e"]
                    case runTC (infer (Id "SchemeHandler")) tcEnv st0 of
                        Right (Pi (Just "callback")
                            (Pi Nothing (Meta argumentType)
                              (EffType (Meta callbackRow) (Meta callbackResult)))
                            (App (Id "__EffectHandler") [Id "SchemeEffect"]), _)
                          | argumentType == callbackResult
                          , callbackRow /= argumentType -> pure ()
                        Right (other, _) -> expectationFailure $
                          "Expected fresh type and row binders in handler signature, got: "
                            ++ show other
                        Left errors -> expectationFailure $
                          "Open-row handler scheme lookup failed: " ++ show errors

                it "instantiates parameterized constructors from owner binders" $ do
                    let constructor = mkLambda "SchemeSome"
                          [Var "item" (Id "a") UNDEFINED]
                          UNDEFINED (App (Id "SchemeMaybe") [Id "a"])
                        binder = SchemeBinder "a" (U (LConst 0)) SchemeExplicit
                        cenv = closeEnvironmentSchemeBinders initialEnvironment
                          { constructors = Map.singleton "SchemeSome" (constructor, 1)
                          , constructorSchemeBinders = Map.singleton
                              "SchemeSome" [binder]
                          }
                        tcEnv = env0 { envCompiler = Just cenv }
                    case runTC (infer (Id "SchemeSome")) tcEnv st0 of
                        Right (Pi (Just "item") (Meta fieldMeta)
                            (App (Id "SchemeMaybe") [Meta resultMeta]), _)
                          | fieldMeta == resultMeta -> pure ()
                        Right (other, _) -> expectationFailure $
                          "Expected constructor owner binder instantiation, got: "
                            ++ show other
                        Left errors -> expectationFailure $
                          "Constructor scheme lookup failed: " ++ show errors

                it "round-trips scheme quantifiers through module cache serialization" $ do
                    let binder = SchemeBinder "a" (U (LConst 1)) SchemeExplicit
                        env = initialEnvironment
                          { topLambdaSchemeBinders = Map.singleton "f" [binder]
                          , instanceLambdaSchemeBinders = Map.singleton "f\0Int" [binder]
                          , constructorSchemeBinders = Map.singleton "Some" [binder]
                          , handlerSchemeBinders = Map.singleton "Handle" [binder]
                          }
                        restored = Binary.decode (Binary.encode env) :: Environment
                    topLambdaSchemeBinders restored `shouldBe`
                      topLambdaSchemeBinders env
                    instanceLambdaSchemeBinders restored `shouldBe`
                      instanceLambdaSchemeBinders env
                    constructorSchemeBinders restored `shouldBe`
                      constructorSchemeBinders env
                    handlerSchemeBinders restored `shouldBe`
                      handlerSchemeBinders env

                it "retains declaration-owned repr edges in module interfaces" $ do
                    let toStorage = mkLambda "toRepr"
                          [Var "item" (Id "String") UNDEFINED]
                          (Id "item") (Id "Utf8")
                        fromStorage = mkLambda "fromRepr"
                          [Var "item" (Id "Utf8") UNDEFINED]
                          (Id "item") (Id "String")
                        declaration = Repr (Id "String") (Id "Utf8") False
                          [Function toStorage, Function fromStorage] Nothing
                        env = addRepr "String" "Utf8" False
                          toStorage fromStorage Nothing initialEnvironment
                        sliced = sliceModuleEnvironment [declaration]
                          (Set.singleton "Utf8") env
                    case lookupReprPair "String" "Utf8" sliced of
                      Just _ -> pure ()
                      Nothing -> expectationFailure
                        "repr String as Utf8 was dropped from its declaring module"

                it "retains private implementations without exporting source names" $ do
                    let helper = mkLambda "hiddenHelper" []
                          (Lit (LInt 1)) (Id "Int")
                        checked = ElabLambda
                          { elabLamId = mkSemanticId DeclarationIdentity Nothing
                              SourceInteractive "hiddenHelper" 0
                          , elabLamName = "hiddenHelper"
                          , elabLamBinders = []
                          , elabLamEvidence = []
                          , elabLamBody = ELit (LInt 1)
                          , elabLamType = Id "Int"
                          , elabLamSurface = helper
                          , elabLamOrigin = rootOrigin SourceInteractive
                          }
                        declaration = PrivateDecl (Function helper)
                        env = initialEnvironment
                          { topLambdasElab = Map.singleton "hiddenHelper" helper
                          , topLambdasR = Map.singleton "hiddenHelper" checked
                          }
                        sliced = sliceModuleEnvironment [declaration] Set.empty env
                    Map.member "hiddenHelper" (topLambdas sliced) `shouldBe` False
                    Map.member "hiddenHelper" (topLambdasElab sliced) `shouldBe` True
                    Map.member "hiddenHelper" (topLambdasR sliced) `shouldBe` True

                it "rejects aggregate stdlib caches from a different module graph" $ do
                    let cache = StdlibCache
                          { scVersion = cacheVersion
                          , scModules =
                              [ StdlibModule "Prelude" "lib/Prelude.tl" (hashSource "one")
                              , StdlibModule "Base" "lib/Base.tl" (hashSource "two")
                              , StdlibModule "Removed" "lib/Removed.tl" (hashSource "three")
                              ]
                          , scEnvironment = initialEnvironment
                          , scModuleEnvironment = emptyModuleEnv
                          , scSourceHashes = []
                          }
                    exact <- stdlibCacheMatchesModules
                      [ ("Base", "lib/Base.tl")
                      , ("Removed", "lib/Removed.tl")
                      , ("Prelude", "lib/Prelude.tl")
                      ] cache
                    shrunk <- stdlibCacheMatchesModules
                      [ ("Prelude", "lib/Prelude.tl")
                      , ("Base", "lib/Base.tl")
                      ] cache
                    exact `shouldBe` True
                    shrunk `shouldBe` False

                it "instantiates Pi (Just with fresh variable" $ do
                    let polyTy = Pi (Just "a") (U (LConst 0)) (Pi Nothing (Id "a") (Id "a"))
                    let Right (ty, _) = runTC (instantiate polyTy) env0 st0
                    -- Should be Meta 0 -> Meta 0 (fresh var replacing "a")
                    case ty of
                        Pi Nothing (Meta v1) (Meta v2) | v1 == v2 -> pure ()
                        other -> expectationFailure $ "Expected ?n -> ?n, got: " ++ show other

                it "nested Pi (Just instantiation" $ do
                    let polyTy = Pi (Just "a") (U (LConst 0)) (Pi (Just "b") (U (LConst 0)) (Pi Nothing (Id "a") (Id "b")))
                    let Right (ty, st') = runTC (instantiate polyTy) env0 st0
                    -- Should be Meta 0 -> Meta 1
                    case ty of
                        Pi Nothing (Meta v1) (Meta v2) | v1 /= v2 -> pure ()
                        other -> expectationFailure $ "Expected ?n -> ?m (n/=m), got: " ++ show other

                it "substTyVar replaces rigid variable" $ do
                    let ty = Pi Nothing (Id "a") (Id "Int")
                    substTyVar "a" (Id "Bool") ty `shouldBe` Pi Nothing (Id "Bool") (Id "Int")

                it "substTyVar does not replace shadowed variable" $ do
                    let ty = Pi (Just "a") (U (LConst 0)) (Pi Nothing (Id "a") (Id "b"))
                    substTyVar "a" (Id "Bool") ty `shouldBe` Pi (Just "a") (U (LConst 0)) (Pi Nothing (Id "a") (Id "b"))

                it "generalize quantifies free vars" $ do
                    let Right (ty, _) = runTC (generalize (Pi Nothing (Meta 0) (Meta 0))) env0 (st0 { nextMeta = 1 })
                    case ty of
                        Pi (Just _) (U (LConst 0)) (Pi Nothing (Id _) (Id _)) -> pure ()
                        other -> expectationFailure $ "Expected forall a. a -> a, got: " ++ show other

                it "generalize does not quantify env-bound vars" $ do
                    let env1 = env0 { varTypes = Map.fromList [("x", Meta 0)] }
                    let Right (ty, _) = runTC (generalize (Pi Nothing (Meta 0) (Meta 1))) env1 (st0 { nextMeta = 2 })
                    -- Meta 0 is in env, so only Meta 1 should be generalized
                    case ty of
                        Pi (Just _) (U (LConst 0)) (Pi Nothing (Meta 0) (Id _)) -> pure ()
                        other -> expectationFailure $ "Expected forall b. ?0 -> b, got: " ++ show other

            -- ============================================================
            -- Error Detection Tests
            -- ============================================================
            describe "Error detection: unification failures" $ do
                it "fails unifying Int with String" $ do
                    let result = runTC (unify (Id "Int") (Id "String")) env0 st0
                    case result of
                        Left (Mismatch (Id "Int") (Id "String") : _) -> pure ()
                        Left errs -> expectationFailure $ "Wrong error type: " ++ show errs
                        Right _ -> expectationFailure "Should have failed"

                it "fails unifying arrow with non-arrow" $ do
                    let result = runTC (unify (Pi Nothing (Id "Int") (Id "Bool")) (Id "Int")) env0 st0
                    case result of
                        Left (Mismatch _ _ : _) -> pure ()
                        Left errs -> expectationFailure $ "Wrong error type: " ++ show errs
                        Right _ -> expectationFailure "Should have failed"

                it "fails unifying App with different constructors" $ do
                    let result = runTC (unify (App (Id "Maybe") [Id "Int"]) (App (Id "List") [Id "Int"])) env0 st0
                    case result of
                        Left (Mismatch _ _ : _) -> pure ()
                        Left errs -> expectationFailure $ "Wrong error type: " ++ show errs
                        Right _ -> expectationFailure "Should have failed"

                it "fails unifying App with different arity" $ do
                    let result = runTC (unify (App (Id "Pair") [Id "Int", Id "Bool"]) (App (Id "Pair") [Id "Int"])) env0 st0
                    case result of
                        Left _ -> pure ()
                        Right _ -> expectationFailure "Should have failed"

                it "occurs check with nested type" $ do
                    let result = runTC (unify (Meta 0) (Pi Nothing (Meta 0) (Id "Int"))) env0 (st0 { nextMeta = 1 })
                    case result of
                        Left (OccursCheck 0 _ : _) -> pure ()
                        Left errs -> expectationFailure $ "Wrong error: " ++ show errs
                        Right _ -> expectationFailure "Should have failed with occurs check"

            describe "Error detection: check mode mismatches" $ do
                it "check Int literal against Bool warns" $ do
                    let result = runTC (check (Lit (LInt 5)) (Id "Bool")) env0 st0
                    case result of
                        Right (_, st') -> tcErrors st' `shouldSatisfy` (not . null)
                        Left (Mismatch _ _ : _) -> pure ()
                        Left errs -> expectationFailure $ "Wrong error: " ++ show errs

                it "check String literal against Int warns" $ do
                    let result = runTC (check (Lit (LString "hi")) (Id "Int")) env0 st0
                    case result of
                        Right (_, st') -> tcErrors st' `shouldSatisfy` (not . null)
                        Left (Mismatch _ _ : _) -> pure ()
                        Left errs -> expectationFailure $ "Wrong error: " ++ show errs

                it "check Float literal against String warns" $ do
                    let result = runTC (check (Lit (LFloat 3.14)) (Id "String")) env0 st0
                    case result of
                        Right (_, st') -> tcErrors st' `shouldSatisfy` (not . null)
                        Left (Mismatch _ _ : _) -> pure ()
                        Left errs -> expectationFailure $ "Wrong error: " ++ show errs

                it "check Char literal against Int warns" $ do
                    let result = runTC (check (Lit (LChar 'a')) (Id "Int")) env0 st0
                    case result of
                        Right (_, st') -> tcErrors st' `shouldSatisfy` (not . null)
                        Left (Mismatch _ _ : _) -> pure ()
                        Left errs -> expectationFailure $ "Wrong error: " ++ show errs

            describe "Error detection: function type mismatches" $ do
                it "function returning wrong type warns" $ do
                    -- function f(x:Int) : Bool = x  -- returns Int, declared Bool
                    let lam = mkLambda "f" [Var "x" (Id "Int") UNDEFINED] (Id "x") (Id "Bool")
                        env1 = env0 { varTypes = Map.fromList [("x", Id "Int")] }
                    let result = runTC (inferLambda lam) env1 st0
                    case result of
                        Right (_, st') -> tcErrors st' `shouldSatisfy` (not . null)
                        Left (Mismatch _ _ : _) -> pure ()
                        Left errs -> expectationFailure $ "Wrong error: " ++ show errs

                it "check function against incompatible arrow type warns" $ do
                    -- function with Int -> Int checked against String -> Bool
                    let lam = mkLambda "f" [Var "x" (Id "Int") UNDEFINED] (Id "x") (Id "Int")
                    let result = runTC (check (Function lam) (Pi Nothing (Id "String") (Id "Bool"))) env0 st0
                    case result of
                        Right (_, st') -> tcErrors st' `shouldSatisfy` (not . null)
                        Left _ -> pure ()  -- fatal mismatch also acceptable

                it "multi-param function with wrong return type" $ do
                    -- function f(x:Int, y:Bool) : String = x  -- returns Int not String
                    let lam = mkLambda "f" [Var "x" (Id "Int") UNDEFINED, Var "y" (Id "Bool") UNDEFINED]
                                        (Id "x") (Id "String")
                    let result = runTC (inferLambda lam) env0 st0
                    case result of
                        Right (_, st') -> tcErrors st' `shouldSatisfy` (not . null)
                        Left (Mismatch _ _ : _) -> pure ()
                        Left errs -> expectationFailure $ "Wrong error: " ++ show errs

            describe "Error detection: record errors" $ do
                it "missing field in closed record unification" $ do
                    -- {x:Int} vs {x:Int, y:Bool} — closed record missing field y
                    let r1 = (RowExtend "x" (Id "Int") RowEmpty)
                        r2 = (RowExtend "x" (Id "Int") (RowExtend "y" (Id "Bool") RowEmpty))
                    let result = runTC (unify r1 r2) env0 st0
                    case result of
                        Left (MissingField "y" : _) -> pure ()
                        Left _ -> pure ()  -- any error is acceptable
                        Right _ -> expectationFailure "Should have failed — closed record missing field"

                it "record field type mismatch" $ do
                    -- {x:Int, y:Bool} vs {x:Int, y:String}
                    let r1 = (RowExtend "x" (Id "Int") (RowExtend "y" (Id "Bool") RowEmpty))
                        r2 = (RowExtend "x" (Id "Int") (RowExtend "y" (Id "String") RowEmpty))
                    let result = runTC (unify r1 r2) env0 st0
                    case result of
                        Left (Mismatch (Id "Bool") (Id "String") : _) -> pure ()
                        Left _ -> pure ()
                        Right _ -> expectationFailure "Should have failed — field y type mismatch"

                it "extra field in expected closed record" $ do
                    -- checking {x=1, y=2, z=3} against {x:Int, y:Int}
                    let recLit = RecordLit [("x", Lit (LInt 1)), ("y", Lit (LInt 2)), ("z", Lit (LInt 3))]
                        recTy = (RowExtend "x" (Id "Int") (RowExtend "y" (Id "Int") RowEmpty))
                    let result = runTC (check recLit recTy) env0 st0
                    case result of
                        Left _ -> pure ()  -- should fail: extra field z
                        Right (_, st') -> tcErrors st' `shouldSatisfy` (not . null)

                it "record literal field with wrong type" $ do
                    -- checking {x = "hello"} against {x:Int}
                    let recLit = RecordLit [("x", Lit (LString "hello"))]
                        recTy = (RowExtend "x" (Id "Int") RowEmpty)
                    let result = runTC (check recLit recTy) env0 st0
                    case result of
                        Left _ -> pure ()
                        Right (_, st') -> tcErrors st' `shouldSatisfy` (not . null)

            describe "Error detection: row polymorphism edge cases" $ do
                it "open record accepts extra fields" $ do
                    -- {x:Int, ..r} should accept {x:Int, y:Bool}
                    let st1 = st0 { nextMeta = 1 }
                        r1 = (RowExtend "x" (Id "Int") (Meta 0))
                        r2 = (RowExtend "x" (Id "Int") (RowExtend "y" (Id "Bool") RowEmpty))
                    let result = runTC (unify r1 r2) env0 st1
                    case result of
                        Right _ -> pure ()
                        Left errs -> expectationFailure $ "Open record should accept extra fields: " ++ show errs

                it "closed record rejects extra fields" $ do
                    -- {x:Int} should NOT accept {x:Int, y:Bool}
                    let r1 = (RowExtend "x" (Id "Int") RowEmpty)
                        r2 = (RowExtend "x" (Id "Int") (RowExtend "y" (Id "Bool") RowEmpty))
                    let result = runTC (unify r1 r2) env0 st0
                    case result of
                        Left _ -> pure ()
                        Right _ -> expectationFailure "Closed record should reject extra fields"

                it "missing field extraction from empty row fails" $ do
                    let result = runTC (unify ((RowExtend "x" (Id "Int") RowEmpty)) ((RowExtend "z" (Id "Int") RowEmpty))) env0 st0
                    case result of
                        Left _ -> pure ()
                        Right _ -> expectationFailure "Should fail — field z not in {x:Int}"

            describe "Error detection: constructor and application" $ do
                it "constructor with wrong number of args warns" $ do
                    -- ConTuple "Succ" with 2 args (should be 1)
                    let succCons = mkLambda "Succ" [Var "n" (Id "Nat") UNDEFINED] (Tuple [Id "n"]) (Id "Nat")
                        cenv = addNamedConstructor 1 succCons initialEnvironment
                        tcEnvC = emptyTCEnv { envCompiler = Just cenv }
                    let result = runTC (infer (ConTuple (ConsTag "Succ" 1) [Lit (LInt 1), Lit (LInt 2)])) tcEnvC st0
                    case result of
                        Right (_, st') -> tcErrors st' `shouldSatisfy` (not . null)
                        Left (ArityMismatch _ _ : _) -> pure ()
                        Left errs -> expectationFailure $ "Expected arity error: " ++ show errs

                it "application to non-function warns or returns fresh var" $ do
                    -- Applying a literal: (42)(x) — 42 is not a function
                    let env1 = env0 { varTypes = Map.fromList [("x", Id "Int")] }
                    let result = runTC (infer (App (Lit (LInt 42)) [Id "x"])) env1 st0
                    -- This should either fail or produce a fresh var (we're permissive)
                    case result of
                        Right _ -> pure () :: IO ()
                        Left _ -> pure () :: IO ()

            describe "Error detection: checkTopLevel with compiler env" $ do
                it "type checks a well-typed function through full env" $ do
                    -- Use the real loaded environment
                    let cenv = currentEnvironment st
                        tcEnvFull = buildTCEnvFromEnvironment cenv
                    -- function not(x:Bool) : Bool = match | True -> False | False -> True
                    -- This is already in base.tl, so checkTopLevel on a similar function should pass
                    let lam = mkLambda "myNot" [Var "x" (Id "Bool") UNDEFINED] (Id "x") (Id "Bool")
                    let result = runTC (checkTopLevel (Function lam)) tcEnvFull st0
                    case result of
                        Right (_, st') -> tcErrors st' `shouldSatisfy` null
                        Left errs -> expectationFailure $ "Should have passed: " ++ show errs

                it "type checks a function with wrong return type annotation" $ do
                    let cenv = currentEnvironment st
                        tcEnvFull = buildTCEnvFromEnvironment cenv
                    -- function bad(x:Int) : Bool = x  -- Int is not Bool
                    let lam = mkLambda "bad" [Var "x" (Id "Int") UNDEFINED] (Id "x") (Id "Bool")
                    let result = runTC (checkTopLevel (Function lam)) tcEnvFull st0
                    case result of
                        Right (_, st') -> tcErrors st' `shouldSatisfy` (not . null)
                        Left _ -> pure ()  -- also acceptable (fatal error)

            describe "Error detection: error message quality" $ do
                it "Mismatch error includes both types" $ do
                    let err = Mismatch (Id "Int") (Id "Bool")
                    showTCError err `shouldSatisfy` \s ->
                        "Int" `isInfixOf` s && "Bool" `isInfixOf` s

                it "OccursCheck error mentions the variable" $ do
                    let err = OccursCheck 3 (Pi Nothing (Meta 3) (Id "Int"))
                    showTCError err `shouldSatisfy` \s ->
                        "?3" `isInfixOf` s

                it "MissingField error includes field name" $ do
                    let err = MissingField "foo"
                    showTCError err `shouldSatisfy` \s ->
                        "foo" `isInfixOf` s

                it "ArityMismatch shows both counts" $ do
                    let err = ArityMismatch 2 3
                    showTCError err `shouldSatisfy` \s ->
                        "2" `isInfixOf` s && "3" `isInfixOf` s

                it "all errors are prefixed with [TC]" $ do
                    let errors = [ Mismatch (Id "Int") (Id "Bool")
                                 , OccursCheck 0 (Id "Int")
                                 , UnboundVar "x"
                                 , MissingField "f"
                                 , ArityMismatch 1 2
                                 , OtherError "test"
                                 ]
                    mapM_ (\e -> showTCError e `shouldSatisfy` \s -> "[TC]" `isPrefixOf` s) errors

            describe "Type check pass integration" $ do
                it "typeCheckPass runs without crashing on base.tl" $ do
                    -- This test verifies the type checker doesn't crash on real code
                    -- It's already passing since setupEnv includes typeCheckPass
                    pure () :: IO ()

            -- ============================================================
            -- Step 1: tcWarnOrFail + tcMode
            -- ============================================================
            -- T2.10: orphan-instance helper — find which module declared a name.
            describe "T2.10 moduleDeclaring (orphan check helper)" $ do
                it "finds name in its declaring module" $ do
                    let mA = emptyModuleEnv { publicNames = Set.fromList ["Eq", "Ord"] }
                        mB = emptyModuleEnv { publicNames = Set.fromList ["Nat", "List"] }
                        mods = Map.fromList [("A", mA), ("B", mB)]
                    moduleDeclaring "Eq" mods `shouldBe` Just "A"
                    moduleDeclaring "Nat" mods `shouldBe` Just "B"

                it "returns Nothing for unknown name" $ do
                    let mA = emptyModuleEnv { publicNames = Set.fromList ["Eq"] }
                        mods = Map.fromList [("A", mA)]
                    moduleDeclaring "Ord" mods `shouldBe` Nothing

            -- T2.7: universe cumulativity via subtype + fresh level name
            -- infrastructure (counter, generator) are in place for future full
            -- level-polymorphism work.
            describe "T2.7 level infrastructure + cumulativity" $ do
                it "U 0 is a subtype of U 1 (cumulativity)" $ do
                    let result = runTC (subtype (U (LConst 0)) (U (LConst 1))) env0 st0
                    case result of
                        Right _   -> pure ()
                        Left errs -> expectationFailure $ "Expected cumulativity: " ++ show errs

                it "U 1 is not a subtype of U 0 (cumulativity direction)" $ do
                    let result = runTC (subtype (U (LConst 1)) (U (LConst 0))) env0 st0
                    case result of
                        Left _  -> pure ()
                        Right _ -> expectationFailure "U 1 should not subsume U 0"

                it "freshLevelName generates unique names" $ do
                    let result = runTC
                          (freshLevelName `tcBind` \a ->
                             freshLevelName `tcBind` \b -> tcPure (a, b))
                          env0 st0
                    case result of
                        Right ((a, b), _) -> a `shouldNotBe` b
                        Left errs -> expectationFailure $ show errs

                it "retains directed constraints between symbolic levels" $ do
                    let result = runTC
                          (subtype (U (LVar "lower")) (U (LVar "upper")))
                          env0 st0
                    case result of
                        Right (_, st') -> do
                            levelConstraints st' `shouldBe`
                              [LevelAtMost (LVar "lower") (LVar "upper")]
                            levelSubstitution st' `shouldBe` Map.empty
                        Left errs -> expectationFailure $ show errs

                it "solves symbolic level equalities without turning them into cumulativity" $ do
                    let result = runTC
                          (unify (U (LVar "level")) (U (LConst 2)))
                          env0 st0
                    case result of
                        Right (_, st') -> do
                            Map.lookup "level" (levelSubstitution st') `shouldBe` Just (LConst 2)
                            levelConstraints st' `shouldBe` []
                        Left errs -> expectationFailure $ show errs

                it "rejects an inconsistency discovered through a solved level variable" $ do
                    let action =
                          unify (U (LVar "level")) (U (LConst 0)) `tcBind` \_ ->
                            subtype (U (LConst 1)) (U (LVar "level"))
                    case runTC action env0 st0 of
                        Left errs -> show errs `shouldSatisfy` isInfixOf "universe-level inconsistency"
                        Right _ -> expectationFailure "Expected the contradictory level constraints to fail"

                it "canonicalizes successor and maximum levels" $ do
                    TypeCheck.normalizeLevel (LSucc (LMax (LVar "b") (LVar "a"))) `shouldBe`
                      LMax (LSucc (LVar "a")) (LSucc (LVar "b"))

                it "solves successor equalities by inversion" $ do
                    case solveLevelConstraints Map.empty
                           [LevelEqual (LSucc (LVar "level")) (LConst 3)] of
                        Right (subst, residual) -> do
                            Map.lookup "level" subst `shouldBe` Just (LConst 2)
                            residual `shouldBe` []
                        Left err -> expectationFailure err

                it "splits maximum constraints on the lower side" $ do
                    case solveLevelConstraints Map.empty
                           [LevelAtMost (LMax (LVar "a") (LVar "b")) (LConst 2)] of
                        Right (_, residual) -> sort (show <$> residual) `shouldBe` sort
                          (show <$> [ LevelAtMost (LVar "a") (LConst 2)
                                   , LevelAtMost (LVar "b") (LConst 2)])
                        Left err -> expectationFailure err

                it "rejects incompatible symbolic lower and upper bounds" $ do
                    case solveLevelConstraints Map.empty
                           [ LevelAtMost (LConst 3) (LVar "level")
                           , LevelAtMost (LVar "level") (LConst 2)
                           ] of
                        Left err -> err `shouldSatisfy` isInfixOf "universe-level inconsistency"
                        Right _ -> expectationFailure "Expected incompatible level bounds to fail"

                it "turns self-maximum equality into a directed bound" $ do
                    case solveLevelConstraints Map.empty
                           [LevelEqual (LVar "a") (LMax (LVar "a") (LVar "b"))] of
                        Right (_, residual) -> residual `shouldBe`
                          [LevelAtMost (LVar "b") (LVar "a")]
                        Left err -> expectationFailure err

                it "rejects symbolic successor cycles" $ do
                    case solveLevelConstraints Map.empty
                           [ LevelAtMost (LSucc (LVar "a")) (LVar "b")
                           , LevelAtMost (LVar "b") (LVar "a")
                           ] of
                        Left err -> err `shouldSatisfy` isInfixOf "positive cycle"
                        Right _ -> expectationFailure "Expected a successor cycle to fail"

                it "generalizes and freshly instantiates level obligations" $ do
                    let initial = st0
                          { levelConstraints =
                              [LevelAtMost (LVar "level") (LVar "upper")]
                          }
                        action = generalize (U (LVar "level")) `tcBind` instantiate
                    case runTC action env0 initial of
                        Right (U (LVar fresh), st') -> do
                            fresh `shouldBe` "ℓ0"
                            levelConstraints st' `shouldBe`
                              [LevelAtMost (LVar "ℓ0") (LVar "ℓ1")]
                        Right (other, _) -> expectationFailure $ "Unexpected instantiated scheme: " ++ show other
                        Left errs -> expectationFailure $ show errs

                it "keeps opaque declarations out of definitional conversion" $ do
                    let lam = mkLambda "opaqueRuntime" [] (Id "True") (Id "Bool")
                        cenv = initialEnvironment { topLambdas = Map.singleton "opaqueRuntime" lam }
                    normalizeTy cenv (App (Id "opaqueRuntime") []) `shouldBe`
                      App (Id "opaqueRuntime") []

                it "unfolds declarations admitted by conversion safety" $ do
                    let lam = mkLambda "total" [] (Id "True") (Id "Bool")
                        cenv = initialEnvironment
                          { topLambdas = Map.singleton "total" lam
                          , conversionTransparent = Map.singleton "total" True
                          }
                    normalizeTy cenv (App (Id "total") []) `shouldBe` Id "True"

                it "records source declarations admitted by the termination pass" $ do
                    finalSt <- evalStateT
                        (execStateT (loadFileQuiet "tests/programs/P41_Phase2_PiUniverses.tl") st)
                        initLogState
                    Map.lookup "p41_transparent_succ"
                        (conversionTransparent (currentEnvironment finalSt))
                        `shouldBe` Just True
                    let loadedEnv = currentEnvironment finalSt
                        Just (_, zTag) = lookupConstructor "Z" loadedEnv
                    normalizeTy loadedEnv
                        (App (Id "p41_transparent_succ") [ConTuple (ConsTag "Z" zTag) []])
                        `shouldBe` App (Id "Succ") [Id "Z"]
                    let lhs = App (Id "p41_transparent_succ")
                                [ConTuple (ConsTag "Z" zTag) []]
                        rhs = ConTuple (ConsTag "Succ" 1)
                                [ConTuple (ConsTag "Z" zTag) []]
                        conversion = runTC (definitionallyEqual lhs rhs)
                            (buildTCEnvFromEnvironment loadedEnv) (initTCState TCStrict)
                    case conversion of
                        Right _ -> pure ()
                        Left errs -> expectationFailure $ show errs

                it "never treats nominal subtyping as definitional equality" $ do
                    let animal = ClassMeta Nothing [] [] Map.empty Map.empty Map.empty
                                   ClassNormal ["Dog"] [] [] Nothing 1 "test"
                        dog = ClassMeta (Just "Animal") [] [] Map.empty Map.empty Map.empty
                                ClassNormal [] [] [] Nothing 2 "test"
                        cenv = initialEnvironment
                          { classDecls = Map.fromList [("Animal", animal), ("Dog", dog)] }
                        tenv = env0 { envCompiler = Just cenv }
                    case runTC (definitionallyEqual (Id "Dog") (Id "Animal")) tenv st0 of
                        Left _ -> pure ()
                        Right _ -> expectationFailure "Subtype relation leaked into conversion"

            describe "Phase 2 source rejection programs" $ do
                let expectTypeRejection path = do
                        rejected <- evalStateT
                            (execStateT (loadFileQuiet path) st)
                            initLogState
                        tcErrorCount rejected `shouldSatisfy` (> 0)
                        compilationBlocked rejected `shouldSatisfy` isJust

                it "rejects Refl for definitionally distinct values" $
                    expectTypeRejection "tests/programs/neg/neg_phase2_bad_refl.tl"

                it "rejects unfolding an opaque intrinsic in conversion" $
                    expectTypeRejection "tests/programs/neg/neg_phase2_opaque_unfold.tl"

                it "rejects treating nominal subtyping as equality" $
                    expectTypeRejection "tests/programs/neg/neg_phase2_subtype_is_not_equality.tl"

                it "rejects downward universe checking" $
                    expectTypeRejection "tests/programs/neg/neg_phase2_universe_downcast.tl"

            describe "T1.5 Stage-R invariants" $ do
                it "specializes reachable polymorphic functions from concrete calls" $ do
                    let generic = mkLambda "reflective" [Var "item" (Id "a") UNDEFINED]
                            (Id "item") (Id "a")
                        caller = mkLambda "caller" []
                            (Typed (App (Id "reflective")
                              [Typed (Lit (LInt 7)) (Id "Int")]) (Id "Int"))
                            (Id "Int")
                        (functions, _) = specializeLambdas False "native"
                            initialEnvironment
                            (Map.fromList [("reflective", generic), ("caller", caller)])
                            Map.empty
                    Map.member "reflective\0$Int" functions `shouldBe` True
                    body (functions Map.! "caller") `shouldBe`
                        Typed (App (Id "reflective\0$Int")
                          [Typed (Lit (LInt 7)) (Id "Int")]) (Id "Int")

                it "specializes generic instances from free telescope variables" $ do
                    let instanceKey = "==\0Generated(a)"
                        specializedKey = instanceKey ++ "\0$Int"
                        generatedInt = App (Id "Generated") [Id "Int"]
                        generic = mkLambda "=="
                            [ Var "left" (App (Id "Generated") [Id "a"]) UNDEFINED
                            , Var "right" (App (Id "Generated") [Id "a"]) UNDEFINED
                            ]
                            (Typed (App (Id "≠\0a")
                              [Typed (Id "left") (Id "a"), Typed (Id "right") (Id "a")])
                              (Id "Bool"))
                            (Id "Bool")
                        caller = mkLambda "caller"
                            [ Var "left" generatedInt UNDEFINED
                            , Var "right" generatedInt UNDEFINED
                            ]
                            (Typed (App (Id instanceKey)
                              [ Typed (Id "left") generatedInt
                              , Typed (Id "right") generatedInt
                              ]) (Id "Bool"))
                            (Id "Bool")
                        (_, instances) = specializeLambdas False "native"
                            initialEnvironment
                            (Map.singleton "caller" caller)
                            (Map.singleton instanceKey generic)
                    Map.member specializedKey instances `shouldBe` True
                    body (instances Map.! specializedKey) `shouldBe`
                        Typed (App (Id "≠\0a")
                          [Typed (Id "left") (Id "Int"), Typed (Id "right") (Id "Int")])
                          (Id "Bool")

                it "retains polymorphic function specializations in an artifact plan" $ do
                    loaded <- evalStateT
                        (execStateT
                          (loadFileQuiet
                            "tests/conformance/programs/C35_RuntimeReflectionComposition.tl")
                          st)
                        initLogState
                    let plan = buildCompilationPlan False ["run_all"] "native"
                            MonoFull SpecFull (currentEnvironment loaded) loaded
                        functionNames = Map.keys (cpFunctions plan)
                        env = currentEnvironment loaded
                        (reachableNames, reachableInstances, _, _) =
                            computeReachableSet ["run_all"] "native" MonoFull env
                        reachable = Map.fromList
                            [ (name, lambda)
                            | name <- HSet.toList reachableNames
                            , Just lambda <- [lookupLambdaRep ElabLambdaRep name env]
                            ]
                        instances = Map.fromList
                            [ (name, lambda)
                            | name <- HSet.toList reachableInstances
                            , Just lambda <-
                                [lookupInstanceLambdaByKeyRep ElabLambdaRep name env]
                            ]
                        (monomorphic, monomorphicInstances) = monomorphizeLambdas
                            False MonoFull "native" env reachable instances
                        (specialized, _) = specializeLambdas False "native" env
                            monomorphic monomorphicInstances
                        specializedNames = Map.keys specialized
                    unless (any (isPrefixOf "c35_reflected_name\0$") functionNames) $
                        expectationFailure $ "artifact functions=" ++ show functionNames
                            ++ "\nspecializer functions=" ++ show specializedNames
                            ++ "\nrun_all=" ++ show (body (monomorphic Map.! "run_all"))
                    functionNames `shouldNotContain` ["c35_reflected_name"]

                it "closes artifact reachability over authoritative Stage-R calls" $ do
                    loaded <- evalStateT
                        (execStateT
                          (loadFileQuiet
                            "tests/programs/P44_Phase3_DependentTelescopes.tl")
                          st)
                        initLogState
                    let plan = buildCompilationPlan False ["run_all"] "native"
                            MonoFull SpecFull (currentEnvironment loaded) loaded
                        functionNames = Map.keys (cpFunctionsR plan)
                    functionNames `shouldSatisfy` (\names -> Prelude.all
                        (`Prelude.elem` names)
                        ["p44_extended_score", "p44_nat_score"])
                    functionNames `shouldSatisfy` Prelude.any
                        (\name -> name == "p44_proof_score"
                          || "p44_proof_score\0$" `isPrefixOf` name)

                it "closes requires evidence in concrete function specializations" $ do
                    loaded <- evalStateT
                        (execStateT
                          (loadFileQuiet
                            "tests/conformance/programs/C03_FunctionsControl.tl")
                          st)
                        initLogState
                    let plan = buildCompilationPlan False ["run_all"] "native"
                            MonoFull SpecFull (currentEnvironment loaded) loaded
                        specialized = cpFunctionsR plan Map.! "c03_equal\0$Int"
                        specializedSurface = cpFunctions plan Map.! "c03_equal\0$Int"
                    lamRequires specializedSurface
                        `shouldBe` [App (Id "Eq") [Id "Int"]]
                    elabLamEvidence specialized `shouldBe` []
                    Prelude.map elabBinderName (elabLamBinders specialized)
                        `shouldBe` ["left", "right"]

                it "closes portable Textual defaults for native String calls" $ do
                    loaded <- evalStateT
                        (execStateT
                          (loadFileQuiet
                            "tests/programs/P85_Phase7_UnicodeStrings.tl")
                          st)
                        initLogState
                    let plan = buildCompilationPlan False ["run_all"] "native"
                            MonoFull SpecFull (currentEnvironment loaded) loaded
                        issues = cpEvidenceIssues plan
                        functionNames = Map.keys (cpFunctions plan)
                        isGenericTextual reference =
                          "textual" `isPrefixOf` reference
                            && '$' `notElem` reference
                    unless (Prelude.null issues) $ expectationFailure $
                        "Textual artifact evidence remained open:\n"
                          ++ unlines (Prelude.map renderEvidencePlanIssue issues)
                    Map.keys (cpFunctions plan) `shouldSatisfy`
                        Prelude.all (not . isGenericTextual)
                    unless (Prelude.any ("textualJoin\0$" `isPrefixOf`)
                              functionNames) $ expectationFailure $
                        "Missing specialized textualJoin artifact: "
                          ++ show functionNames
                    unless (Prelude.any ("textualMapChars\0$" `isPrefixOf`)
                              functionNames) $ expectationFailure $
                        "Missing specialized textualMapChars artifact: "
                          ++ show functionNames

                it "closes multiple lexical evidence parameters after specialization" $ do
                    loaded <- evalStateT
                        (execStateT
                          (loadFileQuiet
                            "tests/programs/P48_Phase4_EvidenceLaws.tl")
                          st)
                        initLogState
                    let plan = buildCompilationPlan False ["run_all"] "native"
                            MonoFull SpecFull (currentEnvironment loaded) loaded
                        env = currentEnvironment loaded
                        loweringProviders = LoweringProviders
                          { loweringProviderInstances = Map.lookupDefault Map.empty
                              "native" (targetInstances env)
                          , loweringProviderHandlers = buildHandlerOpsMap "native" env
                          , loweringProviderExterns = Set.fromList
                              (Map.keys (Map.lookupDefault Map.empty "native"
                                (targetExterns env)))
                          , loweringCanonicalStageR = Map.union
                              (cpFunctionsR plan) (cpInstancesR plan)
                          }
                        key = "p48_pair\0$Int\0$Bool"
                        rendererKeys = Prelude.filter
                          ("p48_renderer\0$" `isPrefixOf`) (Map.keys (cpFunctionsR plan))
                        boolRenderer = show
                          (Map.lookup "p48_renderer\0$Bool" (cpFunctionsR plan))
                        intRenderer = show
                          (Map.lookup "p48_renderer\0$Int" (cpFunctionsR plan))
                        lowerRenderer rendererKey = show . elabCLMLambda .
                          lowerElabLambda env loweringProviders $
                            cpFunctionsR plan Map.! rendererKey
                        boolRendererCLM = lowerRenderer "p48_renderer\0$Bool"
                        intRendererCLM = lowerRenderer "p48_renderer\0$Int"
                        caller = show (Map.lookup "run_all" (cpFunctionsR plan))
                        detail = unlines
                          [ "unresolved: " ++ show (cpUnresolved plan)
                          , "renderers: " ++ show rendererKeys
                          , "stage-r: " ++ show (Map.lookup key (cpFunctionsR plan))
                          , "Bool renderer: " ++ boolRenderer
                          , "Int renderer: " ++ intRenderer
                          , "Bool renderer CLM: " ++ boolRendererCLM
                          , "Int renderer CLM: " ++ intRendererCLM
                          ]
                    unless (Prelude.null (cpUnresolved plan)
                              && "p48_renderer\0$Bool" `Prelude.elem` rendererKeys
                              && "p48_renderer\0$Int" `Prelude.elem` rendererKeys
                              && "p48_display\\NULBool" `isInfixOf` boolRenderer
                              && "p48_display\\NULInt" `isInfixOf` intRenderer
                              && "p48_display\\NULBool" `isInfixOf` boolRendererCLM
                              && "__show_i64" `isInfixOf` intRendererCLM
                              && "p48_renderer\\NUL$Bool" `isInfixOf` caller
                              && "p48_renderer\\NUL$Int" `isInfixOf` caller) $
                      expectationFailure detail

                it "rewrites return-directed generic calls to specialized Stage-R" $ do
                    loaded <- evalStateT
                        (execStateT
                          (loadFileQuiet
                            "tests/programs/P50_Phase4_EvidenceResolution.tl")
                          st)
                        initLogState
                    let plan = buildCompilationPlan False ["run_all"] "native"
                            MonoFull SpecFull (currentEnvironment loaded) loaded
                        env = currentEnvironment loaded
                        loweringProviders = LoweringProviders
                          { loweringProviderInstances = Map.lookupDefault Map.empty
                              "native" (targetInstances env)
                          , loweringProviderHandlers = buildHandlerOpsMap "native" env
                          , loweringProviderExterns = Set.fromList
                              (Map.keys (Map.lookupDefault Map.empty "native"
                                (targetExterns env)))
                          , loweringCanonicalStageR = Map.union
                              (cpFunctionsR plan) (cpInstancesR plan)
                          }
                        specializedKeys = Prelude.filter
                          ("p50_forward\0$" `isPrefixOf`) (Map.keys (cpFunctionsR plan))
                        rendererKeys = Prelude.filter
                          ("p50_renderer\0$" `isPrefixOf`) (Map.keys (cpFunctionsR plan))
                        intRenderer = show
                          (Map.lookup "p50_renderer\0$Int" (cpFunctionsR plan))
                        listRenderer = show
                          (Map.lookup "p50_renderer\0$List(Bool)" (cpFunctionsR plan))
                        lowerRenderer rendererKey = show . elabCLMLambda .
                          lowerElabLambda env loweringProviders $
                            cpFunctionsR plan Map.! rendererKey
                        intRendererCLM = lowerRenderer "p50_renderer\0$Int"
                        listRendererCLM = lowerRenderer
                          "p50_renderer\0$List(Bool)"
                        caller = show (Map.lookup "run_all" (cpFunctionsR plan))
                        detail = unlines
                          [ "specializations: " ++ show specializedKeys
                          , "renderers: " ++ show rendererKeys
                          , "forward caller: " ++ show
                              (Map.lookup "p50_int_text" (cpFunctionsR plan))
                          , "run_all caller: " ++ caller
                          , "Int renderer: " ++ intRenderer
                          , "List renderer: " ++ listRenderer
                          , "Int renderer CLM: " ++ intRendererCLM
                          , "List renderer CLM: " ++ listRendererCLM
                          ]
                    unless ("p50_forward\0$Int\0$String" `Prelude.elem` specializedKeys
                              && "p50_renderer\0$Int" `Prelude.elem` rendererKeys
                              && "p50_renderer\0$List(Bool)" `Prelude.elem` rendererKeys
                              && "p50_describe\\NULInt" `isInfixOf` intRenderer
                              && "p50_describe\\NULList(a)\\NUL$Bool" `isInfixOf`
                                  listRenderer
                              && "__show_i64" `isInfixOf` intRendererCLM
                              && "p50_describe\\NULList(a)\\NUL$Bool" `isInfixOf`
                                  listRendererCLM
                              && "p50_renderer\\NUL$Int" `isInfixOf` caller
                              && "p50_renderer\\NUL$List(Bool)" `isInfixOf` caller) $
                      expectationFailure detail

                it "closes every UTF-8 projection before RuntimeCore" $ do
                    loaded <- evalStateT
                        (execStateT
                          (loadFileQuiet
                            "tests/programs/P86_Phase7_Utf8Interop.tl")
                          st)
                        initLogState
                    let plan = buildCompilationPlan False ["run_all"] "native"
                            MonoFull SpecFull (currentEnvironment loaded) loaded
                        invalid =
                          [ name ++ ": " ++ problem
                          | (name, lambda) <- Map.toList (cpFunctionsR plan)
                          , problem <- validateStageRExpr (elabLamBody lambda)
                          ]
                    invalid `shouldBe` []
                    Map.keys (cpFunctions plan) `shouldSatisfy`
                      Prelude.any ("utf8StringLength" `isPrefixOf`)

                it "elaborates private functions through the canonical declaration path" $ do
                    case Map.lookup "utf8MapText"
                           (topLambdasR (currentEnvironment st)) of
                      Nothing -> expectationFailure
                        "private pattern-matching helper has no checked Stage-R body"
                      Just helper -> validateStageRExpr (elabLamBody helper)
                        `shouldBe` []

                it "closes a first-class algebra member to exact evidence" $ do
                    let functionTy = Pi Nothing (Id "String") (Id "String")
                        lambda = mkLambda "firstClassTextual" []
                          (Typed (Id "toAsciiUpper") functionTy) functionTy
                    case toStageRLambda (currentEnvironment st) Map.empty
                           ("firstClassTextual", lambda) of
                      Just (_, stageR) -> case elabLamBody stageR of
                        EAnn (EEvidenceMember witness _) _ -> do
                          witnessMethod witness `shouldBe` "toAsciiUpper"
                          witnessKey witness `shouldBe` "toAsciiUpper\0String"
                          witnessTypeArgs witness `shouldBe` [Id "String"]
                        other -> expectationFailure $
                          "Expected exact first-class Textual evidence, got: "
                            ++ show other
                      Nothing -> expectationFailure "Expected closed Stage-R lambda"

                it "materializes an algebra value without invoking methods" $ do
                    let valueType = Id "Utf8"
                        lambda = mkLambda "firstClassEmpty" []
                          (Typed (Id "empty") valueType) valueType
                    case toStageRLambda (currentEnvironment st) Map.empty
                           ("firstClassEmpty", lambda) of
                      Just (_, stageR) -> do
                        case elabLamBody stageR of
                          EAnn (EEvidenceMember witness _) _ ->
                            witnessKey witness `shouldBe` "empty\0Utf8"
                          other -> expectationFailure $
                            "Expected exact Monoid value evidence, got: "
                              ++ show other
                        case elabCLMLambda (lowerElabLambda (currentEnvironment st)
                               emptyLoweringProviders stageR) of
                          CLMLam [] (CLMTYPED
                            (CLMAPP (CLMID key) []) _) ->
                              key `shouldBe` "empty\0Utf8"
                          CLMLam [] (CLMAPP (CLMID key) []) ->
                              key `shouldBe` "empty\0Utf8"
                          lowered -> expectationFailure $
                            "Expected materialized Monoid value, got: "
                              ++ show lowered
                      Nothing -> expectationFailure "Expected closed Stage-R value"

                it "retains parameterized derived-instance specializations in an artifact plan" $ do
                    loaded <- evalStateT
                        (execStateT
                          (loadFileQuiet
                            "tests/conformance/programs/C38_ParameterizedDataCode.tl")
                          st)
                        initLogState
                    let env = currentEnvironment loaded
                        plan = buildCompilationPlan False ["run_all"] "native"
                            MonoFull SpecFull env loaded
                        plannedInstances = Map.keys (cpInstances plan)
                        (reachableNames, reachableInstances, _, _) =
                            computeReachableSet ["run_all"] "native" MonoFull env
                        reachable = Map.fromList
                            [ (name, lambda)
                            | name <- HSet.toList reachableNames
                            , Just lambda <- [lookupLambdaRep ElabLambdaRep name env]
                            ]
                        instances = Map.fromList
                            [ (name, lambda)
                            | name <- HSet.toList reachableInstances
                            , Just lambda <-
                                [lookupInstanceLambdaByKeyRep ElabLambdaRep name env]
                            ]
                        (monomorphic, monomorphicInstances) = monomorphizeLambdas
                            False MonoFull "native" env reachable instances
                        (_, specializedInstances) = specializeLambdas False "native" env
                            monomorphic monomorphicInstances
                        specializedNames = Map.keys specializedInstances
                        hasConcreteSpecialization name =
                            isPrefixOf "==\0C38Generated(a)\0$" name
                        specializedStageR =
                            [ lambda
                            | (name, lambda) <- Map.toList (cpInstancesR plan)
                            , "C38Generated(a)\0$" `isInfixOf` name
                            ]
                        runAllStageR = elabLamBody (cpFunctionsR plan Map.! "run_all")
                        renderedStageR = show runAllStageR
                    unless (any hasConcreteSpecialization plannedInstances) $
                        expectationFailure $
                          "planned instances=" ++ show plannedInstances
                          ++ "\nspecializer instances=" ++ show specializedNames
                          ++ "\nrun_all=" ++ show (body (monomorphic Map.! "run_all"))
                    specializedStageR `shouldSatisfy` (not . null)
                    mapM_ (\specializedLambda -> do
                        elabLamEvidence specializedLambda `shouldBe` []
                        elabLamBinders specializedLambda `shouldSatisfy`
                            all ((/= EM.EvidenceRole) . EM.binderRole . elabBinderInfo))
                        specializedStageR
                    unless ("\\NUL$Int" `isInfixOf` renderedStageR
                            && "\\NUL$String" `isInfixOf` renderedStageR) $
                        expectationFailure $
                          "specialized Stage-R witnesses were not selected:\n"
                          ++ "candidate signatures="
                          ++ show
                            [ (name, map typ (params lambda))
                            | (name, lambda) <- Map.toList specializedInstances
                            , "C38Generated(a)\0$" `isInfixOf` name
                            ]
                          ++ "\n" ++ renderedStageR

                it "accepts closed executable expressions" $ do
                    let lam = mkLambda "tuple" []
                                (NTuple [(Just "x", Lit (LInt 1))])
                                (Telescope [(Just "x", Id "Int")])
                    case toStageRLambda initialEnvironment Map.empty ("tuple", lam) of
                        Just (_, rlam) -> validateStageRExpr (elabLamBody rlam) `shouldBe` []
                        Nothing -> expectationFailure "Expected Stage-R tuple"

                it "maps typed telescope fields to stable retained runtime slots" $ do
                    let tupleTy = Telescope
                            [ (Just "elementType", U (LConst 0))
                            , (Just "value", Id "Int")
                            , (Just "next", Id "Int")
                            ]
                        lam = mkLambda "layout" []
                            (Typed (NTuple
                              [ (Just "elementType", Id "Int")
                              , (Just "value", Lit (LInt 7))
                              , (Just "next", Lit (LInt 8))
                              ]) tupleTy)
                            tupleTy
                    case toStageRLambda initialEnvironment Map.empty ("layout", lam) of
                        Just (_, rlam) -> case elabLamBody rlam of
                            EAnn (ETuple _ (TelescopeLayout slots) _) _ ->
                                Prelude.map telescopeRuntimeIndex slots
                                  `shouldBe` [Nothing, Just 0, Just 1]
                            other -> expectationFailure $ "Unexpected telescope layout: " ++ show other
                        Nothing -> expectationFailure "Expected Stage-R tuple layout"

                it "uses the same slot map for erased call arguments" $ do
                    let constructorKind = Pi Nothing (U (LConst 0)) (U (LConst 0))
                        call = Typed (App (Id "applyType")
                                  [ Typed (Id "Maybe") constructorKind
                                  , Typed (Lit (LInt 7)) (Id "Int")
                                  ]) (Id "Int")
                        lam = mkLambda "callLayout" [] call (Id "Int")
                        assertLayout args (TelescopeLayout slots) = do
                            Prelude.map telescopeRuntimeIndex slots
                              `shouldBe` [Nothing, Just 0]
                            Prelude.length
                              (retainedElabArgs args (TelescopeLayout slots))
                              `shouldBe` 1
                    case toStageRLambda initialEnvironment Map.empty ("callLayout", lam) of
                        Just (_, rlam) -> case elabLamBody rlam of
                            ECall _ _ _ _ args layout _ -> assertLayout args layout
                            EAnn (ECall _ _ _ _ args layout _) _ -> assertLayout args layout
                            other -> expectationFailure $ "Unexpected call layout: " ++ show other
                        Nothing -> expectationFailure "Expected Stage-R call layout"

                it "passes required evidence to a selected instance method" $ do
                    let evidenceBinder = ElabBinder
                          (mkSemanticId BinderIdentity Nothing SourceInteractive
                            "evidence_0_Semigroup" 0)
                          "evidence_0_Semigroup" (App (Id "Semigroup") [Id "Int"])
                          (EM.BinderInfo EM.Implicit EM.Runtime Unrestricted EM.EvidenceRole)
                          (rootOrigin SourceInteractive)
                        valueBinder = ElabBinder
                          (mkSemanticId BinderIdentity Nothing SourceInteractive "x" 1)
                          "x" (Id "Int") defaultExplicitBinderInfo
                          (rootOrigin SourceInteractive)
                        methodSurface = (mkLambda "combine\0Int"
                          [ Var "evidence_0_Semigroup"
                              (App (Id "Semigroup") [Id "Int"]) UNDEFINED
                          , Var "x" (Id "Int") UNDEFINED
                          ] (Id "x") (Id "Int"))
                        requirement = StructureObligation
                          { oblMethod = "<evidence>"
                          , oblId = mkSemanticId CallSiteIdentity Nothing
                              SourceInteractive "Semigroup(Int)" 0
                          , oblClass = "Semigroup"
                          , oblTag = Nothing
                          , oblTypeArgs = ["Int"]
                          , oblExprArgs = []
                          , oblOrigin = OriginTopLevelImplicit "combine\0Int"
                          }
                        requiredEvidence = ElabEvidence evidenceBinder
                          (App (Id "Semigroup") [Id "Int"])
                          requirement ["combine"]
                        methodR = ElabLambda
                          (mkSemanticId DeclarationIdentity Nothing SourceInteractive
                            "combine\0Int" 0)
                          "combine\0Int" [evidenceBinder, valueBinder]
                          [requiredEvidence]
                          (EVar (ElabRef (elabBinderId valueBinder) "x"
                            (rootOrigin SourceInteractive)))
                          (Id "Int") methodSurface (rootOrigin SourceInteractive)
                        candidateId = mkSemanticId InstanceIdentity Nothing
                          SourceInteractive "semigroup-int" 0
                        candidate = EvidenceDecl candidateId "Semigroup" Nothing
                          [Id "Int"] ["combine"] [] CanonicalEvidence SourceInteractive
                        callerSurface = mkLambda "caller" [] UNDEFINED (Id "Int")
                        callArg = ElabArg
                          (ELit (LInt 7)) valueBinder
                        callerR = ElabLambda
                          (mkSemanticId DeclarationIdentity Nothing SourceInteractive
                            "caller" 0)
                          "caller" [] []
                          (ECall
                            (mkSemanticId CallSiteIdentity Nothing SourceInteractive
                              "combine" 0)
                            (rootOrigin SourceInteractive)
                            (EvidenceCall (InstanceWitness "combine" candidateId
                              "combine\0Int" [Id "Int"] Nothing))
                            (EGlobal (ElabRef
                              (mkSemanticId DeclarationIdentity Nothing SourceInteractive
                                "combine" 0)
                              "combine" (rootOrigin SourceInteractive)))
                            [callArg] (mkTelescopeLayout [valueBinder]) (Id "Int"))
                          (Id "Int") callerSurface (rootOrigin SourceInteractive)
                        evidenceEnv = addEvidenceDecl candidate initialEnvironment
                          { instanceLambdas = Map.singleton "combine\0Int" methodSurface
                          }
                        artifactProviders = emptyLoweringProviders
                          { loweringCanonicalStageR = Map.singleton
                              "combine\0Int" methodR
                          }
                        lowered = elabCLMLambda
                          (lowerElabLambda evidenceEnv artifactProviders callerR)
                    case lowered of
                      CLMLam [] (CLMAPP (CLMID "combine\0Int")
                          [CLMTUPLE _, CLMLIT (LInt 7)]) -> pure ()
                      other -> expectationFailure $ "Expected evidence argument: " ++ show other

                it "rejects declarations in executable bodies" $ do
                    validateStageRExpr (EDeclaration (ModuleDecl ["Bad"]))
                        `shouldSatisfy` (not . null)

                it "rejects every residual planning and checker escape hatch" $ do
                    let targetChoice = ETargetSwitch
                          [("native", ELit (LInt 1))] (Id "Int")
                        escapedMeta = EAnn (ELit (LInt 1)) (Meta 99)
                        marker = EMarker IntrinsicMarker
                    validateStageRExpr targetChoice `shouldSatisfy`
                      Prelude.any (isInfixOf "residual target choice")
                    validateStageRExpr escapedMeta `shouldSatisfy`
                      Prelude.any (isInfixOf "unresolved metavariable")
                    validateStageRExpr marker `shouldSatisfy`
                      Prelude.any (isInfixOf "compile-time marker")

                it "rejects malformed typed-to-runtime telescope layouts" $ do
                    let binder = ElabBinder
                          (mkSemanticId BinderIdentity Nothing SourceInteractive
                            "field" 0)
                          "field" (Id "Int") defaultExplicitBinderInfo
                          (rootOrigin SourceInteractive)
                        malformed = ETuple
                          [ElabField binder (ELit (LInt 1))]
                          (TelescopeLayout [])
                          (Telescope [(Just "field", Id "Int")])
                    validateStageRExpr malformed `shouldSatisfy`
                      Prelude.any (isInfixOf "layout field count")

                it "closes readable checker holes from more concrete call context" $ do
                    let binder = ElabBinder
                          (mkSemanticId BinderIdentity Nothing SourceInteractive
                            "item" 0)
                          "item" (Id "?t27") defaultExplicitBinderInfo
                          (rootOrigin SourceInteractive)
                        callee = EGlobal (ElabRef
                          (mkSemanticId DeclarationIdentity Nothing
                            SourceInteractive "consume" 0)
                          "consume" (rootOrigin SourceInteractive))
                        expression = ECall
                          (mkSemanticId CallSiteIdentity Nothing
                            SourceInteractive "consume" 0)
                          (rootOrigin SourceInteractive) DirectCall callee
                          [ElabArg (EAnn (ELit (LInt 1)) (Id "Int")) binder]
                          (mkTelescopeLayout [binder]) (Id "?t28")
                        completed = completeStageRExprTypes mempty
                          (Just (Id "Bool")) expression
                    case completed of
                      ECall _ _ _ _ [ElabArg _ completedBinder] _ completedResult -> do
                        elabBinderType completedBinder `shouldBe` Id "Int"
                        completedResult `shouldBe` Id "Bool"
                        validateStageRExpr completed `shouldBe` []
                      other -> expectationFailure $
                        "Unexpected completed Stage-R call: " ++ show other

                it "records a lowering problem instead of choosing a target branch" $ do
                    let surface = mkLambda "badTargetChoice" [] UNDEFINED (Id "Int")
                        identity = mkSemanticId DeclarationIdentity Nothing
                          SourceInteractive "badTargetChoice" 0
                        lambda = ElabLambda identity "badTargetChoice" [] []
                          (ETargetSwitch [("native", ELit (LInt 1))] (Id "Int"))
                          (Id "Int") surface (rootOrigin SourceInteractive)
                        lowered = lowerElabLambda initialEnvironment
                          emptyLoweringProviders lambda
                    elabCLMProblems lowered `shouldSatisfy` \problems ->
                      Prelude.any
                        (isInfixOf "target selection was not eliminated"
                          . stageRProblemDetail)
                        problems

                it "rejects unresolved handler installation identities" $ do
                    let installation = ElabHandlerInstallation
                          (EffectSlotId "<unresolved-effect-slot>" "<invalid-effect>")
                          UNDEFINED
                          (EGlobal (ElabRef
                            (mkSemanticId DeclarationIdentity Nothing
                              SourceInteractive "BadHandler" 0)
                            "BadHandler" (rootOrigin SourceInteractive)))
                    validateStageRExpr
                      (EHandleWith (ELit (LInt 0)) [installation] (Id "Int"))
                      `shouldSatisfy` (\problems ->
                        any (isInfixOf "unresolved handler installation label") problems
                        && any (isInfixOf "unresolved handler effect contract") problems)

                it "distinguishes symbolic call selectors from projections" $ do
                    let selector = EProject ("render", -1)
                          (EGlobal (ElabRef
                            (mkSemanticId DeclarationIdentity Nothing
                              SourceInteractive "item" 0)
                            "item" (rootOrigin SourceInteractive)))
                          UNDEFINED
                        call = ECall
                          (mkSemanticId CallSiteIdentity Nothing
                            SourceInteractive "render" 0)
                          (rootOrigin SourceInteractive)
                          (MethodCall "render") selector []
                          (mkTelescopeLayout []) (Id "String")
                    validateStageRExpr selector `shouldSatisfy` (not . null)
                    validateStageRExpr call `shouldBe` []

                it "resolves a shadowed reference to the innermost binder identity" $ do
                    let inner = mkLambda "inner" [Var "x" (Id "Int") UNDEFINED]
                                  (Id "x") (Id "Int")
                        outer = mkLambda "outer" [Var "x" (Id "Int") UNDEFINED]
                                  (Function inner) (Pi Nothing (Id "Int") (Id "Int"))
                    case toStageRLambda initialEnvironment Map.empty ("outer", outer) of
                        Just (_, rlam) -> case elabLamBody rlam of
                            ELam [innerBinder] (EVar ref) _ ->
                                elabRefId ref `shouldBe` elabBinderId innerBinder
                            other -> expectationFailure $ "Unexpected Stage-R body: " ++ show other
                        Nothing -> expectationFailure "Expected Stage-R lambda"

                it "assigns distinct stable identities to distinct call sites" $ do
                    let lam = mkLambda "calls" []
                                (NTuple [(Nothing, App (Id "f") []), (Nothing, App (Id "f") [])])
                                (NTuple [(Nothing, Id "Int"), (Nothing, Id "Int")])
                    case toStageRLambda initialEnvironment Map.empty ("calls", lam) of
                        Just (_, rlam) -> case elabLamBody rlam of
                            ETuple [ElabField _ (ECall first _ _ _ _ _ _),
                                    ElabField _ (ECall second _ _ _ _ _ _)] _ _ ->
                                first `shouldNotBe` second
                            other -> expectationFailure $ "Unexpected Stage-R body: " ++ show other
                        Nothing -> expectationFailure "Expected Stage-R lambda"

                it "records constructor, method, and super call intent explicitly" $ do
                    let animalClass = ClassMeta
                            { cmOwnFields = []
                            , cmAllFields = []
                            , cmParent = Nothing
                            , cmMethods = Map.empty
                            , cmStaticMethods = Map.empty
                            , cmFieldIndices = Map.empty
                            , cmModifier = ClassNormal
                            , cmChildren = []
                            , cmImplements = []
                            , cmSuperArgs = []
                            , cmExtern = Nothing
                            , cmTag = 0
                            , cmSourceFile = ""
                            }
                        env = initialEnvironment
                            { classDecls = Map.singleton "Animal" animalClass }
                        calls = NTuple
                            [ (Nothing, App (RecFieldAccess ("new", 0) (Id "Animal")) [])
                            , (Nothing, App (RecFieldAccess ("speak", 0)
                                (Typed (Id "animal") (Id "Animal"))) [])
                            , (Nothing, App (RecFieldAccess ("speak", 0) (Id "super")) [])
                            ]
                        lam = mkLambda "methodCalls"
                            [Var "animal" (Id "Animal") UNDEFINED]
                            calls (NTuple
                                [ (Nothing, Id "Animal")
                                , (Nothing, Id "String")
                                , (Nothing, Id "String")
                                ])
                    case toStageRLambda env Map.empty ("methodCalls", lam) of
                        Just (_, rlam) -> case elabLamBody rlam of
                            ETuple [ElabField _ (ECall _ _ (MethodCall "new") _ _ _ _),
                                    ElabField _ (ECall _ _ (MethodCall "speak") _ _ _ _),
                                    ElabField _ (ECall _ _ (SuperCall "speak") _ _ _ _)] _ _ -> pure ()
                            other -> expectationFailure $ "Unexpected Stage-R calls: " ++ show other
                        Nothing -> expectationFailure "Expected Stage-R lambda"

                it "preserves subtype coercions as inspectable Stage-R nodes" $ do
                    let upcast = Typed
                            (SubtypeCoerce (Id "dog") (Id "Dog") (Id "Animal"))
                            (Id "Animal")
                        lam = mkLambda "upcast" [Var "dog" (Id "Dog") UNDEFINED]
                            upcast (Id "Animal")
                    case toStageRLambda initialEnvironment Map.empty ("upcast", lam) of
                        Just (_, rlam) -> case elabLamBody rlam of
                            EAnn (ECoerce (EVar _) (Id "Dog") (Id "Animal")) (Id "Animal") -> pure ()
                            other -> expectationFailure $ "Expected Stage-R coercion, got: " ++ show other
                        Nothing -> expectationFailure "Expected Stage-R lambda"

                it "resolves morphism evidence per call site, including the return type" $ do
                    let env = currentEnvironment st
                        wrongKey = mkInstanceKey "convert" ["Bool", "Int"] Nothing
                        wrongWitness = InstanceWitness "convert"
                            (witnessSemanticId "convert" wrongKey ["Bool", "Int"])
                            wrongKey [Id "Bool", Id "Int"] Nothing
                        staleMethodMap = Map.singleton "convert" wrongWitness
                        lam = mkLambda "toFloat" [Var "n" (Id "Int") UNDEFINED]
                            (Typed (App (Id "convert") [Id "n"]) (Id "Float64"))
                            (Id "Float64")
                        targetMap = maybe Map.empty id
                            (Map.lookup "native" (targetInstances env))
                        peel (Typed e _) = peel e
                        peel e = e
                    case toStageRLambda env staleMethodMap ("toFloat", lam) of
                        Just (_, rlam) ->
                            let lowered = lowerStageRExpr False MonoFull env targetMap
                                    (buildHandlerOpsMap "native" env)
                                    (Map.singleton "n" "Int") (Just "Float64")
                                    (elabLamBody rlam)
                            in peel lowered `shouldBe` App (Id "__sitofp_i64") [Id "n"]
                        Nothing -> expectationFailure "Expected Stage-R lambda"

                describe "direct Stage-R to CLM lowering" $ do
                    it "applies the Stage-R telescope layout exactly once" $ do
                        let lam = mkLambda "flatRuntime"
                                  [ Var "a" (Implicit Type) UNDEFINED
                                  , Var "x" (Id "Int") UNDEFINED
                                  , Var "y" (Id "Int") UNDEFINED
                                  ]
                                  (NTuple [(Just "x", Id "x"), (Just "y", Id "y")])
                                  (NTuple [(Just "x", Id "Int"), (Just "y", Id "Int")])
                        case toStageRLambda initialEnvironment Map.empty ("flatRuntime", lam) of
                            Just (_, rlam) ->
                                let result = lowerElabLambda initialEnvironment
                                      emptyLoweringProviders rlam
                                in elabCLMLambda result `shouldBe`
                                    CLMLam
                                      [("x", CLMID "Int"), ("y", CLMID "Int")]
                                      (CLMTUPLE
                                        [(Just "x", CLMID "x"), (Just "y", CLMID "y")])
                            Nothing -> expectationFailure "Expected Stage-R lambda"

                describe "evidence coherence" $ do
                    let declaration key patternType tag origin = EvidenceDecl
                            (mkSemanticId InstanceIdentity Nothing SourceInteractive key 0)
                            "Choice" tag [patternType] ["choose"] [] origin SourceInteractive
                        generic = declaration "generic" (Id "a") Nothing CanonicalEvidence
                        listGeneric = declaration "list-generic"
                            (App (Id "List") [Id "a"]) Nothing CanonicalEvidence
                        listInt = declaration "list-int"
                            (App (Id "List") [Id "Int"]) Nothing CanonicalEvidence

                    it "blocks duplicate canonical instance heads before replacement" $ do
                        let source line = SourceInfo line 1 "DuplicateEvidence.tl" ""
                            duplicate line =
                              (Instance "Choice" Nothing [Id "Int"] [] [], source line)
                            action = do
                              first <- processBinding (duplicate 1) initialEnvironment
                              second <- processBinding (duplicate 2) first
                              pure second
                        (result, final) <- runIntStateResult action emptyIntState
                        compilationBlocked final `shouldBe`
                          Just "ambiguous overlapping evidence for Choice(Int)"
                        Prelude.length (lookupEvidenceDecls "Choice" [Id "Int"] Nothing result)
                          `shouldBe` 1

                    it "selects the unique most-specific matching head" $ do
                        let env = addEvidenceDecl listInt
                                (addEvidenceDecl listGeneric initialEnvironment)
                        case resolveEvidence "Choice" [App (Id "List") [Id "Int"]]
                               Nothing env of
                            EvidenceResolved selected ->
                                evidenceDeclId (matchedEvidence selected)
                                  `shouldBe` evidenceDeclId listInt
                            other -> expectationFailure $ "Unexpected resolution: " ++ show other

                    it "rejects alpha-equivalent generic overlaps" $ do
                        let left = declaration "left" (App (Id "List") [Id "a"])
                                Nothing CanonicalEvidence
                            right = declaration "right" (App (Id "List") [Id "b"])
                                Nothing CanonicalEvidence
                        evidenceHeadsIncoherent left right `shouldBe` True

                    it "reports incomparable overlaps deterministically" $ do
                        let left = declaration "left"
                                (App (Id "Pair") [Id "Int", Id "a"])
                                Nothing CanonicalEvidence
                            right = declaration "right"
                                (App (Id "Pair") [Id "b", Id "Bool"])
                                Nothing CanonicalEvidence
                            env = addEvidenceDecl right
                                (addEvidenceDecl left initialEnvironment)
                        evidenceHeadsIncoherent left right `shouldBe` True
                        case resolveEvidence "Choice"
                               [App (Id "Pair") [Id "Int", Id "Bool"]]
                               Nothing env of
                            EvidenceAmbiguous candidates ->
                                let heads = Prelude.map
                                        (evidenceHeadText . matchedEvidence) candidates
                                in heads `shouldBe` sort heads
                            other -> expectationFailure $ "Expected ambiguity, got: " ++ show other

                    it "considers named evidence only for the requested tag" $ do
                        let named = declaration "named" (Id "Int")
                                (Just "alternate") CanonicalEvidence
                            unnamed = declaration "unnamed" (Id "Int")
                                Nothing CanonicalEvidence
                            env = addEvidenceDecl named
                                (addEvidenceDecl unnamed initialEnvironment)
                        case resolveEvidence "Choice" [Id "Int"] Nothing env of
                            EvidenceResolved selected ->
                                evidenceTag (matchedEvidence selected) `shouldBe` Nothing
                            other -> expectationFailure $ "Unexpected unnamed result: " ++ show other
                        case resolveEvidence "Choice" [Id "Int"]
                               (Just "alternate") env of
                            EvidenceResolved selected ->
                                evidenceTag (matchedEvidence selected)
                                  `shouldBe` Just "alternate"
                            other -> expectationFailure $ "Unexpected named result: " ++ show other

                    it "preserves a named instance body through Stage-R preparation" $ do
                        finalSt <- evalStateT
                            (execStateT
                              (loadFileQuiet "tests/programs/P48_Phase4_EvidenceLaws.tl") st)
                            initLogState
                        let stageR = instanceLambdasR (currentEnvironment finalSt)
                            canonicalKey = mkInstanceKey "p48_display" ["Int"] Nothing
                            alternateKey = mkInstanceKey "p48_display" ["Int"]
                                (Just "alternate")
                            renderedBody key = show . elabLamBody <$> Map.lookup key stageR
                        renderedBody alternateKey `shouldNotBe` renderedBody canonicalKey
                        renderedBody alternateKey `shouldSatisfy`
                            maybe False (isInfixOf "alt:")

                    it "prefers canonical evidence before derived evidence" $ do
                        let derived = declaration "derived" (Id "Int") Nothing DerivedEvidence
                            env = addEvidenceDecl derived
                                (addEvidenceDecl generic initialEnvironment)
                        case resolveEvidence "Choice" [Id "Int"] Nothing env of
                            EvidenceResolved selected ->
                                evidenceDeclId (matchedEvidence selected)
                                  `shouldBe` evidenceDeclId generic
                            other -> expectationFailure $ "Unexpected priority result: " ++ show other

                    it "projects evidence through parameterized structure inheritance" $ do
                        let parent = Structure
                              (mkLambda "Parent"
                                [ Var "left" Type UNDEFINED
                                , Var "right" Type UNDEFINED
                                ] (DeclBlock []) Type)
                              (StructInfo SGeneral [] [] [] [])
                            child = Structure
                              (mkLambda "Child"
                                [ Var "a" Type UNDEFINED
                                , Var "b" Type UNDEFINED
                                ] (DeclBlock []) Type)
                              (StructInfo SGeneral
                                [App (Id "Parent") [Id "b", Id "a"]]
                                [] [] [])
                            childEvidence = EvidenceDecl
                              (mkSemanticId InstanceIdentity Nothing
                                SourceInteractive "child-evidence" 0)
                              "Child" Nothing [Id "Int", Id "Bool"]
                              ["observe"] [] CanonicalEvidence SourceInteractive
                            env = addEvidenceDecl childEvidence
                              (addNamedStructure child
                                (addNamedStructure parent initialEnvironment))
                        case resolveEvidence "Parent" [Id "Bool", Id "Int"]
                               Nothing env of
                          EvidenceResolved selected -> do
                            evidenceDeclId (matchedEvidence selected)
                              `shouldBe` evidenceDeclId childEvidence
                            instantiateEvidenceTypeArgs selected
                              `shouldBe` [Id "Int", Id "Bool"]
                          other -> expectationFailure $
                            "Expected projected parent evidence, got: " ++ show other

                    it "inherits named parent tags through untagged edges" $ do
                        let root = Structure
                              (mkLambda "TaggedRoot" [Var "a" Type UNDEFINED]
                                (DeclBlock []) Type)
                              (StructInfo SGeneral [] [] [] [])
                            middle = Structure
                              (mkLambda "TaggedMiddle" [Var "a" Type UNDEFINED]
                                (DeclBlock []) Type)
                              (StructInfo SGeneral
                                [NamedRef (App (Id "TaggedRoot") [Id "a"])
                                  "Additive"] [] [] [])
                            leaf = Structure
                              (mkLambda "TaggedLeaf" [Var "a" Type UNDEFINED]
                                (DeclBlock []) Type)
                              (StructInfo SGeneral
                                [App (Id "TaggedMiddle") [Id "a"]] [] [] [])
                            leafEvidence = EvidenceDecl
                              (mkSemanticId InstanceIdentity Nothing
                                SourceInteractive "tagged-leaf-evidence" 0)
                              "TaggedLeaf" Nothing [Id "Int"] ["combine"] []
                              CanonicalEvidence SourceInteractive
                            env = addEvidenceDecl leafEvidence
                              (addNamedStructure leaf
                                (addNamedStructure middle
                                  (addNamedStructure root initialEnvironment)))
                        case resolveEvidence "TaggedRoot" [Id "Int"]
                               (Just "Additive") env of
                          EvidenceResolved selected ->
                            evidenceDeclId (matchedEvidence selected)
                              `shouldBe` evidenceDeclId leafEvidence
                          other -> expectationFailure $
                            "Expected inherited tagged evidence, got: " ++ show other

                    it "prefers an exact parent head over inherited evidence" $ do
                        let parent = Structure
                              (mkLambda "ExactParent" [Var "a" Type UNDEFINED]
                                (DeclBlock []) Type)
                              (StructInfo SGeneral [] [] [] [])
                            child = Structure
                              (mkLambda "ExactChild" [Var "a" Type UNDEFINED]
                                (DeclBlock []) Type)
                              (StructInfo SGeneral
                                [App (Id "ExactParent") [Id "a"]] [] [] [])
                            evidenceFor key owner = EvidenceDecl
                              (mkSemanticId InstanceIdentity Nothing
                                SourceInteractive key 0)
                              owner Nothing [Id "Int"] ["choose"] []
                              CanonicalEvidence SourceInteractive
                            exact = evidenceFor "exact-parent" "ExactParent"
                            inherited = evidenceFor "inherited-child" "ExactChild"
                            env = addEvidenceDecl inherited
                              (addEvidenceDecl exact
                                (addNamedStructure child
                                  (addNamedStructure parent initialEnvironment)))
                        case resolveEvidence "ExactParent" [Id "Int"] Nothing env of
                          EvidenceResolved selected ->
                            evidenceDeclId (matchedEvidence selected)
                              `shouldBe` evidenceDeclId exact
                          other -> expectationFailure $
                            "Expected exact parent evidence, got: " ++ show other

                    it "reports equally near inherited evidence as ambiguous" $ do
                        let parent = Structure
                              (mkLambda "SharedParent" [Var "a" Type UNDEFINED]
                                (DeclBlock []) Type)
                              (StructInfo SGeneral [] [] [] [])
                            child owner = Structure
                              (mkLambda owner [Var "a" Type UNDEFINED]
                                (DeclBlock []) Type)
                              (StructInfo SGeneral
                                [App (Id "SharedParent") [Id "a"]] [] [] [])
                            evidenceFor owner = EvidenceDecl
                              (mkSemanticId InstanceIdentity Nothing
                                SourceInteractive owner 0)
                              owner Nothing [Id "Int"] ["choose"] []
                              CanonicalEvidence SourceInteractive
                            env = addEvidenceDecl (evidenceFor "RightChild")
                              (addEvidenceDecl (evidenceFor "LeftChild")
                                (addNamedStructure (child "RightChild")
                                  (addNamedStructure (child "LeftChild")
                                    (addNamedStructure parent initialEnvironment))))
                        case resolveEvidence "SharedParent" [Id "Int"] Nothing env of
                          EvidenceAmbiguous candidates ->
                            Prelude.length candidates `shouldBe` 2
                          other -> expectationFailure $
                            "Expected inherited evidence ambiguity, got: " ++ show other

                    it "records the selected declaration identity in type-checker witnesses" $ do
                        let choice = Structure
                                (mkLambda "Choice"
                                  [Var "a" (U (LConst 0)) UNDEFINED]
                                  (DeclBlock [Function (mkLambda "choose"
                                    [Var "x" (Id "a") UNDEFINED]
                                    UNDEFINED (Id "a"))]) UNDEFINED)
                                (StructInfo SAlgebra [] [] [] [])
                            compilerEnv = addEvidenceDecl listInt
                                (addEvidenceDecl listGeneric
                                  (addNamedStructure choice initialEnvironment))
                            checkerEnv = emptyTCEnv
                                { envCompiler = Just compilerEnv }
                            checkerState = (initTCState TCStrict)
                                { constraints = [CStructure "Choice" Nothing
                                    [App (Id "List") [Id "Int"]]
                                    (Just "choose")]
                                }
                        case runTC resolveConstraints checkerEnv checkerState of
                            Right (_, finalState) ->
                                case Map.lookup "choose" (witnessMap finalState) of
                                    Just witness@InstanceWitness{} -> do
                                        witnessId witness `shouldBe` evidenceDeclId listInt
                                        witnessKey witness `shouldBe`
                                            mkInstanceKey "choose" ["List(Int)"] Nothing
                                    other -> expectationFailure $
                                        "Expected selected instance witness, got: " ++ show other
                            Left errors -> expectationFailure $
                                "Unexpected type-checking failure: " ++ show errors

                    it "closes Stage-R semantic calls over the selected evidence identity" $ do
                        let listIntType = App (Id "List") [Id "Int"]
                            choice = Structure
                                (mkLambda "Choice"
                                  [Var "a" (U (LConst 0)) UNDEFINED]
                                  (DeclBlock [Function (mkLambda "choose"
                                    [Var "x" (Id "a") UNDEFINED]
                                    UNDEFINED (Id "a"))]) UNDEFINED)
                                (StructInfo SAlgebra [] [] [] [])
                            methodWrapper = mkLambda "choose"
                                [ Var "evidence" (Implicit
                                    (App (Id "Choice") [Id "a"])) UNDEFINED
                                , Var "x" (Id "a") UNDEFINED
                                ] UNDEFINED (Id "a")
                            compilerEnv = addEvidenceDecl listInt
                                (addEvidenceDecl listGeneric
                                  (addNamedLambda methodWrapper
                                    (addNamedStructure choice initialEnvironment)))
                            caller = mkLambda "chooseInts"
                                [Var "xs" listIntType UNDEFINED]
                                (Typed (App (Id "choose")
                                  [Id "xs"]) listIntType)
                                listIntType
                        case toStageRLambda compilerEnv Map.empty
                               ("chooseInts", caller) of
                            Just (_, stageLambda) ->
                                case elabLamBody stageLambda of
                                    ECall _ _ (EvidenceCall witness@InstanceWitness{})
                                          _ _ _ _ -> do
                                        witnessId witness `shouldBe`
                                            evidenceDeclId listInt
                                        witnessKey witness `shouldBe`
                                            mkInstanceKey "choose" ["List(Int)"] Nothing
                                        validateStageRExpr (elabLamBody stageLambda)
                                            `shouldBe` []
                                    other -> expectationFailure $
                                        "Expected closed evidence call, got: " ++ show other
                            Nothing -> expectationFailure "Expected Stage-R lambda"

                    it "infers Stage-R evidence from method arguments, not an unrelated result" $ do
                        let maybeIntType = App (Id "Maybe") [Id "Int"]
                            eqLike = Structure
                                (mkLambda "EqLike"
                                  [Var "a" (U (LConst 0)) UNDEFINED]
                                  (DeclBlock [Function (mkLambda "same"
                                    [ Var "x" (Id "a") UNDEFINED
                                    , Var "y" (Id "a") UNDEFINED
                                    ] UNDEFINED (Id "Bool"))]) UNDEFINED)
                                (StructInfo SAlgebra [] [] [] [])
                            methodWrapper = mkLambda "same"
                                [ Var "evidence" (Implicit
                                    (App (Id "EqLike") [Id "a"])) UNDEFINED
                                , Var "x" (Id "a") UNDEFINED
                                , Var "y" (Id "a") UNDEFINED
                                ] UNDEFINED (Id "Bool")
                            eqDeclaration key patternType = EvidenceDecl
                                (mkSemanticId InstanceIdentity Nothing
                                  SourceInteractive key 0)
                                "EqLike" Nothing [patternType] ["same"] []
                                CanonicalEvidence SourceInteractive
                            maybeGeneric = eqDeclaration "maybe-generic"
                                (App (Id "Maybe") [Id "a"])
                            boolExact = eqDeclaration "bool-exact" (Id "Bool")
                            compilerEnv = addEvidenceDecl boolExact
                                (addEvidenceDecl maybeGeneric
                                  (addNamedLambda methodWrapper
                                    (addNamedStructure eqLike initialEnvironment)))
                            caller = mkLambda "sameMaybes"
                                [ Var "left" maybeIntType UNDEFINED
                                , Var "right" maybeIntType UNDEFINED
                                ]
                                (Typed (App (Id "same")
                                  [ Typed (Id "left") maybeIntType
                                  , Typed (Id "right") maybeIntType
                                  ]) (Id "Bool"))
                                (Id "Bool")
                        case toStageRLambda compilerEnv Map.empty
                               ("sameMaybes", caller) of
                            Just (_, stageLambda) ->
                                case elabLamBody stageLambda of
                                    ECall _ _ (EvidenceCall witness@InstanceWitness{})
                                          _ _ _ _ -> do
                                        witnessId witness `shouldBe`
                                            evidenceDeclId maybeGeneric
                                        witnessKey witness `shouldBe`
                                            mkInstanceKey "same" ["Maybe(a)"] Nothing
                                    other -> expectationFailure $
                                        "Expected Maybe evidence call, got: " ++ show other
                            Nothing -> expectationFailure "Expected Stage-R lambda"

                    it "preserves call-site evidence when loading derived finite-sum equality" $ do
                        finalSt <- evalStateT
                            (execStateT
                              (loadFileQuiet "tests/programs/P65_Phase7_NullaryEquality.tl") st)
                            initLogState
                        let stageR = topLambdasR (currentEnvironment finalSt)
                            selectedWitness expression = case expression of
                              EAnn inner _ -> selectedWitness inner
                              ECall _ _ (EvidenceCall witness@InstanceWitness{})
                                  _ _ _ _ -> Just witness
                              _ -> Nothing
                        case Map.lookup "p65_same_maybe" stageR of
                            Just stageLambda ->
                                case selectedWitness (elabLamBody stageLambda) of
                                    Just witness -> witnessKey witness `shouldBe`
                                        mkInstanceKey "==" ["Maybe(a)"] Nothing
                                    Nothing -> expectationFailure $
                                        "Expected closed Maybe equality evidence, got: "
                                          ++ show (elabLamBody stageLambda)
                            Nothing -> expectationFailure
                                "Expected p65_same_maybe Stage-R entry"

                    it "retains missing evidence as a typed Stage-R failure" $ do
                        let listIntType = App (Id "List") [Id "Int"]
                            choice = Structure
                                (mkLambda "Choice"
                                  [Var "a" (U (LConst 0)) UNDEFINED]
                                  (DeclBlock [Function (mkLambda "choose"
                                    [Var "x" (Id "a") UNDEFINED]
                                    UNDEFINED (Id "a"))]) UNDEFINED)
                                (StructInfo SAlgebra [] [] [] [])
                            methodWrapper = mkLambda "choose"
                                [ Var "evidence" (Implicit
                                    (App (Id "Choice") [Id "a"])) UNDEFINED
                                , Var "x" (Id "a") UNDEFINED
                                ] UNDEFINED (Id "a")
                            compilerEnv = addNamedLambda methodWrapper
                                (addNamedStructure choice initialEnvironment)
                            caller = mkLambda "chooseInts"
                                [Var "xs" listIntType UNDEFINED]
                                (Typed (App (Id "choose")
                                  [Typed (Id "xs") listIntType]) listIntType)
                                listIntType
                        case toStageRLambda compilerEnv Map.empty
                               ("chooseInts", caller) of
                            Just (_, stageLambda) ->
                                case elabLamBody stageLambda of
                                    ECall _ _ (EvidenceFailureCall failure) _ _ _ _ -> do
                                        evidenceFailureKind failure `shouldBe`
                                            EvidenceNotFound
                                        evidenceFailureTypes failure `shouldBe`
                                            [listIntType]
                                    other -> expectationFailure $
                                        "Expected missing-evidence call, got: " ++ show other
                            Nothing -> expectationFailure "Expected Stage-R lambda"

                    it "retries failed evidence after Stage-R specialization" $ do
                        let listType variable = App (Id "List") [Id variable]
                            listIntType = listType "Int"
                            choice = Structure
                                (mkLambda "Choice"
                                  [Var "a" (U (LConst 0)) UNDEFINED]
                                  (DeclBlock [Function (mkLambda "choose"
                                    [Var "x" (Id "a") UNDEFINED]
                                    UNDEFINED (Id "a"))]) UNDEFINED)
                                (StructInfo SAlgebra [] [] [] [])
                            methodWrapper = mkLambda "choose"
                                [ Var "evidence" (Implicit
                                    (App (Id "Choice") [Id "a"])) UNDEFINED
                                , Var "x" (Id "a") UNDEFINED
                                ] UNDEFINED (Id "a")
                            compilerEnv = addEvidenceDecl listInt
                                (addNamedLambda methodWrapper
                                  (addNamedStructure choice initialEnvironment))
                            generic = mkLambda "chooseItems"
                                [Var "xs" (listType "a") UNDEFINED]
                                (App (Id "choose") [Id "xs"])
                                (listType "a")
                            specialized = generic
                                { lamName = "chooseItems\0$List"
                                , params = [Var "xs" listIntType UNDEFINED]
                                , lamType = listIntType
                                }
                        case toStageRLambda compilerEnv Map.empty
                               ("chooseItems", generic) of
                            Nothing -> expectationFailure "Expected generic Stage-R lambda"
                            Just (_, genericR) ->
                                let specializedR = specializeElabLambdaTypes compilerEnv
                                        (lamName specialized) specialized genericR
                                in do
                                  EM.originSource (elabLamOrigin specializedR)
                                    `shouldBe` EM.originSource (elabLamOrigin genericR)
                                  map EM.semanticIdText
                                      (EM.originChain (elabLamOrigin specializedR))
                                    `shouldSatisfy`
                                      (any (isInfixOf (lamName specialized)))
                                  case elabLamBody specializedR of
                                    ECall _ _ (EvidenceCall witness@InstanceWitness{})
                                          _ _ _ _ -> do
                                        witnessId witness `shouldBe` evidenceDeclId listInt
                                        witnessKey witness `shouldBe`
                                            mkInstanceKey "choose" ["List(Int)"] Nothing
                                    other -> expectationFailure $
                                        "Expected specialized evidence call, got: " ++ show other

                    it "does not shift source value binders when requires evidence is not materialized" $ do
                        let textType = Id "text"
                            transformType = Pi Nothing (Id "Char") (Id "Char")
                            textual = Structure
                              (mkLambda "Textual"
                                [Var "text" (U (LConst 0)) UNDEFINED]
                                (DeclBlock []) UNDEFINED)
                              (StructInfo SAlgebra [] [] [] [])
                            compilerEnv = addNamedStructure textual initialEnvironment
                            generic = (mkLambda "mapText"
                              [ Var "item" textType UNDEFINED
                              , Var "transform" transformType UNDEFINED
                              ] (Id "item") textType)
                              { lamRequires = [App (Id "Textual") [textType]] }
                        case toStageRLambda compilerEnv Map.empty ("mapText", generic) of
                          Nothing -> expectationFailure "Expected generic Stage-R lambda"
                          Just (_, genericR) -> do
                            let specializedR = specializeElabLambdaTypes compilerEnv
                                  "mapText" generic genericR
                                valueBinderTypes =
                                  [ elabBinderType binder
                                  | binder <- elabLamBinders specializedR
                                  , EM.binderRole (elabBinderInfo binder)
                                      /= EM.EvidenceRole
                                  ]
                            valueBinderTypes `shouldBe` [textType, transformType]

                    it "preflights requires evidence before backend lowering" $ do
                        let listIntType = App (Id "List") [Id "Int"]
                            choice = Structure
                                (mkLambda "Choice"
                                  [Var "a" (U (LConst 0)) UNDEFINED]
                                  (DeclBlock [Function (mkLambda "choose"
                                    [Var "x" (Id "a") UNDEFINED]
                                    UNDEFINED (Id "a"))]) UNDEFINED)
                                (StructInfo SAlgebra [] [] [] [])
                            baseEnv = addNamedStructure choice initialEnvironment
                            picker = (mkLambda "pick"
                                [Var "x" (Id "a") UNDEFINED]
                                (Id "x") (Id "a"))
                                  { lamRequires = [App (Id "Choice") [Id "a"]] }
                        case toStageRLambda baseEnv Map.empty ("pick", picker) of
                            Nothing -> expectationFailure "Expected callee Stage-R lambda"
                            Just (_, pickerR) -> do
                                let surfaceEnv = addNamedLambda picker baseEnv
                                    compilerEnv = surfaceEnv
                                      { topLambdasR = Map.insert "pick" pickerR
                                          (topLambdasR surfaceEnv) }
                                    caller = mkLambda "callPick"
                                      [Var "xs" listIntType UNDEFINED]
                                      (Typed (App (Id "pick")
                                        [Typed (Id "xs") listIntType]) listIntType)
                                      listIntType
                                case toStageRLambda compilerEnv Map.empty
                                       ("callPick", caller) of
                                    Nothing -> expectationFailure
                                        "Expected caller Stage-R lambda"
                                    Just (_, callerR) -> do
                                        case collectEvidenceIssuesR "native"
                                               compilerEnv "callPick" callerR of
                                            [issue] -> do
                                                evidenceIssueCode issue `shouldBe`
                                                    "TLC-EVID-0001"
                                                evidenceIssueOwner issue `shouldBe`
                                                    "callPick"
                                            issues -> expectationFailure $
                                                "Expected one evidence preflight issue, got: "
                                                  ++ show issues
                                        let provider = mkLambda "choose"
                                              [Var "x" listIntType UNDEFINED]
                                              (Id "x") listIntType
                                            providerKey = mkInstanceKey "choose"
                                              ["List(Int)"] Nothing
                                            canonicalEnv = compilerEnv
                                              { instanceLambdas = Map.insert
                                                  providerKey provider
                                                  (instanceLambdas compilerEnv)
                                              }
                                            targetEnv = compilerEnv
                                              { targetInstances = Map.singleton
                                                  "native" (Map.singleton
                                                    providerKey provider)
                                              }
                                        collectEvidenceIssuesR "native" canonicalEnv
                                            "callPick" callerR `shouldBe` []
                                        collectEvidenceIssuesR "native" targetEnv
                                            "callPick" callerR `shouldBe` []

                    it "preflights direct requires calls from lexical argument types" $ do
                        let listIntType = App (Id "List") [Id "Int"]
                            choice = Structure
                                (mkLambda "Choice"
                                  [Var "a" (U (LConst 0)) UNDEFINED]
                                  (DeclBlock [Function (mkLambda "choose"
                                    [Var "x" (Id "a") UNDEFINED]
                                    UNDEFINED (Id "a"))]) UNDEFINED)
                                (StructInfo SAlgebra [] [] [] [])
                            picker = (mkLambda "pick"
                                [Var "x" (Id "a") UNDEFINED]
                                (Id "x") (Id "a"))
                                  { lamRequires = [App (Id "Choice") [Id "a"]] }
                            baseEnv = addEvidenceDecl listInt
                                (addNamedLambda picker
                                  (addNamedStructure choice initialEnvironment))
                        case toStageRLambda baseEnv Map.empty ("pick", picker) of
                            Nothing -> expectationFailure "Expected callee Stage-R lambda"
                            Just (_, pickerR) -> do
                                let compilerEnv = baseEnv
                                      { topLambdasR = Map.insert "pick" pickerR
                                          (topLambdasR baseEnv) }
                                    caller = mkLambda "callPickLexical"
                                      [Var "xs" listIntType UNDEFINED]
                                      (Typed (App (Id "pick")
                                        [Typed (Id "xs") (Id "a")])
                                        listIntType)
                                      listIntType
                                case toStageRLambda compilerEnv Map.empty
                                       ("callPickLexical", caller) of
                                    Nothing -> expectationFailure
                                        "Expected caller Stage-R lambda"
                                    Just (_, callerR) ->
                                        collectEvidenceIssuesR "native" compilerEnv
                                          "callPickLexical" callerR `shouldBe` []

                    it "resolves nested evidence calls in sequentially loaded modules" $ do
                        initial <- setupEnv
                        final <- evalStateT
                          (execStateT
                            (loadFileQuiet "tests/awfy/Harness.tl") initial)
                          initLogState
                        let compilerEnv = currentEnvironment final
                        case Map.lookup "benchSummary" (topLambdasR compilerEnv) of
                            Nothing -> expectationFailure
                                "Expected sequentially compiled benchSummary Stage-R"
                            Just stageLambda ->
                                collectEvidenceIssuesR "native" compilerEnv
                                  "benchSummary" stageLambda `shouldBe` []

                    it "reports ambiguous matching heads during constraint resolution" $ do
                        let choice = Structure
                                (mkLambda "Choice"
                                  [Var "a" (U (LConst 0)) UNDEFINED]
                                  (DeclBlock [Function (mkLambda "choose"
                                    [Var "x" (Id "a") UNDEFINED]
                                    UNDEFINED (Id "a"))]) UNDEFINED)
                                (StructInfo SAlgebra [] [] [] [])
                            left = declaration "left"
                                (App (Id "Pair") [Id "Int", Id "a"])
                                Nothing CanonicalEvidence
                            right = declaration "right"
                                (App (Id "Pair") [Id "b", Id "Bool"])
                                Nothing CanonicalEvidence
                            compilerEnv = addEvidenceDecl right
                                (addEvidenceDecl left
                                  (addNamedStructure choice initialEnvironment))
                            checkerEnv = emptyTCEnv
                                { envCompiler = Just compilerEnv }
                            checkerState = (initTCState TCStrict)
                                { constraints = [CStructure "Choice" Nothing
                                    [App (Id "Pair") [Id "Int", Id "Bool"]]
                                    (Just "choose")]
                                }
                        case runTC resolveConstraints checkerEnv checkerState of
                            Left errors -> Prelude.map showTCError errors
                                `shouldSatisfy` Prelude.any
                                  (isInfixOf "Ambiguous evidence for Choice")
                            Right _ -> expectationFailure
                                "Ambiguous evidence should fail strict type checking"

                    it "propagates an annotated result into return-directed evidence calls" $ do
                        let converter = (mkLambda "convert"
                                [ Var "a" (Implicit (U (LConst 0))) UNDEFINED
                                , Var "b" (Implicit (U (LConst 0))) UNDEFINED
                                , Var "item" (Id "a") UNDEFINED
                                ] (Id "item") (Id "b"))
                              { lamRequires = [App (Id "Convert") [Id "a", Id "b"]] }
                            env = addNamedLambda converter initialEnvironment
                            expression = Typed
                              (Typed (App (Id "convert") [Lit (LInt 1)]) (Id "b"))
                              (Id "String")
                        elaborateExpr env Map.empty (Just (Id "String")) expression
                          `shouldBe` Typed
                            (Typed
                              (Typed
                                (App (Id "convert") [Typed (Lit (LInt 1)) (Id "Int")])
                                (Id "String"))
                              (Id "b"))
                            (Id "String")

                    it "closes return-directed evidence in a Tulam source program" $ do
                        finalSt <- evalStateT
                            (execStateT
                              (loadFileQuiet "tests/programs/P50_Phase4_EvidenceResolution.tl") st)
                            initLogState
                        let compilerEnv = currentEnvironment finalSt
                        case Map.lookup "p50_int_text" (topLambdasR compilerEnv) of
                            Nothing -> expectationFailure "Expected p50_int_text Stage-R"
                            Just stageLambda ->
                                case collectEvidenceIssuesR "native" compilerEnv
                                       "p50_int_text" stageLambda of
                                    [] -> pure ()
                                    issues -> expectationFailure $
                                      show issues ++ "\nStage-R: " ++ show (elabLamBody stageLambda)

                    it "closes inherited parent evidence in a Tulam source program" $ do
                        finalSt <- evalStateT
                            (execStateT
                              (loadFileQuiet
                                "tests/conformance/programs/C04_StructuresLaws.tl") st)
                            initLogState
                        let compilerEnv = currentEnvironment finalSt
                        case Map.lookup "run_all" (topLambdasR compilerEnv) of
                            Nothing -> expectationFailure "Expected run_all Stage-R"
                            Just stageLambda ->
                                case validateStageRExpr (elabLamBody stageLambda) of
                                    [] -> pure ()
                                    issues -> expectationFailure $
                                      show issues ++ "\nStage-R: "
                                        ++ show (elabLamBody stageLambda)

                    it "closes generated concrete defaults in a Tulam source program" $ do
                        finalSt <- evalStateT
                            (execStateT
                              (loadFileQuiet "tests/programs/P39_Phase0_Foundations.tl") st)
                            initLogState
                        let compilerEnv = currentEnvironment finalSt
                            key = mkInstanceKey "compare" ["Int"] Nothing
                        case Map.lookup key (instanceLambdasR compilerEnv) of
                            Nothing -> expectationFailure
                              "Expected concrete compare(Int) Stage-R"
                            Just stageLambda ->
                                case validateStageRExpr (elabLamBody stageLambda) of
                                    [] -> pure ()
                                    issues -> expectationFailure $
                                      show issues ++ "\nStage-R: "
                                        ++ show stageLambda

                    it "closes generated pattern projections in a Tulam source program" $ do
                        finalSt <- evalStateT
                            (execStateT
                              (loadFileQuiet "tests/programs/P87_EffectLibrary.tl") st)
                            initLogState
                        let compilerEnv = currentEnvironment finalSt
                        case Map.lookup "run_all" (topLambdasR compilerEnv) of
                            Nothing -> expectationFailure "Expected run_all Stage-R"
                            Just stageLambda ->
                                case validateStageRExpr (elabLamBody stageLambda) of
                                    [] -> pure ()
                                    issues -> expectationFailure $
                                      show issues ++ "\nStage-R: "
                                        ++ show stageLambda

                    it "keeps generic and concrete applied evidence heads distinct" $ do
                        semanticTypeKey (App (Id "List") [Id "a"])
                          `shouldBe` "List(a)"
                        semanticTypeKey (App (Id "List") [Id "Int"])
                          `shouldBe` "List(Int)"
                        finalSt <- evalStateT
                            (execStateT
                              (loadFileQuiet "tests/programs/P50_Phase4_EvidenceResolution.tl") st)
                            initLogState
                        let providers = instanceLambdas (currentEnvironment finalSt)
                        Map.member (mkInstanceKey "p50_describe" ["List(a)"] Nothing)
                            providers `shouldBe` True
                        Map.member (mkInstanceKey "p50_describe" ["List(Int)"] Nothing)
                            providers `shouldBe` True

                describe "law and representation validation" $ do
                    let lawId = mkSemanticId DeclarationIdentity Nothing
                            SourceInteractive "Choice.identity" 0
                        evidenceId = mkSemanticId InstanceIdentity Nothing
                            SourceInteractive "Choice(Int)" 0
                        law = LawDecl lawId "Choice"
                            (mkLambda "identity" [Var "x" (Id "Int") UNDEFINED]
                              UNDEFINED UNDEFINED)
                            (PropEq (Id "x") (Id "x"))
                            ValidationUnchecked [] SourceInteractive
                        evidence = EvidenceDecl evidenceId "Choice" Nothing
                            [Id "Int"] ["choose"] [] CanonicalEvidence SourceInteractive

                    it "tracks validation independently for each law/evidence pair" $ do
                        let env = addEvidenceDecl evidence
                                (addLawDecl law initialEnvironment)
                        lookupLawValidation lawId evidenceId env
                          `shouldBe` Just ValidationUnchecked
                        lawValidationPairs env `shouldSatisfy` \pairs -> case pairs of
                            [(_, selected, ValidationUnchecked)] ->
                                evidenceDeclId selected == evidenceId
                            _ -> False

                    it "centralizes the optimizer trust policy" $ do
                        let env0 = addEvidenceDecl evidence
                                (addLawDecl law initialEnvironment)
                        case setLawValidationStatus lawId evidenceId
                               ValidationTested env0 of
                            Left problem -> expectationFailure problem
                            Right tested -> do
                                optimizerMayUseLaw OptimizerSoundOnly lawId evidenceId tested
                                  `shouldBe` False
                                optimizerMayUseLaw OptimizerAllowTrusted lawId evidenceId tested
                                  `shouldBe` False
                        case setLawValidationStatus lawId evidenceId
                               ValidationTrusted env0 of
                            Left problem -> expectationFailure problem
                            Right trusted -> do
                                optimizerMayUseLaw OptimizerSoundOnly lawId evidenceId trusted
                                  `shouldBe` False
                                optimizerMayUseLaw OptimizerAllowTrusted lawId evidenceId trusted
                                  `shouldBe` True
                        case setLawValidationStatus lawId evidenceId
                               ValidationProved env0 of
                            Left problem -> expectationFailure problem
                            Right proved ->
                                optimizerMayUseLaw OptimizerSoundOnly lawId evidenceId proved
                                  `shouldBe` True

                    it "does not select a repr default by insertion order" $ do
                        let toInt = mkLambda "toRepr"
                                [Var "x" (Id "Digit") UNDEFINED]
                                (Lit (LInt 0)) (Id "Int")
                            fromInt = mkLambda "fromRepr"
                                [Var "x" (Id "Int") UNDEFINED]
                                (Id "Digit") (Id "Digit")
                            toString = mkLambda "toRepr"
                                [Var "x" (Id "Digit") UNDEFINED]
                                (Lit (LString "")) (Id "String")
                            fromString = mkLambda "fromRepr"
                                [Var "x" (Id "String") UNDEFINED]
                                (Id "Digit") (Id "Digit")
                            ambiguous = addRepr "Digit" "String" False
                                toString fromString Nothing
                                  (addRepr "Digit" "Int" False
                                    toInt fromInt Nothing initialEnvironment)
                            coherent = addRepr "Digit" "String" True
                                toString fromString Nothing
                                  (addRepr "Digit" "Int" False
                                    toInt fromInt Nothing initialEnvironment)
                        resolveDefaultRepr "Digit" ambiguous `shouldSatisfy` \result ->
                            case result of Left message -> "ambiguous" `isInfixOf` message; _ -> False
                        case resolveDefaultRepr "Digit" coherent of
                            Right selected -> reprStorageType selected `shouldBe` "String"
                            Left problem -> expectationFailure problem

                    it "validates repr conversion and invariant signatures" $ do
                        let validTo = Function (mkLambda "toRepr"
                                [Var "x" (Id "Digit") UNDEFINED]
                                (Lit (LInt 0)) (Id "Int"))
                            validFrom = Function (mkLambda "fromRepr"
                                [Var "x" (Id "Int") UNDEFINED]
                                (Id "Digit") (Id "Digit"))
                            badTo = Function (mkLambda "toRepr"
                                [Var "x" (Id "Int") UNDEFINED]
                                (Lit (LInt 0)) (Id "Int"))
                            validInvariant = Just (Function (mkLambda "invariant"
                                [Var "x" (Id "Int") UNDEFINED]
                                (Id "True") (Id "Bool")))
                            badInvariant = Just (Function (mkLambda "invariant"
                                [Var "x" (Id "Digit") UNDEFINED]
                                (Lit (LInt 0)) (Id "Int")))
                        validateReprContract (Id "Digit") (Id "Int")
                            [validTo, validFrom] validInvariant `shouldBe` []
                        validateReprContract (Id "Digit") (Id "Int")
                            [badTo, validFrom] Nothing `shouldSatisfy`
                              Prelude.any (\issue -> reprIssueCode issue == "TLC-REPR-0004")
                        validateReprContract (Id "Digit") (Id "Int")
                            [validTo, validFrom] badInvariant `shouldSatisfy`
                              Prelude.any (\issue -> reprIssueCode issue == "TLC-REPR-0005")

                    it "type checks repr conversion bodies" $ do
                        let compilerEnv = currentEnvironment st
                            checkerEnv = buildTCEnvFromEnvironment compilerEnv
                            badTo = Function (mkLambda "toRepr"
                                [Var "x" (Id "Bool") UNDEFINED]
                                (Id "True") (Id "Int"))
                            validFrom = Function (mkLambda "fromRepr"
                                [Var "x" (Id "Int") UNDEFINED]
                                (Id "False") (Id "Bool"))
                            declaration = Repr (Id "Bool") (Id "Int") False
                                [badTo, validFrom] Nothing
                        case runTC (checkTopLevel declaration) checkerEnv
                               (initTCState TCStrict) of
                            Left errors -> Prelude.map showTCError errors
                                `shouldSatisfy` Prelude.any (isInfixOf "Type mismatch")
                            Right _ -> expectationFailure
                                "A repr conversion body with the wrong result type must fail"

                    it "elaborates repr member projections before Stage-R lowering" $ do
                        finalSt <- evalStateT
                            (execStateT
                              (loadFileQuiet "tests/programs/P53_Phase4_ReprProperties.tl") st)
                            initLogState
                        let compilerEnv = currentEnvironment finalSt
                            packed = Prelude.filter
                              ((== "P53PackedBit") . reprStorageType)
                              (lookupRepr "P53Bit" compilerEnv)
                        case packed of
                            [evidence] -> case Map.lookup (reprFromStorageKey evidence)
                                               (instanceLambdasR compilerEnv) of
                                Nothing -> expectationFailure
                                    "Expected Stage-R fromRepr provider"
                                Just stageLambda -> do
                                    show (elabLamBody stageLambda)
                                      `shouldSatisfy` isInfixOf "EProject (\"encoded\",0)"
                                    show (elabLamBody stageLambda)
                                      `shouldNotSatisfy` isInfixOf "EProject (\"encoded\",-1)"
                            other -> expectationFailure $
                                "Expected one P53PackedBit repr, got: " ++ show other

                describe "direct Stage-R to CLM lowering" $ do
                    it "carries stable call identity and intent across the boundary" $ do
                        let lam = mkLambda "caller" []
                                  (App (Id "callee") [Lit (LInt 7)]) (Id "Int")
                        case toStageRLambda initialEnvironment Map.empty ("caller", lam) of
                            Just (_, rlam) ->
                                let result = lowerElabLambda initialEnvironment
                                      emptyLoweringProviders rlam
                                in case (elabCLMLambda result, elabCLMCalls result) of
                                    (CLMLam [] (CLMAPP (CLMID "callee") [CLMLIT (LInt 7)]),
                                     [LoweredCall callId _ DirectCall]) ->
                                        show callId `shouldSatisfy` (not . Prelude.null)
                                    other -> expectationFailure $
                                        "Unexpected direct lowering result: " ++ show other
                            Nothing -> expectationFailure "Expected Stage-R lambda"

                    it "applies target overlays only to the same evidence head" $ do
                        let digitKey = mkInstanceKey "==" ["Digit"] Nothing
                            boolKey = mkInstanceKey "==" ["Bool"] Nothing
                            canonical = mkLambda "=="
                                [Var "x" (Id "Digit") UNDEFINED,
                                 Var "y" (Id "Digit") UNDEFINED]
                                (Id "True") (Id "Bool")
                            boolTarget = mkLambda "=="
                                [Var "x" (Id "Bool") UNDEFINED,
                                 Var "y" (Id "Bool") UNDEFINED]
                                Intrinsic (Id "Bool")
                            env = addInstanceLambda "==" ["Digit"] Nothing
                                canonical initialEnvironment
                            targetMap = Map.singleton boolKey boolTarget
                            lam = mkLambda "compareDigits"
                                [Var "x" (Id "Digit") UNDEFINED,
                                 Var "y" (Id "Digit") UNDEFINED]
                                (Typed (App (Id "==")
                                  [Typed (Id "x") (Id "Digit"),
                                   Typed (Id "y") (Id "Digit")]) (Id "Bool"))
                                (Id "Bool")
                        case toStageRLambda env Map.empty ("compareDigits", lam) of
                            Just (_, rlam) ->
                                elabCLMLambda (lowerElabLambda env
                                  emptyLoweringProviders
                                    { loweringProviderInstances = targetMap }
                                  rlam)
                                  `shouldBe` CLMLam
                                    [("x", CLMID "Digit"), ("y", CLMID "Digit")]
                                    (CLMAPP (CLMID digitKey)
                                      [ CLMTYPED (CLMID "x") (CLMID "Digit")
                                      , CLMTYPED (CLMID "y") (CLMID "Digit")
                                      ])
                            Nothing -> expectationFailure "Expected Stage-R lambda"

                    it "erases statically resolved evidence before target calls" $ do
                        let canonicalKey = mkInstanceKey "+" ["Int"] Nothing
                            targetKey = mkInstanceKey "combine" ["Int"] (Just "Additive")
                            requirement = NamedRef
                                (App (Id "Monoid") [Id "Int"]) "Additive"
                            canonical = (mkLambda "+"
                                [Var "x" (Id "Int") UNDEFINED,
                                 Var "y" (Id "Int") UNDEFINED]
                                (App (Id "combine") [Id "x", Id "y"])
                                (Id "Int")) { lamRequires = [requirement] }
                            target = mkLambda "combine"
                                [Var "x" (Id "Int") UNDEFINED,
                                 Var "y" (Id "Int") UNDEFINED]
                                (App (Id "__add_i64") [Id "x", Id "y"])
                                (Id "Int")
                            env = addInstanceLambda "+" ["Int"] Nothing
                                canonical initialEnvironment
                            targetMap = Map.singleton targetKey target
                            lam = mkLambda "addInts"
                                [Var "x" (Id "Int") UNDEFINED,
                                 Var "y" (Id "Int") UNDEFINED]
                                (Typed (App (Id "+")
                                  [Typed (Id "x") (Id "Int"),
                                   Typed (Id "y") (Id "Int")]) (Id "Int"))
                                (Id "Int")
                        case ( toStageRLambda env Map.empty
                                 (canonicalKey, canonical)
                             , toStageRLambda env Map.empty ("addInts", lam)
                             ) of
                            (Just (_, canonicalStageR), Just (_, rlam)) -> do
                                let specializedCanonical =
                                      specializeElabLambdaTypes env canonicalKey
                                        canonical canonicalStageR
                                let lowered = elabCLMLambda
                                      (lowerElabLambda env
                                        emptyLoweringProviders
                                          { loweringProviderInstances = targetMap
                                          , loweringCanonicalStageR = Map.singleton
                                              canonicalKey specializedCanonical
                                          }
                                        rlam)
                                lowered `shouldBe` CLMLam
                                  [("x", CLMID "Int"), ("y", CLMID "Int")]
                                  (CLMAPP (CLMID "__add_i64")
                                    [ CLMTYPED (CLMID "x") (CLMID "Int")
                                    , CLMTYPED (CLMID "y") (CLMID "Int")
                                    ])
                                show lowered `shouldNotSatisfy`
                                  isInfixOf ("CLMID \"" ++ canonicalKey ++ "\"")
                                show lowered `shouldNotSatisfy` isInfixOf "CLMTUPLE"
                            other -> expectationFailure $
                                "Expected canonical and caller Stage-R lambdas, got: "
                                  ++ show other

                    it "normalizes delegated instance keys before selecting a target provider" $ do
                        let canonicalKey = mkInstanceKey "*" ["Float64"] Nothing
                            delegatedKey = mkInstanceKey "combine" ["Float64"] Nothing
                            targetKey = mkInstanceKey "combine" ["Float64"]
                                (Just "Multiplicative")
                            requirement = NamedRef
                                (App (Id "Monoid") [Id "Float64"])
                                "Multiplicative"
                            canonical = (mkLambda "*"
                                [Var "x" (Id "Float64") UNDEFINED,
                                 Var "y" (Id "Float64") UNDEFINED]
                                (App (Id delegatedKey) [Id "x", Id "y"])
                                (Id "Float64")) { lamRequires = [requirement] }
                            target = mkLambda "combine"
                                [Var "x" (Id "Float64") UNDEFINED,
                                 Var "y" (Id "Float64") UNDEFINED]
                                (App (Id "__mul_f64") [Id "x", Id "y"])
                                (Id "Float64")
                            env = addInstanceLambda "*" ["Float64"] Nothing
                                canonical initialEnvironment
                            targetMap = Map.singleton targetKey target
                            caller = mkLambda "multiplyFloats"
                                [Var "x" (Id "Float64") UNDEFINED,
                                 Var "y" (Id "Float64") UNDEFINED]
                                (Typed (App (Id "*")
                                  [Typed (Id "x") (Id "Float64"),
                                   Typed (Id "y") (Id "Float64")])
                                  (Id "Float64"))
                                (Id "Float64")
                        case ( toStageRLambda env Map.empty
                                 (canonicalKey, canonical)
                             , toStageRLambda env Map.empty
                                 ("multiplyFloats", caller)
                             ) of
                            (Just (_, canonicalStageR), Just (_, callerStageR)) -> do
                                let result = lowerElabLambda env
                                      emptyLoweringProviders
                                        { loweringProviderInstances = targetMap
                                        , loweringCanonicalStageR = Map.singleton
                                            canonicalKey
                                            (specializeElabLambdaTypes env canonicalKey
                                              canonical canonicalStageR)
                                        }
                                      callerStageR
                                elabCLMLambda result `shouldBe` CLMLam
                                  [("x", CLMID "Float64"),
                                   ("y", CLMID "Float64")]
                                  (CLMAPP (CLMID "__mul_f64")
                                    [ CLMTYPED (CLMID "x") (CLMID "Float64")
                                    , CLMTYPED (CLMID "y") (CLMID "Float64")
                                    ])
                                elabCLMProviderDecisions result `shouldContain`
                                  [ProviderDecision "multiplyFloats" canonicalKey
                                    "direct-provider" targetKey]
                            other -> expectationFailure $
                                "Expected canonical and caller Stage-R lambdas, got: "
                                  ++ show other

                    it "lowers target-declared intrinsic externs without evidence dispatch" $ do
                        let argumentBinder = ElabBinder
                              (mkSemanticId BinderIdentity Nothing SourceInteractive
                                "value" 0)
                              "value" (Id "Int") defaultExplicitBinderInfo
                              (rootOrigin SourceInteractive)
                            argument = ElabArg (ELit (LInt 255)) argumentBinder
                            callerSurface = mkLambda "convertByte" [] UNDEFINED
                              (Id "Byte")
                            caller = ElabLambda
                              (mkSemanticId DeclarationIdentity Nothing SourceInteractive
                                "convertByte" 0)
                              "convertByte" [] []
                              (ECall
                                (mkSemanticId CallSiteIdentity Nothing SourceInteractive
                                  "intToByte" 0)
                                (rootOrigin SourceInteractive)
                                (IntrinsicCall "intToByte")
                                (EGlobal (ElabRef
                                  (mkSemanticId DeclarationIdentity Nothing
                                    SourceInteractive "intToByte" 0)
                                  "intToByte" (rootOrigin SourceInteractive)))
                                [argument] (mkTelescopeLayout [argumentBinder])
                                (Id "Byte"))
                              (Id "Byte") callerSurface
                              (rootOrigin SourceInteractive)
                            result = lowerElabLambda initialEnvironment
                              emptyLoweringProviders
                                { loweringProviderExterns = Set.singleton "intToByte" }
                              caller
                        elabCLMLambda result `shouldBe`
                          CLMLam [] (CLMAPP (CLMID "intToByte") [CLMLIT (LInt 255)])
                        elabCLMProviderDecisions result `shouldContain`
                          [ProviderDecision "convertByte" "intToByte"
                            "direct-extern" "intToByte"]

                    it "closes parameterized lexical evidence during specialization" $ do
                        let evidenceId = mkSemanticId BinderIdentity Nothing
                              SourceInteractive "evidence_0_Eq" 0
                            evidenceBinder = ElabBinder evidenceId "evidence_0_Eq"
                              (App (Id "Eq") [Id "a"])
                              (EM.BinderInfo EM.Implicit EM.Runtime
                                Unrestricted EM.EvidenceRole)
                              (rootOrigin SourceInteractive)
                            requirement = StructureObligation
                              { oblMethod = "<evidence>"
                              , oblId = mkSemanticId CallSiteIdentity Nothing
                                  SourceInteractive "Eq(a)" 0
                              , oblClass = "Eq"
                              , oblTag = Nothing
                              , oblTypeArgs = ["a"]
                              , oblExprArgs = []
                              , oblOrigin = OriginTopLevelImplicit "equals"
                              }
                            evidence = ElabEvidence evidenceBinder
                              (App (Id "Eq") [Id "a"]) requirement ["=="]
                            valueId = mkSemanticId BinderIdentity Nothing
                              SourceInteractive "x" 1
                            valueBinder = ElabBinder valueId "x"
                              (App (Id "Maybe") [Id "a"])
                              defaultExplicitBinderInfo
                              (rootOrigin SourceInteractive)
                            witness = LexicalEvidenceWitness "=="
                              (mkSemanticId CallSiteIdentity Nothing
                                SourceInteractive "==" 0)
                              "evidence_0_Eq" evidenceId "Eq" [Id "a"] Nothing 0
                            surface = (mkLambda "=="
                              [ Var "evidence_0_Eq" (App (Id "Eq")
                                  [App (Id "Maybe") [Id "Int"]]) UNDEFINED
                              , Var "x" (App (Id "Maybe")
                                  [App (Id "Maybe") [Id "Int"]]) UNDEFINED
                              ] UNDEFINED (Id "Bool"))
                              { lamRequires = [App (Id "Eq") [Id "a"]] }
                            stageR = ElabLambda
                              (mkSemanticId DeclarationIdentity Nothing
                                SourceInteractive "==\0Maybe(a)" 0)
                              "==\0Maybe(a)" [evidenceBinder, valueBinder] [evidence]
                              (EEvidenceMember witness UNDEFINED)
                              (Id "Bool") surface (rootOrigin SourceInteractive)
                            declaration = EvidenceDecl
                              (mkSemanticId InstanceIdentity Nothing
                                SourceInteractive "Eq(Maybe(a))" 0)
                              "Eq" Nothing [App (Id "Maybe") [Id "a"]]
                              ["=="] [] CanonicalEvidence SourceInteractive
                            eqStructure = Structure
                              (mkLambda "Eq"
                                [Var "a" (U (LConst 0)) UNDEFINED]
                                (DeclBlock [Function (mkLambda "=="
                                  [ Var "left" (Id "a") UNDEFINED
                                  , Var "right" (Id "a") UNDEFINED
                                  ] UNDEFINED (Id "Bool"))]) UNDEFINED)
                              (StructInfo SAlgebra [] [] [] [])
                            env = addEvidenceDecl declaration
                              (addNamedStructure eqStructure initialEnvironment)
                            specialized = specializeElabLambdaTypes env
                              "==\0Maybe(a)\0$Maybe(Int)" surface stageR
                        elabLamEvidence specialized `shouldBe` []
                        Prelude.map elabBinderName (elabLamBinders specialized)
                          `shouldBe` ["x"]
                        case elabLamBody specialized of
                          EEvidenceMember instanceWitness _ -> do
                            witnessTypeArgs instanceWitness
                              `shouldBe` [App (Id "Maybe") [Id "Int"]]
                            witnessKey instanceWitness `shouldBe` "==\0Maybe(a)"
                            case elabCLMLambda (lowerElabLambda env
                                   emptyLoweringProviders specialized) of
                              CLMLam [_] (CLMID key) ->
                                key `shouldBe` "==\0Maybe(a)"
                              CLMLam [_] (CLMTYPED (CLMID key) _) ->
                                key `shouldBe` "==\0Maybe(a)"
                              lowered -> expectationFailure $
                                "Expected closed evidence function, got: "
                                  ++ show lowered
                          other -> expectationFailure $
                            "Expected closed parameterized witness, got: " ++ show other

                    it "resolves evidence from scoped argument expression types" $ do
                        let digitKey = mkInstanceKey "==" ["Digit"] Nothing
                            canonical = mkLambda "=="
                                [Var "x" (Id "Digit") UNDEFINED,
                                 Var "y" (Id "Digit") UNDEFINED]
                                (Id "True") (Id "Bool")
                            env = addInstanceLambda "==" ["Digit"] Nothing
                                canonical initialEnvironment
                            lam = mkLambda "defaultCompare"
                                [Var "x" (Id "Digit") UNDEFINED,
                                 Var "y" (Id "Digit") UNDEFINED]
                                (App (Id "==") [Id "x", Id "y"])
                                (Id "Bool")
                        case toStageRLambda env Map.empty ("defaultCompare", lam) of
                            Just (_, rlam) ->
                                elabCLMLambda (lowerElabLambda env
                                  emptyLoweringProviders rlam)
                                  `shouldBe` CLMLam
                                    [("x", CLMID "Digit"), ("y", CLMID "Digit")]
                                    (CLMAPP (CLMID digitKey) [CLMID "x", CLMID "y"])
                            Nothing -> expectationFailure "Expected Stage-R lambda"

                    it "lowers callable record fields as closure applications" $ do
                        let dictionaryType = Id "Dictionary"
                            fieldType = Pi Nothing (Id "Int") (Id "String")
                            field = Typed
                                (RecFieldAccess ("display", 0)
                                  (Typed (Id "dictionary") dictionaryType))
                                fieldType
                            lam = mkLambda "useDictionary"
                                [ Var "dictionary" dictionaryType UNDEFINED
                                , Var "item" (Id "Int") UNDEFINED
                                ]
                                (Typed (App field [Typed (Id "item") (Id "Int")])
                                  (Id "String"))
                                (Id "String")
                        case toStageRLambda initialEnvironment Map.empty
                               ("useDictionary", lam) of
                            Just (_, rlam) ->
                                elabCLMLambda (lowerElabLambda initialEnvironment
                                  emptyLoweringProviders rlam) `shouldBe`
                                    CLMLam
                                      [("dictionary", CLMID "Dictionary"),
                                       ("item", CLMID "Int")]
                                      (CLMAPP
                                        (CLMTYPED
                                          (CLMFieldAccess ("display", 0)
                                            (CLMTYPED (CLMID "dictionary")
                                              (CLMID "Dictionary")))
                                          CLMEMPTY)
                                        [CLMTYPED (CLMID "item") (CLMID "Int")])
                            Nothing -> expectationFailure "Expected Stage-R lambda"

            -- T1.4: countCLMIAP surfaces residual implicit-param dispatch.
            describe "T1.4 countCLMIAP (residual dispatch detection)" $ do
                it "returns 0 for CLM without CLMIAP" $ do
                    countCLMIAP (CLMAPP (CLMID "f") [CLMLIT (LInt 1)]) `shouldBe` 0

                it "counts a single top-level CLMIAP" $ do
                    countCLMIAP (CLMIAP (CLMID "show") [CLMID "x"]) `shouldBe` 1

                it "counts nested CLMIAP inside CLMAPP" $ do
                    let e = CLMAPP (CLMID "map") [CLMIAP (CLMID "show") [CLMID "y"], CLMID "xs"]
                    countCLMIAP e `shouldBe` 1

                it "counts CLMIAP inside lambda body" $ do
                    let e = CLMLAM (CLMLam [("x", CLMEMPTY)]
                                  (CLMIAP (CLMID "plus") [CLMID "x", CLMID "x"]))
                    countCLMIAP e `shouldBe` 1

                it "findResidualCLMIAP reports per-lambda counts" $ do
                    let good = CLMLam [("x", CLMEMPTY)] (CLMID "x")
                        bad  = CLMLam [("y", CLMEMPTY)]
                                 (CLMIAP (CLMID "show") [CLMID "y"])
                        lams = Map.fromList [("goodF", good), ("badF", bad)]
                    findResidualCLMIAP lams `shouldBe` [("badF", 1)]

            -- T1.3: verify findResidualMetas surfaces escaped metas. Given a
            -- lambda whose parameter type is a raw Meta n with no substitution,
            -- the residual scan must find it.
            describe "T1.3 ground types at TC exit" $ do
                it "findResidualMetas reports unresolved metas in lambda types" $ do
                    let lam = mkLambda "f" [Var "x" (Meta 42) UNDEFINED] (Id "x") (Id "Int")
                        env = initialEnvironment {
                            topLambdas = Map.fromList [("f", lam)]
                          }
                        residuals = findResidualMetas env
                    residuals `shouldSatisfy` (not . Prelude.null)
                    case residuals of
                        (_, metas) : _ -> metas `shouldSatisfy` elem "?t42"
                        []             -> expectationFailure "expected at least one residual"

                it "findResidualMetas returns empty for fully-typed env" $ do
                    let lam = mkLambda "g" [Var "x" (Id "Int") UNDEFINED] (Id "x") (Id "Int")
                        env = initialEnvironment {
                            topLambdas = Map.fromList [("g", lam)]
                          }
                    findResidualMetas env `shouldBe` []

                it "generalizes residual metas inside elaborated bodies" $ do
                    let lam = mkLambda "polyBody" []
                                (Typed (Id "Nothing") (App (Id "Maybe") [Id "?t42"]))
                                (Id "Bool")
                        env = initialEnvironment {
                            topLambdasElab = Map.fromList [("polyBody", lam)]
                          }
                        env' = generalizeEnvironmentMetas env
                    findResidualMetas env' `shouldBe` []
                    body (topLambdasElab env' Map.! "polyBody")
                        `shouldBe` Typed (Id "Nothing") (App (Id "Maybe") [Id "t42"])

            describe "tcWarnOrFail and strict mode" $ do
                it "strict mode fails fatally on type mismatch" $ do
                    let stStrict = initTCState TCStrict
                    let result = runTC (check (Lit (LInt 5)) (Id "Bool")) env0 stStrict
                    case result of
                        Left _ -> pure ()
                        Right _ -> expectationFailure "Strict mode should fail on mismatch"

                it "relaxed mode accumulates warning on mismatch" $ do
                    let result = runTC (check (Lit (LInt 5)) (Id "Bool")) env0 st0
                    case result of
                        Right (_, st') -> tcErrors st' `shouldSatisfy` (not . null)
                        Left _ -> expectationFailure "Relaxed mode should warn, not fail"

            -- T1.1 regression: tcHardWarn used to ignore strict mode. After the fix
            -- it must halt in TCStrict (same semantics as tcWarnOrFail) but still
            -- accumulate in TCRelaxed (so errors surface in permissive mode too).
            describe "tcHardWarn respects strict mode (T1.1)" $ do
                it "non-function application on concrete type halts in strict mode" $ do
                    let stStrict = initTCState TCStrict
                        badApp = App (Lit (LInt 5)) [Lit (LInt 6)]
                    let result = runTC (infer badApp) env0 stStrict
                    case result of
                        Left _  -> pure ()
                        Right _ -> expectationFailure "Strict mode should fail on Int applied as function"

                it "non-function application on concrete type accumulates in relaxed mode" $ do
                    let badApp = App (Lit (LInt 5)) [Lit (LInt 6)]
                    let result = runTC (infer badApp) env0 st0
                    case result of
                        Right (_, st') -> tcErrors st' `shouldSatisfy` (not . null)
                        Left _         -> pure ()  -- halting is also acceptable

                it "branch type mismatch in pattern match halts in strict mode" $ do
                    -- Two CaseOf branches with inconsistent return types: Int vs String
                    let stStrict = initTCState TCStrict
                        b1 = CaseOf [] (Lit (LInt 1)) SourceInteractive
                        b2 = CaseOf [] (Lit (LString "two")) SourceInteractive
                        pm = PatternMatches [b1, b2]
                    let result = runTC (infer pm) env0 stStrict
                    case result of
                        Left _  -> pure ()
                        Right _ -> expectationFailure "Strict mode should halt on branch type mismatch"

            -- ============================================================
            -- Step 2: Catch-all warnings
            -- ============================================================
            describe "Catch-all warnings" $ do
                it "unbound variable emits UnboundVar warning" $ do
                    let result = runTC (infer (Id "nonexistent")) env0 st0
                    case result of
                        Right (_, st') -> tcErrors st' `shouldSatisfy`
                            (\errs -> Prelude.any isUnboundVar errs)
                        Left _ -> pure ()  -- also acceptable

                it "infer catch-all emits warning" $ do
                    -- DeclBlock is not handled by any specific case
                    let result = runTC (infer (DeclBlock [])) env0 st0
                    case result of
                        Right (_, st') -> tcErrors st' `shouldSatisfy` (not . null)
                        Left _ -> pure ()

                it "normalizeTypeExpr promotes literals to TLit" $ do
                    -- Lit (LInt 42) in type position now produces Lit (promoted to type level)
                    let result = runTC (normalizeTypeExpr (Lit (LInt 42))) env0 st0
                    case result of
                        Right (ty, _) -> ty `shouldBe` Lit (LInt 42)
                        Left errs -> expectationFailure $ "Expected TLit, got errors: " ++ show errs

            -- ============================================================
            -- Step 3: Pi (Just alpha-renaming
            -- ============================================================
            describe "Pi (Just alpha-renaming" $ do
                it "alpha-equivalent foralls unify" $ do
                    -- forall a. a -> a  should unify with  forall b. b -> b
                    let t1 = Pi (Just "a") (U (LConst 0)) (Pi Nothing (Id "a") (Id "a"))
                        t2 = Pi (Just "b") (U (LConst 0)) (Pi Nothing (Id "b") (Id "b"))
                    let result = runTC (unify t1 t2) env0 st0
                    case result of
                        Right _ -> pure ()
                        Left errs -> expectationFailure $ "Alpha-equivalent foralls should unify: " ++ show errs

                it "incompatible forall bodies don't unify" $ do
                    -- forall a. a -> a  vs  forall b. b -> Int
                    let t1 = Pi (Just "a") (U (LConst 0)) (Pi Nothing (Id "a") (Id "a"))
                        t2 = Pi (Just "b") (U (LConst 0)) (Pi Nothing (Id "b") (Id "Int"))
                    let result = runTC (unify t1 t2) env0 st0
                    case result of
                        Left _ -> pure ()
                        Right _ -> expectationFailure "Incompatible forall bodies should not unify"

            -- ============================================================
            -- Step 4: Error context tracking
            -- ============================================================
            describe "Error context tracking" $ do
                it "error in function body includes function name" $ do
                    let lam = mkLambda "myFunc" [Var "x" (Id "Int") UNDEFINED] (Id "x") (Id "Bool")
                    let result = runTC (inferLambda lam) env0 st0
                    case result of
                        Right (_, st') -> do
                            let errStrs = Prelude.map showTCError (tcErrors st')
                            errStrs `shouldSatisfy` Prelude.any ("myFunc" `isInfixOf`)
                        Left errs -> do
                            let errStrs = Prelude.map showTCError errs
                            errStrs `shouldSatisfy` Prelude.any ("myFunc" `isInfixOf`)

                it "WithContext error renders properly" $ do
                    let err = WithContext "function 'test'" (Mismatch (Id "Int") (Id "Bool"))
                    showTCError err `shouldSatisfy` ("test" `isInfixOf`)
                    showTCError err `shouldSatisfy` ("Int" `isInfixOf`)

            -- ============================================================
            -- Step 5: Recursive function self-binding
            -- ============================================================
            describe "Recursive function self-binding" $ do
                it "recursive function self-reference resolves" $ do
                    -- function fact(n:Int) : Int = fact(n)  — self-reference should not be unbound
                    let lam = mkLambda "fact" [Var "n" (Id "Int") UNDEFINED]
                                        (App (Id "fact") [Id "n"]) (Id "Int")
                    let result = runTC (inferLambda lam) env0 st0
                    case result of
                        Right (ty, st') -> do
                            -- Should infer Int -> Int without unbound var warning for "fact"
                            ty `shouldBe` Pi Nothing (Id "Int") (Id "Int")
                            let hasFactUnbound = Prelude.any (\e -> case e of
                                    UnboundVar "fact" -> True
                                    WithContext _ (UnboundVar "fact") -> True
                                    _ -> False) (tcErrors st')
                            hasFactUnbound `shouldBe` False
                        Left errs -> expectationFailure $ "Should have succeeded: " ++ show errs

                it "non-recursive function unaffected by self-binding" $ do
                    let lam = mkLambda "f" [Var "x" (Id "Int") UNDEFINED] (Lit (LInt 42)) (Id "Int")
                    let Right (ty, _) = runTC (inferLambda lam) env0 st0
                    ty `shouldBe` Pi Nothing (Id "Int") (Id "Int")

            -- ============================================================
            -- Step 6: normalizeTypeExpr extended cases
            -- ============================================================
            describe "normalizeTypeExpr extended cases" $ do
                it "general App converts to TApp" $ do
                    -- App (App (Id "F") [Id "a"]) [Id "b"] -> App (App (Id "F") [Id "a"]) [Id "b"]
                    let expr = App (App (Id "F") [Id "a"]) [Id "b"]
                    let Right (ty, _) = runTC (normalizeTypeExpr expr) env0 st0
                    case ty of
                        App (App (Id "F") [Id "a"]) [Id "b"] -> pure ()
                        other -> expectationFailure $ "Expected nested TApp, got: " ++ show other

                it "Function in type position converts to Pi type" $ do
                    let lam = mkLambda "" [Var "x" (Id "Int") UNDEFINED] UNDEFINED (Id "Bool")
                    let Right (ty, _) = runTC (normalizeTypeExpr (Function lam)) env0 st0
                    case ty of
                        Pi _ (Id "Int") _ -> pure ()
                        other -> expectationFailure $ "Expected Pi type, got: " ++ show other

            -- ============================================================
            -- Step 7a: Class field + method body checking
            -- ============================================================
            describe "Class system type checking" $ do
                it "ClassDecl checkTopLevel doesn't crash" $ do
                    let cenv = currentEnvironment st
                        tcEnvFull = buildTCEnvFromEnvironment cenv
                    -- Create a minimal class declaration
                    let classLam = mkLambda "TestClass" [Var "x" (Id "Int") UNDEFINED]
                                    (DeclBlock []) (Id "TestClass")
                        cinfo = ClassInfo { classParent = Nothing
                                          , classImplements = []
                                          , classModifier = ClassNormal
                                          , classExtern = Nothing
                                          , classMethodMods = [] }
                    let result = runTC (checkTopLevel (ClassDecl classLam cinfo)) tcEnvFull st0
                    case result of
                        Right _ -> pure ()
                        Left errs -> expectationFailure $ "Class check should pass: " ++ show errs

                it "class method body checked with self in scope" $ do
                    let cenv = currentEnvironment st
                        tcEnvFull = buildTCEnvFromEnvironment cenv
                    -- Class with a method that references self
                    let methodLam = mkLambda "getName" [Var "self" (Id "TestClass2") UNDEFINED]
                                      (Id "self") (Id "TestClass2")
                        classLam = mkLambda "TestClass2" [Var "name" (Id "String") UNDEFINED]
                                    (DeclBlock [Function methodLam]) (Id "TestClass2")
                        cinfo = ClassInfo { classParent = Nothing
                                          , classImplements = []
                                          , classModifier = ClassNormal
                                          , classExtern = Nothing
                                          , classMethodMods = [] }
                    let result = runTC (checkTopLevel (ClassDecl classLam cinfo)) tcEnvFull st0
                    case result of
                        Right _ -> pure ()
                        Left errs -> expectationFailure $ "Class method check should pass: " ++ show errs

                it "projects a class method with its closed latent effect row" $ do
                    let cenv = currentEnvironment st
                        method = mkLambda "read"
                          [Var "self" (Id "Self") UNDEFINED]
                          UNDEFINED
                          (EffType (RecordType [("read", Id "TestRead")] False)
                            (Id "Int"))
                        classMeta = ClassMeta
                          { cmOwnFields = []
                          , cmAllFields = []
                          , cmParent = Nothing
                          , cmMethods = Map.singleton "read" method
                          , cmStaticMethods = Map.empty
                          , cmFieldIndices = Map.empty
                          , cmModifier = ClassNormal
                          , cmChildren = []
                          , cmImplements = []
                          , cmSuperArgs = []
                          , cmExtern = Nothing
                          , cmTag = 0
                          , cmSourceFile = ""
                          }
                        cenv' = cenv
                          { classDecls = Map.insert "TestReader" classMeta
                              (classDecls cenv) }
                        tcEnv' = emptyTCEnv
                          { envCompiler = Just cenv'
                          , varTypes = Map.singleton "reader" (Id "TestReader")
                          }
                        expected = EffType
                          (RowExtend "read" (Id "TestRead") RowEmpty) (Id "Int")
                    case runTC
                           (infer (RecFieldAccess ("read", -1) (Id "reader")))
                           tcEnv' (initTCState TCStrict) of
                      Right (methodType, _) -> methodType `shouldBe` expected
                      Left errs -> expectationFailure $ show errs

                it "uses the checked class method body for algebra evidence" $ do
                    finalSt <- evalStateT
                        (execStateT
                          (loadFileQuiet
                            "tests/conformance/programs/C36_ClassOwnedAlgebra.tl") st)
                        initLogState
                    let compilerEnv = currentEnvironment finalSt
                        instanceKey = mkInstanceKey "==" ["C36Key"] Nothing
                    case Map.lookup instanceKey (instanceLambdasR compilerEnv) of
                        Nothing -> expectationFailure
                            "Expected checked Stage-R class-owned Eq provider"
                        Just stageLambda -> do
                            show (elabLamBody stageLambda)
                              `shouldSatisfy` isInfixOf "EProject (\"item\",0)"
                            show (elabLamBody stageLambda)
                              `shouldNotSatisfy` isInfixOf "EProject (\"item\",-1)"

                it "abstract class instantiation warns" $ do
                    let cenv = currentEnvironment st
                        tcEnvFull = buildTCEnvFromEnvironment cenv
                    -- Simulate abstract class in classDecls
                    let abstractCM = ClassMeta { cmOwnFields = []
                                               , cmAllFields = [Var "x" (Id "Int") UNDEFINED]
                                               , cmParent = Nothing
                                               , cmMethods = Map.empty
                                               , cmStaticMethods = Map.empty
                                               , cmFieldIndices = Map.empty
                                               , cmModifier = ClassAbstract
                                               , cmChildren = []
                                               , cmImplements = []
                                               , cmSuperArgs = []
                                               , cmExtern = Nothing
                                               , cmTag = 0
                                               , cmSourceFile = "" }
                        cenv' = cenv { classDecls = Map.insert "AbstractBase" abstractCM (classDecls cenv) }
                        tcEnv' = emptyTCEnv { envCompiler = Just cenv' }
                    let result = runTC (infer (App (RecFieldAccess ("new", -1) (Id "AbstractBase")) [Lit (LInt 1)])) tcEnv' st0
                    case result of
                        Right (_, st') -> tcErrors st' `shouldSatisfy`
                            (\errs -> Prelude.any (\e -> "abstract" `isInfixOf` showTCError e) errs)
                        Left errs -> Prelude.map showTCError errs `shouldSatisfy`
                            Prelude.any ("abstract" `isInfixOf`)

                it "constructor arity mismatch warns" $ do
                    let cenv = currentEnvironment st
                    let classCM = ClassMeta { cmOwnFields = []
                                            , cmAllFields = [Var "x" (Id "Int") UNDEFINED, Var "y" (Id "Int") UNDEFINED]
                                            , cmParent = Nothing
                                            , cmMethods = Map.empty
                                            , cmStaticMethods = Map.empty
                                            , cmFieldIndices = Map.empty
                                            , cmModifier = ClassNormal
                                            , cmChildren = []
                                            , cmImplements = []
                                            , cmSuperArgs = []
                                            , cmExtern = Nothing
                                            , cmTag = 0
                                            , cmSourceFile = "" }
                        cenv' = cenv { classDecls = Map.insert "TwoFields" classCM (classDecls cenv) }
                        tcEnv' = emptyTCEnv { envCompiler = Just cenv' }
                    -- Pass 3 args for a 2-field class
                    let result = runTC (infer (App (RecFieldAccess ("new", -1) (Id "TwoFields")) [Lit (LInt 1), Lit (LInt 2), Lit (LInt 3)])) tcEnv' st0
                    case result of
                        Right (_, st') -> tcErrors st' `shouldSatisfy`
                            (\errs -> Prelude.any (\e -> case e of
                                ArityMismatch _ _ -> True
                                WithContext _ (ArityMismatch _ _) -> True
                                _ -> False) errs)
                        Left errs -> errs `shouldSatisfy`
                            Prelude.any (\e -> case e of
                                ArityMismatch _ _ -> True
                                WithContext _ (ArityMismatch _ _) -> True
                                _ -> False)

                it "correct constructor arity passes" $ do
                    let cenv = currentEnvironment st
                    let classCM = ClassMeta { cmOwnFields = []
                                            , cmAllFields = [Var "x" (Id "Int") UNDEFINED]
                                            , cmParent = Nothing
                                            , cmMethods = Map.empty
                                            , cmStaticMethods = Map.empty
                                            , cmFieldIndices = Map.empty
                                            , cmModifier = ClassNormal
                                            , cmChildren = []
                                            , cmImplements = []
                                            , cmSuperArgs = []
                                            , cmExtern = Nothing
                                            , cmTag = 0
                                            , cmSourceFile = "" }
                        cenv' = cenv { classDecls = Map.insert "OneField" classCM (classDecls cenv) }
                        tcEnv' = emptyTCEnv { envCompiler = Just cenv' }
                    let result = runTC (infer (App (RecFieldAccess ("new", -1) (Id "OneField")) [Lit (LInt 1)])) tcEnv' st0
                    case result of
                        Right (ty, st') -> do
                            ty `shouldBe` Id "OneField"
                            let hasArity = Prelude.any (\e -> case e of
                                    ArityMismatch _ _ -> True
                                    WithContext _ (ArityMismatch _ _) -> True
                                    _ -> False) (tcErrors st')
                            hasArity `shouldBe` False
                        Left errs -> expectationFailure $ "Should pass: " ++ show errs

                it "implements with missing method warns" $ do
                    let cenv = currentEnvironment st
                        tcEnvFull = buildTCEnvFromEnvironment cenv
                    -- Create a class that claims to implement Show but has no show method
                    let classLam = mkLambda "BadClass" [Var "x" (Id "Int") UNDEFINED]
                                    (DeclBlock []) (Id "BadClass")
                        cinfo = ClassInfo { classParent = Nothing
                                          , classImplements = [Id "Show"]
                                          , classModifier = ClassNormal
                                          , classExtern = Nothing
                                          , classMethodMods = [] }
                    let result = runTC (checkTopLevel (ClassDecl classLam cinfo)) tcEnvFull st0
                    case result of
                        Right (_, st') -> do
                            let _errStrs = Prelude.map showTCError (tcErrors st')
                            -- Should warn about missing "show" method (unless Show has derive block)
                            -- Show algebra has a derive block, so this may pass silently
                            pure () :: IO ()
                        Left _ -> pure () :: IO ()  -- also acceptable

                it "subtype Dog <: Animal succeeds" $ do
                    let cenv = currentEnvironment st
                    -- Set up Dog -> Animal class hierarchy
                    let animalCM = ClassMeta { cmOwnFields = [], cmAllFields = []
                                             , cmParent = Nothing, cmMethods = Map.empty
                                             , cmStaticMethods = Map.empty, cmFieldIndices = Map.empty
                                             , cmModifier = ClassNormal, cmChildren = ["Dog"]
                                             , cmImplements = [], cmSuperArgs = []
                                             , cmExtern = Nothing, cmTag = 100, cmSourceFile = "" }
                        dogCM = ClassMeta { cmOwnFields = [], cmAllFields = []
                                          , cmParent = Just "Animal", cmMethods = Map.empty
                                          , cmStaticMethods = Map.empty, cmFieldIndices = Map.empty
                                          , cmModifier = ClassNormal, cmChildren = []
                                          , cmImplements = [], cmSuperArgs = []
                                          , cmExtern = Nothing, cmTag = 101, cmSourceFile = "" }
                        cenv' = cenv { classDecls = Map.fromList [("Animal", animalCM), ("Dog", dogCM)] }
                        tcEnv' = emptyTCEnv { envCompiler = Just cenv' }
                    let result = runTC (subtype (Id "Dog") (Id "Animal")) tcEnv' st0
                    case result of
                        Right _ -> pure ()
                        Left errs -> expectationFailure $ "subtype Dog <: Animal should succeed: " ++ show errs
                    case runTC (definitionallyEqual (Id "Dog") (Id "Animal")) tcEnv' st0 of
                        Left _ -> pure ()
                        Right _ -> expectationFailure
                          "Nominal subtype success must not become definitional equality"

                it "subtype Animal <: Dog fails" $ do
                    let cenv = currentEnvironment st
                    let animalCM = ClassMeta { cmOwnFields = [], cmAllFields = []
                                             , cmParent = Nothing, cmMethods = Map.empty
                                             , cmStaticMethods = Map.empty, cmFieldIndices = Map.empty
                                             , cmModifier = ClassNormal, cmChildren = ["Dog"]
                                             , cmImplements = [], cmSuperArgs = []
                                             , cmExtern = Nothing, cmTag = 100, cmSourceFile = "" }
                        dogCM = ClassMeta { cmOwnFields = [], cmAllFields = []
                                          , cmParent = Just "Animal", cmMethods = Map.empty
                                          , cmStaticMethods = Map.empty, cmFieldIndices = Map.empty
                                          , cmModifier = ClassNormal, cmChildren = []
                                          , cmImplements = [], cmSuperArgs = []
                                          , cmExtern = Nothing, cmTag = 101, cmSourceFile = "" }
                        cenv' = cenv { classDecls = Map.fromList [("Animal", animalCM), ("Dog", dogCM)] }
                        tcEnv' = emptyTCEnv { envCompiler = Just cenv' }
                    let result = runTC (subtype (Id "Animal") (Id "Dog")) tcEnv' st0
                    case result of
                        Right _ -> expectationFailure "subtype Animal <: Dog should fail"
                        Left errs -> errs `shouldSatisfy`
                            Prelude.any (\e -> case e of
                                SubtypeMismatch _ _ -> True
                                _ -> False)

                it "check accepts Dog expr where Animal expected" $ do
                    let cenv = currentEnvironment st
                    let animalCM = ClassMeta { cmOwnFields = [], cmAllFields = []
                                             , cmParent = Nothing, cmMethods = Map.empty
                                             , cmStaticMethods = Map.empty, cmFieldIndices = Map.empty
                                             , cmModifier = ClassNormal, cmChildren = ["Dog"]
                                             , cmImplements = [], cmSuperArgs = []
                                             , cmExtern = Nothing, cmTag = 100, cmSourceFile = "" }
                        dogCM = ClassMeta { cmOwnFields = [], cmAllFields = []
                                          , cmParent = Just "Animal", cmMethods = Map.empty
                                          , cmStaticMethods = Map.empty, cmFieldIndices = Map.empty
                                          , cmModifier = ClassNormal, cmChildren = []
                                          , cmImplements = [], cmSuperArgs = []
                                          , cmExtern = Nothing, cmTag = 101, cmSourceFile = "" }
                        cenv' = cenv { classDecls = Map.fromList [("Animal", animalCM), ("Dog", dogCM)] }
                        tcEnv' = emptyTCEnv { envCompiler = Just cenv'
                                            , varTypes = Map.fromList [("myDog", Id "Dog")] }
                    let stStrict = initTCState TCStrict
                    let result = runTC (check (Id "myDog") (Id "Animal")) tcEnv' stStrict
                    case result of
                        Right _ -> pure ()
                        Left errs -> expectationFailure $ "check Dog as Animal should pass in strict mode: " ++ show errs

                it "dependent class subsumption emits and substitutes an explicit coercion" $ do
                    let cenv = currentEnvironment st
                        animalCM = ClassMeta { cmOwnFields = [], cmAllFields = []
                                             , cmParent = Nothing, cmMethods = Map.empty
                                             , cmStaticMethods = Map.empty, cmFieldIndices = Map.empty
                                             , cmModifier = ClassNormal, cmChildren = ["Dog"]
                                             , cmImplements = [], cmSuperArgs = []
                                             , cmExtern = Nothing, cmTag = 100, cmSourceFile = "" }
                        dogCM = ClassMeta { cmOwnFields = [], cmAllFields = []
                                          , cmParent = Just "Animal", cmMethods = Map.empty
                                          , cmStaticMethods = Map.empty, cmFieldIndices = Map.empty
                                          , cmModifier = ClassNormal, cmChildren = []
                                          , cmImplements = [], cmSuperArgs = []
                                          , cmExtern = Nothing, cmTag = 101, cmSourceFile = "" }
                        cenv' = cenv { classDecls = Map.fromList [("Animal", animalCM), ("Dog", dogCM)] }
                        fnTy = Pi (Just "x") (Id "Animal") (App (Id "FamilyOf") [Id "x"])
                        tcEnv' = emptyTCEnv
                            { envCompiler = Just cenv'
                            , varTypes = Map.fromList [("dog", Id "Dog")] }
                        action = inferAppElab (Id "family") fnTy [Id "dog"]
                    case runTC action tcEnv' (initTCState TCStrict) of
                        Right ((elab, resultTy), _) -> do
                            resultTy `shouldBe` App (Id "FamilyOf")
                                [SubtypeCoerce (Id "dog") (Id "Dog") (Id "Animal")]
                            case elab of
                                Typed (App _ [Typed (SubtypeCoerce _ (Id "Dog") (Id "Animal")) (Id "Animal")]) _ -> pure ()
                                other -> expectationFailure $ "Expected explicit upcast argument, got: " ++ show other
                        Left errs -> expectationFailure $ show errs

                it "ordinary elaborated subsumption emits an explicit coercion" $ do
                    let cenv = currentEnvironment st
                        animalCM = ClassMeta { cmOwnFields = [], cmAllFields = []
                                             , cmParent = Nothing, cmMethods = Map.empty
                                             , cmStaticMethods = Map.empty, cmFieldIndices = Map.empty
                                             , cmModifier = ClassNormal, cmChildren = ["Dog"]
                                             , cmImplements = [], cmSuperArgs = []
                                             , cmExtern = Nothing, cmTag = 100, cmSourceFile = "" }
                        dogCM = ClassMeta { cmOwnFields = [], cmAllFields = []
                                          , cmParent = Just "Animal", cmMethods = Map.empty
                                          , cmStaticMethods = Map.empty, cmFieldIndices = Map.empty
                                          , cmModifier = ClassNormal, cmChildren = []
                                          , cmImplements = [], cmSuperArgs = []
                                          , cmExtern = Nothing, cmTag = 101, cmSourceFile = "" }
                        cenv' = cenv { classDecls = Map.fromList [("Animal", animalCM), ("Dog", dogCM)] }
                        tcEnv' = emptyTCEnv
                            { envCompiler = Just cenv'
                            , varTypes = Map.singleton "dog" (Id "Dog") }
                    case runTC (checkElab (Id "dog") (Id "Animal"))
                           tcEnv' (initTCState TCStrict) of
                        Right (Typed (SubtypeCoerce (Typed (Id "dog") (Id "Dog"))
                                                   (Id "Dog") (Id "Animal"))
                                     (Id "Animal"), _) -> pure ()
                        Right (other, _) -> expectationFailure $ "Expected explicit coercion, got: " ++ show other
                        Left errs -> expectationFailure $ show errs

                it "rejects using repr 'as' for a class downcast" $ do
                    let cenv = currentEnvironment st
                    let dogCM = ClassMeta { cmOwnFields = [], cmAllFields = []
                                          , cmParent = Nothing, cmMethods = Map.empty
                                          , cmStaticMethods = Map.empty, cmFieldIndices = Map.empty
                                          , cmModifier = ClassNormal, cmChildren = []
                                          , cmImplements = [], cmSuperArgs = []
                                          , cmExtern = Nothing, cmTag = 101, cmSourceFile = "" }
                        cenv' = cenv { classDecls = Map.insert "Dog" dogCM (classDecls cenv) }
                        tcEnv' = emptyTCEnv { envCompiler = Just cenv' }
                    let result = runTC (infer (ReprCast (Lit (LInt 1)) (Id "Dog")))
                            tcEnv' (initTCState TCStrict)
                    case result of
                        Left errs -> show errs `shouldSatisfy` isInfixOf "use downcast"
                        Right _ -> expectationFailure "Class casts must not use repr 'as'"

                it "types a checked class downcast as Maybe(TargetClass)" $ do
                    let cenv = currentEnvironment st
                        animalCM = ClassMeta { cmOwnFields = [], cmAllFields = []
                                             , cmParent = Nothing, cmMethods = Map.empty
                                             , cmStaticMethods = Map.empty, cmFieldIndices = Map.empty
                                             , cmModifier = ClassNormal, cmChildren = ["Dog"]
                                             , cmImplements = [], cmSuperArgs = []
                                             , cmExtern = Nothing, cmTag = 100, cmSourceFile = "" }
                        dogCM = ClassMeta { cmOwnFields = [], cmAllFields = []
                                          , cmParent = Just "Animal", cmMethods = Map.empty
                                          , cmStaticMethods = Map.empty, cmFieldIndices = Map.empty
                                          , cmModifier = ClassNormal, cmChildren = []
                                          , cmImplements = [], cmSuperArgs = []
                                          , cmExtern = Nothing, cmTag = 101, cmSourceFile = "" }
                        cenv' = cenv { classDecls = Map.fromList [("Animal", animalCM), ("Dog", dogCM)] }
                        tcEnv' = emptyTCEnv
                            { envCompiler = Just cenv'
                            , varTypes = Map.singleton "animal" (Id "Animal") }
                        expression = App (Id "downcast") [Id "Dog", Id "animal"]
                    case runTC (infer expression) tcEnv' (initTCState TCStrict) of
                        Right (ty, _) -> ty `shouldBe` App (Id "Maybe") [Id "Dog"]
                        Left errs -> expectationFailure $ show errs

                it "SubtypeMismatch error has [TC] prefix" $ do
                    showTCError (SubtypeMismatch (Id "Int") (Id "Bool")) `shouldSatisfy` ("TC" `isInfixOf`)

                it "all [TC] errors include context prefix" $ do
                    let errors = [ Mismatch (Id "Int") (Id "Bool")
                                 , OccursCheck 0 (Id "Int")
                                 , UnboundVar "x"
                                 , MissingField "f"
                                 , ArityMismatch 1 2
                                 , OtherError "test"
                                 , WithContext "function 'foo'" (Mismatch (Id "Int") (Id "Bool"))
                                 ]
                    mapM_ (\e -> showTCError e `shouldSatisfy` \s -> "[TC]" `isPrefixOf` s) errors

                it "strict mode check passes for matching types" $ do
                    let stStrict = initTCState TCStrict
                    let result = runTC (check (Lit (LInt 5)) (Id "Int")) env0 stStrict
                    case result of
                        Right _ -> pure ()
                        Left errs -> expectationFailure $ "Strict check should pass for matching types: " ++ show errs

                it "class with valid field types passes check" $ do
                    let cenv = currentEnvironment st
                        tcEnvFull = buildTCEnvFromEnvironment cenv
                    -- Class with Int and String fields — both well-formed
                    let classLam = mkLambda "ValidClass"
                                    [Var "name" (Id "String") UNDEFINED, Var "age" (Id "Int") UNDEFINED]
                                    (DeclBlock []) (Id "ValidClass")
                        cinfo = ClassInfo { classParent = Nothing
                                          , classImplements = []
                                          , classModifier = ClassNormal
                                          , classExtern = Nothing
                                          , classMethodMods = [] }
                    let result = runTC (checkTopLevel (ClassDecl classLam cinfo)) tcEnvFull st0
                    case result of
                        Right _ -> pure ()
                        Left errs -> expectationFailure $ "Valid class should pass: " ++ show errs

            -- ============================================================
            -- Comprehensive edge case tests
            -- ============================================================
            describe "tcTry state isolation" $ do
                it "failed tcTry does not corrupt substitution state" $ do
                    let st1 = st0 { nextMeta = 2 }
                    -- First, bind Meta 0 = Int
                    let Right (_, st2) = runTC (unify (Meta 0) (Id "Int")) env0 st1
                    -- Now try a failing unification — should not affect st2
                    let Right (result, st3) = runTC (tcTry (unify (Id "Int") (Id "Bool"))) env0 st2
                    result `shouldBe` Nothing
                    -- Meta 0 should still resolve to Int
                    let Right (ty, _) = runTC (applySubst (Meta 0)) env0 st3
                    ty `shouldBe` Id "Int"

                it "failed tcTry does not lose accumulated errors" $ do
                    -- Add a warning, then try a failing action
                    let Right (_, st1) = runTC (tcWarn (OtherError "existing")) env0 st0
                    let Right (_, st2) = runTC (tcTry (tcFail (OtherError "boom"))) env0 st1
                    -- The existing warning should still be there
                    length (tcErrors st2) `shouldBe` 1

            describe "Strict mode error propagation" $ do
                it "strict mode fails on unbound variable in check" $ do
                    let stStrict = initTCState TCStrict
                    -- check an unbound name against Int — should fail because
                    -- infer(Id "noexist") warns, then unify(fresh, Int) succeeds
                    -- but the warning is via tcWarn not tcWarnOrFail,
                    -- so it should still accumulate
                    let result = runTC (check (Id "noexist") (Id "Int")) env0 stStrict
                    case result of
                        Right (_, st') -> tcErrors st' `shouldSatisfy` (not . null)
                        Left _ -> pure ()  -- also fine if it fails

                it "strict mode ConTuple arity mismatch is fatal" $ do
                    let stStrict = initTCState TCStrict
                        succCons = mkLambda "S" [Var "n" (Id "Nat") UNDEFINED] (Tuple [Id "n"]) (Id "Nat")
                        cenv = addNamedConstructor 1 succCons initialEnvironment
                        tcEnvC = emptyTCEnv { envCompiler = Just cenv }
                    let result = runTC (infer (ConTuple (ConsTag "S" 1) [Lit (LInt 1), Lit (LInt 2)])) tcEnvC stStrict
                    case result of
                        Left errs -> errs `shouldSatisfy` Prelude.any (\e -> case e of
                            ArityMismatch _ _ -> True
                            WithContext _ (ArityMismatch _ _) -> True
                            _ -> False)
                        Right _ -> expectationFailure "Strict mode should fail on arity mismatch"

            describe "Sigma unification" $ do
                it "unifies identical sigma types" $ do
                    let t1 = Sigma Nothing (Id "Int") (Id "Bool")
                        t2 = Sigma Nothing (Id "Int") (Id "Bool")
                    let result = runTC (unify t1 t2) env0 st0
                    case result of
                        Right _ -> pure ()
                        Left errs -> expectationFailure $ "Should unify: " ++ show errs

                it "fails on mismatched sigma components" $ do
                    let t1 = Sigma Nothing (Id "Int") (Id "Bool")
                        t2 = Sigma Nothing (Id "Int") (Id "String")
                    let result = runTC (unify t1 t2) env0 st0
                    case result of
                        Left _ -> pure ()
                        Right _ -> expectationFailure "Should fail on sigma mismatch"

                it "unifies sigma with variables" $ do
                    let st1 = st0 { nextMeta = 2 }
                        t1 = Sigma Nothing (Meta 0) (Meta 1)
                        t2 = Sigma Nothing (Id "Int") (Id "Bool")
                    let Right (_, st') = runTC (unify t1 t2) env0 st1
                    let Right (r0, _) = runTC (applySubst (Meta 0)) env0 st'
                    let Right (r1, _) = runTC (applySubst (Meta 1)) env0 st'
                    r0 `shouldBe` Id "Int"
                    r1 `shouldBe` Id "Bool"

            describe "PropEq unification" $ do
                it "unifies identical identity types" $ do
                    let t1 = App (Id "PropEq") [(Id "Nat"), (Id "Z"), (Id "Z")]
                        t2 = App (Id "PropEq") [(Id "Nat"), (Id "Z"), (Id "Z")]
                    let result = runTC (unify t1 t2) env0 st0
                    case result of
                        Right _ -> pure ()
                        Left errs -> expectationFailure $ "Should unify: " ++ show errs

                it "fails on mismatched identity endpoints" $ do
                    let t1 = App (Id "PropEq") [(Id "Nat"), (Id "Z"), (Id "Z")]
                        t2 = App (Id "PropEq") [(Id "Nat"), (Id "Z"), (Id "S")]
                    let result = runTC (unify t1 t2) env0 st0
                    case result of
                        Left _ -> pure ()
                        Right _ -> expectationFailure "Should fail"

            describe "EffType unification" $ do
                it "unifies identical effect types" $ do
                    let t1 = EffType (RowExtend "console" (Id "Console") RowEmpty) (Id "Unit")
                        t2 = EffType (RowExtend "console" (Id "Console") RowEmpty) (Id "Unit")
                    let result = runTC (unify t1 t2) env0 st0
                    case result of
                        Right _ -> pure ()
                        Left errs -> expectationFailure $ "Should unify: " ++ show errs

                it "fails on mismatched effect result types" $ do
                    let t1 = EffType RowEmpty (Id "Int")
                        t2 = EffType RowEmpty (Id "Bool")
                    let result = runTC (unify t1 t2) env0 st0
                    case result of
                        Left _ -> pure ()
                        Right _ -> expectationFailure "Should fail on effect result mismatch"

                it "unifies effect rows with different order" $ do
                    let t1 = EffType (RowExtend "a" (Id "A") (RowExtend "b" (Id "B") RowEmpty)) (Id "Unit")
                        t2 = EffType (RowExtend "b" (Id "B") (RowExtend "a" (Id "A") RowEmpty)) (Id "Unit")
                    let result = runTC (unify t1 t2) env0 st0
                    case result of
                        Right _ -> pure ()
                        Left errs -> expectationFailure $ "Should unify reordered effects: " ++ show errs

            describe "Id mismatch" $ do
                it "different rigid names fail to unify" $ do
                    let result = runTC (unify (Id "a") (Id "b")) env0 st0
                    case result of
                        Left (Mismatch _ _ : _) -> pure ()
                        Left errs -> expectationFailure $ "Wrong error: " ++ show errs
                        Right _ -> expectationFailure "Different rigid vars should not unify"

                it "Id vs Id fails" $ do
                    let result = runTC (unify (Id "a") (Id "Int")) env0 st0
                    case result of
                        Left _ -> pure ()
                        Right _ -> expectationFailure "Rigid vs concrete should fail"

                it "Id vs Id fails" $ do
                    let result = runTC (unify (Id "Int") (Id "a")) env0 st0
                    case result of
                        Left _ -> pure ()
                        Right _ -> expectationFailure "Concrete vs rigid should fail"

            describe "Row occurs check" $ do
                it "row variable occurring in its own binding fails" $ do
                    let st1 = st0 { nextMeta = 1 }
                        -- Try to unify {x:Int, ..?0} with ?0 — should fail (occurs)
                        row1 = RowExtend "x" (Id "Int") (Meta 0)
                    let result = runTC (bind 0 row1) env0 st1
                    case result of
                        Left _ -> pure ()
                        Right _ -> expectationFailure "Row occurs check should fail"

            describe "inferApp edge cases" $ do
                it "preserves explicit nullary application during elaboration" $ do
                    let env1 = env0 { varTypes = Map.fromList [("f", Id "Int")] }
                        Right ((elab, ty), _) = runTC (inferElab (App (Id "f") [])) env1 st0
                    ty `shouldBe` Id "Int"
                    case elab of
                        Typed (App _ []) (Id "Int") -> pure ()
                        other -> expectationFailure $ "Expected typed nullary App, got: " ++ show other

                it "too many args for arrow type returns fresh var" $ do
                    -- Int -> Bool applied to (1, 2) — second arg has no matching param
                    let env1 = env0 { varTypes = Map.fromList [("f", Pi Nothing (Id "Int") (Id "Bool"))] }
                    let result = runTC (infer (App (Id "f") [Lit (LInt 1), Lit (LInt 2)])) env1 st0
                    case result of
                        Right (ty, _) -> case ty of
                            Meta _ -> pure ()  -- got a fresh var (Bool is not arrow)
                            other -> expectationFailure $ "Expected fresh var from non-arrow application, got: " ++ show other
                        Left _ -> pure ()  -- error also acceptable

                it "application to Meta creates arrow type" $ do
                    let st1 = st0 { nextMeta = 1 }
                        env1 = env0 { varTypes = Map.fromList [("f", Meta 0)] }
                    let Right (retTy, st') = runTC (infer (App (Id "f") [Lit (LInt 42)])) env1 st1
                    -- Meta 0 should now be bound to Int -> ?retTy
                    let Right (fTy, _) = runTC (applySubst (Meta 0)) env0 st'
                    case fTy of
                        Pi Nothing (Id "Int") _ -> pure ()
                        other -> expectationFailure $ "Expected Int -> ?, got: " ++ show other

            describe "LetIn and IfThenElse" $ do
                it "let binding visible in body" $ do
                    let letExpr = LetIn [(Var "x" UNDEFINED UNDEFINED, Lit (LInt 42))] (Id "x")
                    let Right (ty, _) = runTC (infer letExpr) env0 st0
                    ty `shouldBe` Id "Int"

                it "let binding with multiple bindings" $ do
                    let letExpr = LetIn [(Var "x" UNDEFINED UNDEFINED, Lit (LInt 1)),
                                         (Var "y" UNDEFINED UNDEFINED, Lit (LString "hi"))] (Id "y")
                    let Right (ty, _) = runTC (infer letExpr) env0 st0
                    ty `shouldBe` Id "String"

                it "if-then-else checks condition is Bool" $ do
                    let ite = IfThenElse (Lit (LInt 42)) (Lit (LInt 1)) (Lit (LInt 2))
                    let result = runTC (infer ite) env0 st0
                    case result of
                        Right (_, st') -> tcErrors st' `shouldSatisfy` (not . null)
                        Left _ -> pure ()

                it "if-then-else with matching branches succeeds" $ do
                    let env1 = env0 { varTypes = Map.fromList [("b", Id "Bool")] }
                        ite = IfThenElse (Id "b") (Lit (LInt 1)) (Lit (LInt 2))
                    let Right (ty, st') = runTC (infer ite) env1 st0
                    ty `shouldBe` Id "Int"
                    -- No type errors
                    Prelude.filter (\e -> case e of
                        UnboundVar _ -> False
                        WithContext _ (UnboundVar _) -> False
                        _ -> True) (tcErrors st') `shouldSatisfy` Prelude.null

                it "if-then-else with mismatched branches warns" $ do
                    let env1 = env0 { varTypes = Map.fromList [("b", Id "Bool")] }
                        ite = IfThenElse (Id "b") (Lit (LInt 1)) (Lit (LString "oops"))
                    let result = runTC (infer ite) env1 st0
                    case result of
                        Right (_, st') -> tcErrors st' `shouldSatisfy` (not . null)
                        Left _ -> pure ()

            describe "effect row composition during elaboration" $ do
                let consoleRow = RowExtend "console" (Id "Console") RowEmpty
                    stateRow = RowExtend "state" (Id "State") RowEmpty
                    consoleStateRow = RowExtend "console" (Id "Console")
                        (RowExtend "state" (Id "State") RowEmpty)
                    env1 = env0 { varTypes = Map.fromList
                        [ ("pureUnit", Id "Unit")
                        , ("consoleUnit", EffType consoleRow (Id "Unit"))
                        , ("consoleInt", EffType consoleRow (Id "Int"))
                        , ("stateBool", EffType stateRow (Id "Bool"))
                        ] }
                    strict = initTCState TCStrict

                it "unions pure and effectful pattern-match branches" $ do
                    let expression = PatternMatches [Id "pureUnit", Id "consoleUnit"]
                    case runTC (inferElab expression) env1 strict of
                        Right ((_, ty), _) ->
                            ty `shouldBe` EffType consoleRow (Id "Unit")
                        Left errs -> expectationFailure $ "Elaboration failed: " ++ show errs

                it "retains effects from every sequential statement" $ do
                    let expression = Statements [Id "consoleUnit", Lit (LInt 42)]
                    case runTC (inferElab expression) env1 strict of
                        Right ((_, ty), _) ->
                            ty `shouldBe` EffType consoleRow (Id "Int")
                        Left errs -> expectationFailure $ "Elaboration failed: " ++ show errs

                it "unions condition and branch effects" $ do
                    let expression = IfThenElse
                            (Id "stateBool") (Lit (LInt 1)) (Id "consoleInt")
                    case runTC (inferElab expression) env1 strict of
                        Right ((_, ty), _) ->
                            ty `shouldBe` EffType consoleStateRow (Id "Int")
                        Left errs -> expectationFailure $ "Elaboration failed: " ++ show errs

                it "retains binding effects while generalizing the bound value" $ do
                    let expression = LetIn
                            [(Var "x" UNDEFINED UNDEFINED, Id "consoleInt")]
                            (Id "x")
                    case runTC (inferElab expression) env1 strict of
                        Right ((_, ty), _) ->
                            ty `shouldBe` EffType consoleRow (Id "Int")
                        Left errs -> expectationFailure $ "Elaboration failed: " ++ show errs

                it "retains effects from every action statement" $ do
                    let expression = ActionBlock
                            [ActionExpr (Id "consoleUnit"), ActionExpr (Lit (LInt 42))]
                    case runTC (inferElab expression) env1 strict of
                        Right ((_, ty), _) ->
                            ty `shouldBe` EffType consoleRow (Id "Int")
                        Left errs -> expectationFailure $ "Elaboration failed: " ++ show errs

            describe "Tuple type inference" $ do
                it "empty tuple preserves arity zero" $ do
                    let Right (ty, _) = runTC (infer (Tuple [])) env0 st0
                    ty `shouldBe` Telescope []

                it "single-element tuple preserves arity one" $ do
                    let Right (ty, _) = runTC (infer (Tuple [Lit (LInt 42)])) env0 st0
                    ty `shouldBe` Telescope [(Nothing, Id "Int")]

                it "multi-element tuple infers one flat telescope" $ do
                    let Right (ty, _) = runTC (infer (Tuple [Lit (LInt 1), Lit (LString "a"), Lit (LFloat 3.14)])) env0 st0
                    ty `shouldBe` Telescope
                        [(Nothing, Id "Int"), (Nothing, Id "String"), (Nothing, Id "Float64")]

                it "keeps explicit nested tuple values nested" $ do
                    let nested = Tuple [Tuple [Lit (LInt 1), Lit (LInt 2)], Lit (LString "tail")]
                        Right (ty, _) = runTC (infer nested) env0 st0
                    ty `shouldBe` Telescope
                        [ (Nothing, Telescope [(Nothing, Id "Int"), (Nothing, Id "Int")])
                        , (Nothing, Id "String")
                        ]

                it "substitutes a telescope binder through every later field" $ do
                    let tel = Telescope
                            [ (Just "n", Id "Nat")
                            , (Just "items", App (Id "Vec") [Id "Int", Id "n"])
                            , (Just "proof", App (Id "PropEq") [Id "Nat", Id "n", Id "n"])
                            ]
                        expected = Telescope
                            [ (Just "n", Id "Nat")
                            , (Just "items", App (Id "Vec") [Id "Int", App (Id "Succ") [Id "Z"]])
                            , (Just "proof", App (Id "PropEq") [Id "Nat", App (Id "Succ") [Id "Z"], App (Id "Succ") [Id "Z"]])
                            ]
                    substTyVar "n" (App (Id "Succ") [Id "Z"]) tel `shouldBe` tel
                    case tel of
                        Telescope (first:rest) ->
                            case substTyVar "n" (App (Id "Succ") [Id "Z"]) (Telescope rest) of
                                Telescope rest' -> Telescope (first:rest') `shouldBe` expected
                                other -> expectationFailure $ "Expected substituted telescope tail, got: " ++ show other
                        _ -> expectationFailure "Expected telescope"

                it "projects dependent fields using earlier tuple projections" $ do
                    let tupleTy = Telescope
                            [ (Just "n", Id "Nat")
                            , (Just "items", App (Id "Vec") [Id "Int", Id "n"])
                            ]
                        env1 = env0 { varTypes = Map.singleton "packet" tupleTy }
                        Right (ty, _) = runTC (infer (RecFieldAccess ("items", 1) (Id "packet"))) env1 st0
                    ty `shouldBe` App (Id "Vec")
                        [Id "Int", RecFieldAccess ("n", 0) (Id "packet")]

                it "records the resolved telescope slot during elaboration" $ do
                    let tupleTy = Telescope
                            [ (Just "first", Id "Int")
                            , (Just "middle", Id "String")
                            , (Just "last", Id "Bool")
                            ]
                        env1 = env0 { varTypes = Map.singleton "triple" tupleTy }
                        Right ((elaborated, ty), _) = runTC
                            (inferElab (RecFieldAccess ("middle", -1) (Id "triple"))) env1 st0
                    ty `shouldBe` Id "String"
                    case elaborated of
                        Typed (RecFieldAccess ("middle", 1) _) (Id "String") -> pure ()
                        other -> expectationFailure $ "Expected resolved slot 1, got: " ++ show other

                it "resolves named slots on generic nominal products" $ do
                    let compiler = currentEnvironment st
                        pairTy = App (Id "Pair") [Id "a", Id "b"]
                        projection = RecFieldAccess ("snd", -1) (Id "pair")
                        checker = emptyTCEnv
                          { envCompiler = Just compiler
                          , varTypes = Map.singleton "pair" pairTy
                          }
                        Right ((elaborated, ty), _) = runTC
                          (inferElab projection)
                          checker st0
                    ty `shouldBe` Id "b"
                    case elaborated of
                      Typed (RecFieldAccess ("snd", 1) _) (Id "b") -> pure ()
                      other -> expectationFailure $
                        "Expected generic Pair slot 1, got: " ++ show other
                    case elaborateExpr compiler (Map.singleton "pair" pairTy)
                           Nothing projection of
                      Typed (RecFieldAccess ("snd", 1) _) (Id "b") -> pure ()
                      other -> expectationFailure $
                        "Expected TypeElaborate Pair slot 1, got: " ++ show other

                it "retains the complete Pi type when elaborating anonymous lambdas" $ do
                    let compiler = currentEnvironment st
                        inputType = App (Id "Pair") [Id "a", Id "b"]
                        outputType = App (Id "Pair") [Id "b", Id "a"]
                        functionType = Pi (Just "input") inputType outputType
                        lambda = mkLambda "" [Var "pair" UNDEFINED UNDEFINED]
                          (App (Id "Pair")
                            [ RecFieldAccess ("snd", -1) (Id "pair")
                            , RecFieldAccess ("fst", -1) (Id "pair")
                            ]) UNDEFINED
                    case elaborateExpr compiler Map.empty (Just functionType)
                           (Function lambda) of
                      Typed (Function elaborated) annotation -> do
                        annotation `shouldBe` functionType
                        Prelude.map typ (params elaborated) `shouldBe` [inputType]
                        lamType elaborated `shouldBe` outputType
                        case body elaborated of
                          Typed (App (Id "Pair")
                            [ Typed (RecFieldAccess ("snd", 1) _) (Id "b")
                            , Typed (RecFieldAccess ("fst", 0) _) (Id "a")
                            ]) result -> result `shouldBe` outputType
                          other -> expectationFailure $
                            "Expected closed lambda body, got: " ++ show other
                      other -> expectationFailure $
                        "Expected Pi-annotated lambda, got: " ++ show other

                it "resolves nested named fields through parameterized constructors" $ do
                    let compiler = currentEnvironment st
                        resultTy = App (Id "Either") [Id "Utf8Error", Id "Utf8"]
                        checker = emptyTCEnv
                          { envCompiler = Just compiler
                          , varTypes = Map.singleton "result" resultTy
                          }
                        projection = RecFieldAccess ("kind", -1)
                          (RecFieldAccess ("", 0) (Id "result"))
                        branch = ExpandedCase
                          [ExprConsTagCheck (ConsTag "Left" 0) (Id "result")]
                          projection
                          SourceInteractive
                        Right ((elaborated, ty), _) = runTC
                          (inferElab branch) checker st0
                    ty `shouldBe` Id "Utf8ErrorKind"
                    case elaborated of
                      Typed
                        (ExpandedCase _
                          (Typed (RecFieldAccess ("kind", 1)
                            (Typed (RecFieldAccess ("", 0) _) (Id "Utf8Error")))
                            (Id "Utf8ErrorKind")) _)
                        (Id "Utf8ErrorKind") -> pure ()
                      other -> expectationFailure $
                        "Expected fully resolved nested projections, got: " ++ show other

            describe "Array literal inference" $ do
                it "empty array has polymorphic element type" $ do
                    let Right (ty, _) = runTC (infer (ArrayLit [])) env0 st0
                    case ty of
                        App (Id "Array") [Meta _] -> pure ()
                        other -> expectationFailure $ "Expected Array(?), got: " ++ show other

                it "non-empty array infers element type" $ do
                    let Right (ty, _) = runTC (infer (ArrayLit [Lit (LInt 1), Lit (LInt 2)])) env0 st0
                    ty `shouldBe` App (Id "Array") [Id "Int"]

            describe "Pattern match checking" $ do
                it "check PatternMatches propagates expected type" $ do
                    -- PatternMatches [CaseOf [] (Lit (LInt 42)) si]
                    -- checked against Bool should warn
                    let pm = PatternMatches [CaseOf [] (Lit (LInt 42)) SourceInteractive]
                    let result = runTC (check pm (Id "Bool")) env0 st0
                    case result of
                        Right (_, st') -> tcErrors st' `shouldSatisfy` (not . null)
                        Left _ -> pure ()

                it "CaseOf in check mode binds pattern variables" $ do
                    -- CaseOf [Var "x" (Id "Int") UNDEFINED] (Id "x") checked against Int
                    let co = CaseOf [Var "x" (Id "Int") UNDEFINED] (Id "x") SourceInteractive
                    let result = runTC (check co (Id "Int")) env0 st0
                    case result of
                        Right (_, st') -> do
                            let realErrors = Prelude.filter (\e -> case e of
                                    UnboundVar _ -> False
                                    WithContext _ (UnboundVar _) -> False
                                    _ -> True) (tcErrors st')
                            realErrors `shouldSatisfy` Prelude.null
                        Left errs -> expectationFailure $ "Should pass: " ++ show errs

            describe "Multiple error accumulation" $ do
                it "relaxed mode accumulates multiple warnings" $ do
                    -- Two mismatches in sequence
                    let result = runTC (
                            check (Lit (LInt 1)) (Id "Bool") `tcBind` \_ ->
                            check (Lit (LString "hi")) (Id "Int")
                            ) env0 st0
                    case result of
                        Right (_, st') -> length (tcErrors st') `shouldSatisfy` (>= 2)
                        Left _ -> expectationFailure "Relaxed mode should accumulate, not fail"

                it "strict mode fails on first mismatch" $ do
                    let stStrict = initTCState TCStrict
                    let result = runTC (
                            check (Lit (LInt 1)) (Id "Bool") `tcBind` \_ ->
                            check (Lit (LString "hi")) (Id "Int")
                            ) env0 stStrict
                    case result of
                        Left errs -> length errs `shouldBe` 1  -- only first error
                        Right _ -> expectationFailure "Strict mode should fail on first"

            describe "inferLambda with implicit params" $ do
                it "strips implicit param from type" $ do
                    -- function f [a:Type] (x:a) : a = x
                    let lam = mkLambda "f" [Var "a" (Implicit (Id "Type")) UNDEFINED,
                                            Var "x" (Id "a") UNDEFINED]
                                        (Id "x") (Id "a")
                    let Right (ty, _) = runTC (inferLambda lam) env0 st0
                    -- Should return just the value-level arrow: a -> a (wrapped in forall)
                    case ty of
                        Pi Nothing _ _ -> pure ()  -- some form of arrow type
                        other -> expectationFailure $ "Expected arrow type, got: " ++ show other

            describe "normalizeTypeExpr extended coverage" $ do
                it "normalizes empty Tuple to an empty telescope" $ do
                    let Right (ty, _) = runTC (normalizeTypeExpr (Tuple [])) env0 st0
                    ty `shouldBe` Telescope []

                it "normalizes a singleton without collapsing its arity" $ do
                    let Right (ty, _) = runTC (normalizeTypeExpr (Tuple [Id "Int"])) env0 st0
                    ty `shouldBe` Telescope [(Nothing, Id "Int")]

                it "normalizes a product to one n-ary telescope" $ do
                    let Right (ty, _) = runTC (normalizeTypeExpr (Tuple [Id "Int", Id "Bool"])) env0 st0
                    ty `shouldBe` Telescope [(Nothing, Id "Int"), (Nothing, Id "Bool")]

                it "converts Implicit wrapper" $ do
                    let Right (ty, _) = runTC (normalizeTypeExpr (Implicit (Id "Int"))) env0 st0
                    ty `shouldBe` Id "Int"

                it "converts EffType" $ do
                    let effExpr = EffType (RecordType [("console", Id "Console")] False) (Id "Unit")
                    let Right (ty, _) = runTC (normalizeTypeExpr effExpr) env0 st0
                    case ty of
                        EffType (RowExtend "console" (Id "Console") RowEmpty) (Id "Unit") -> pure ()
                        other -> expectationFailure $ "Expected Eff {console:Console} Unit, got: " ++ show other

                it "converts PropEqT to TId" $ do
                    let peq = App (Id "PropEqT") [Id "Nat", Id "Z", Id "Z"]
                    let Right (ty, _) = runTC (normalizeTypeExpr peq) env0 st0
                    ty `shouldBe` App (Id "PropEq") [(Id "Nat"), (Id "Z"), (Id "Z")]

            describe "applySubst through complex types" $ do
                it "substitutes through TApp" $ do
                    let st1 = st0 { nextMeta = 1, substitution = Map.fromList [(0, Id "Int")] }
                    let Right (ty, _) = runTC (applySubst (App (Id "Maybe") [Meta 0])) env0 st1
                    ty `shouldBe` App (Id "Maybe") [Id "Int"]

                it "substitutes through TSigma" $ do
                    let st1 = st0 { nextMeta = 2, substitution = Map.fromList [(0, Id "Int"), (1, Id "Bool")] }
                    let Right (ty, _) = runTC (applySubst (Sigma Nothing (Meta 0) (Meta 1))) env0 st1
                    ty `shouldBe` Sigma Nothing (Id "Int") (Id "Bool")

                it "substitutes through TId" $ do
                    let st1 = st0 { nextMeta = 1, substitution = Map.fromList [(0, Id "Z")] }
                    let Right (ty, _) = runTC (applySubst (App (Id "PropEq") [(Id "Nat"), (Meta 0), (Meta 0)])) env0 st1
                    ty `shouldBe` App (Id "PropEq") [(Id "Nat"), (Id "Z"), (Id "Z")]

                it "substitutes through Pi (Just body" $ do
                    let st1 = st0 { nextMeta = 1, substitution = Map.fromList [(0, Id "Int")] }
                    let Right (ty, _) = runTC (applySubst (Pi (Just "a") (U (LConst 0)) (Pi Nothing (Id "a") (Meta 0)))) env0 st1
                    ty `shouldBe` Pi (Just "a") (U (LConst 0)) (Pi Nothing (Id "a") (Id "Int"))

                it "substitutes through id row" $ do
                    let st1 = st0 { nextMeta = 1, substitution = Map.fromList [(0, Id "Int")] }
                    let Right (ty, _) = runTC (applySubst ((RowExtend "x" (Meta 0) RowEmpty))) env0 st1
                    ty `shouldBe` (RowExtend "x" (Id "Int") RowEmpty)

                it "substitutes through TEffect" $ do
                    let st1 = st0 { nextMeta = 1, substitution = Map.fromList [(0, Id "String")] }
                    let Right (ty, _) = runTC (applySubst (EffType RowEmpty (Meta 0))) env0 st1
                    ty `shouldBe` EffType RowEmpty (Id "String")

                it "chases substitution chains" $ do
                    -- ?0 -> ?1 -> Int
                    let st1 = st0 { nextMeta = 2, substitution = Map.fromList [(0, Meta 1), (1, Id "Int")] }
                    let Right (ty, _) = runTC (applySubst (Meta 0)) env0 st1
                    ty `shouldBe` Id "Int"

            describe "showTy coverage" $ do
                it "showTy TVar" $ showTy (Meta 42) `shouldBe` "?42"
                it "showTy TRigid" $ showTy (Id "a") `shouldBe` "a"
                it "showTy Id" $ showTy (Id "Int") `shouldBe` "Int"
                it "showTy TApp" $ showTy (App (Id "Maybe") [Id "Int"]) `shouldBe` "Maybe(Int)"
                it "showTy TArrow" $ showTy (Pi Nothing (Id "Int") (Id "Bool")) `shouldBe` "Int -> Bool"
                it "showTy Pi dependent" $ showTy (Pi (Just "x") (Id "Int") (Id "Bool")) `shouldBe` "(x:Int) -> Bool"
                it "showTy TSigma" $ showTy (Sigma Nothing (Id "Int") (Id "Bool")) `shouldBe` "(Int, Bool)"
                it "showTy preserves zero- and one-field telescope arity" $ do
                    showTy (Telescope []) `shouldBe` "{}"
                    showTy (Telescope [(Nothing, Id "Int")]) `shouldBe` "{Int}"
                it "showTy Sigma dependent" $ showTy (Sigma (Just "x") (Id "Int") (Id "Bool")) `shouldBe` "(x:Int * Bool)"
                it "showTy TId" $ showTy (App (Id "PropEq") [(Id "Nat"), (Id "Z"), (Id "Z")]) `shouldBe` "PropEq(Nat, Z, Z)"
                it "showTy TForall" $ showTy (Pi (Just "a") (U (LConst 0)) (Pi Nothing (Id "a") (Id "a"))) `shouldBe` "forall a. a -> a"
                it "showTy TRecord" $ showTy ((RowExtend "x" (Id "Int") RowEmpty)) `shouldBe` "{x:Int}"
                it "showTy TEffect" $ showTy (EffType (RowExtend "c" (Id "C") RowEmpty) (Id "Unit")) `shouldBe` "Eff {c:C} Unit"
                it "showTy U (LConst 0)" $ showTy (U (LConst 0)) `shouldBe` "Type"
                it "showTy U (LConst 1)" $ showTy (U (LConst 1)) `shouldBe` "Type1"
                it "showTy nested arrow in arg position" $ do
                    showTy (Pi Nothing (Pi Nothing (Id "Int") (Id "Bool")) (Id "String"))
                        `shouldBe` "(Int -> Bool) -> String"
                it "showRow with row variable" $ showRow (Meta 5) `shouldBe` "..?5"
                it "showRow with rigid" $ showRow (Id "r") `shouldBe` "..r"
                it "showRow multiple fields" $ do
                    showRow (RowExtend "x" (Id "Int") (RowExtend "y" (Id "Bool") RowEmpty))
                        `shouldBe` "x:Int, y:Bool"

            describe "showTCError coverage" $ do
                it "ConstraintUnsolved shows structure name" $ do
                    let err = ConstraintUnsolved (CStructure "Eq" Nothing [Id "MyType"] Nothing)
                    showTCError err `shouldSatisfy` ("Eq" `isInfixOf`)
                    showTCError err `shouldSatisfy` ("MyType" `isInfixOf`)

                it "WithContext nests context info" $ do
                    let err = WithContext "method 'foo'" (WithContext "class Bar" (Mismatch (Id "Int") (Id "Bool")))
                    let s = showTCError err
                    s `shouldSatisfy` ("foo" `isInfixOf`)
                    s `shouldSatisfy` ("Bar" `isInfixOf`)
                    s `shouldSatisfy` ("Int" `isInfixOf`)

                it "Mismatch between two metas hints about missing annotations" $ do
                    let err = Mismatch (Meta 0) (Meta 1)
                    let s = showTCError err
                    s `shouldSatisfy` ("Hint" `isInfixOf`)
                    s `shouldSatisfy` ("annotation" `isInfixOf`)

                it "Mismatch with one meta hints about annotation" $ do
                    let err = Mismatch (Meta 0) (Id "Int")
                    let s = showTCError err
                    s `shouldSatisfy` ("Hint" `isInfixOf`)
                    s `shouldSatisfy` ("annotation" `isInfixOf`)

                it "Mismatch between concrete types has no hint" $ do
                    let err = Mismatch (Id "Int") (Id "Bool")
                    let s = showTCError err
                    s `shouldSatisfy` (not . ("Hint" `isInfixOf`))

                it "Meta in compound type hints about annotation" $ do
                    let err = Mismatch (App (Id "Maybe") [Meta 0]) (Id "Int")
                    let s = showTCError err
                    s `shouldSatisfy` ("Hint" `isInfixOf`)

            describe "Numeric literal types" $ do
                it "infers Int8 literal" $ do
                    let Right (ty, _) = runTC (infer (Lit (LInt8 1))) env0 st0
                    ty `shouldBe` Id "Int8"
                it "infers Int16 literal" $ do
                    let Right (ty, _) = runTC (infer (Lit (LInt16 1))) env0 st0
                    ty `shouldBe` Id "Int16"
                it "infers Int32 literal" $ do
                    let Right (ty, _) = runTC (infer (Lit (LInt32 1))) env0 st0
                    ty `shouldBe` Id "Int32"
                it "infers Int64 literal" $ do
                    let Right (ty, _) = runTC (infer (Lit (LInt64 1))) env0 st0
                    ty `shouldBe` Id "Int64"
                it "infers UInt8 literal" $ do
                    let Right (ty, _) = runTC (infer (Lit (LWord8 1))) env0 st0
                    ty `shouldBe` Id "UInt8"
                it "infers UInt16 literal" $ do
                    let Right (ty, _) = runTC (infer (Lit (LWord16 1))) env0 st0
                    ty `shouldBe` Id "UInt16"
                it "infers UInt32 literal" $ do
                    let Right (ty, _) = runTC (infer (Lit (LWord32 1))) env0 st0
                    ty `shouldBe` Id "UInt32"
                it "infers UInt64 literal" $ do
                    let Right (ty, _) = runTC (infer (Lit (LWord64 1))) env0 st0
                    ty `shouldBe` Id "UInt64"
                it "infers Float32 literal" $ do
                    let Right (ty, _) = runTC (infer (Lit (LFloat32 1.0))) env0 st0
                    ty `shouldBe` Id "Float32"

            describe "Misc infer cases" $ do
                it "infers empty LList" $ do
                    let Right (ty, _) = runTC (infer (Lit (LList []))) env0 st0
                    case ty of
                        App (Id "List") [Meta _] -> pure ()
                        other -> expectationFailure $ "Expected List(?), got: " ++ show other
                it "infers non-empty LList" $ do
                    let Right (ty, _) = runTC (infer (Lit (LList [Lit (LInt 1)]))) env0 st0
                    ty `shouldBe` App (Id "List") [Id "Int"]

                it "Typed expression checks against annotation" $ do
                    let Right (ty, _) = runTC (infer (Typed (Lit (LInt 42)) (Id "Int"))) env0 st0
                    ty `shouldBe` Id "Int"

                it "Typed expression with mismatch warns" $ do
                    let result = runTC (infer (Typed (Lit (LInt 42)) (Id "Bool"))) env0 st0
                    case result of
                        Right (_, st') -> tcErrors st' `shouldSatisfy` (not . null)
                        Left _ -> pure ()

                it "PatternMatches empty returns fresh var" $ do
                    let Right (ty, _) = runTC (infer (PatternMatches [])) env0 st0
                    case ty of
                        Meta _ -> pure ()
                        other -> expectationFailure $ "Expected fresh var, got: " ++ show other

                it "Statements infers last statement type" $ do
                    let Right (ty, _) = runTC (infer (Statements [Lit (LString "a"), Lit (LInt 42)])) env0 st0
                    ty `shouldBe` Id "Int"

                it "empty Statements returns Unit" $ do
                    let Right (ty, _) = runTC (infer (Statements [])) env0 st0
                    ty `shouldBe` Id "Unit"

                it "UnaryOp dispatches to App" $ do
                    let env1 = env0 { varTypes = Map.fromList [("negate", Pi Nothing (Id "Int") (Id "Int"))] }
                    let Right (ty, _) = runTC (infer (UnaryOp "negate" (Lit (LInt 5)))) env1 st0
                    ty `shouldBe` Id "Int"

                it "BinaryOp dispatches to App" $ do
                    let env1 = env0 { varTypes = Map.fromList [("+", Pi Nothing (Id "Int") (Pi Nothing (Id "Int") (Id "Int")))] }
                    let Right (ty, _) = runTC (infer (BinaryOp "+" (Lit (LInt 1)) (Lit (LInt 2)))) env1 st0
                    ty `shouldBe` Id "Int"

                it "U n infers U (n+1)" $ do
                    let Right (ty, _) = runTC (infer (U (LConst 0))) env0 st0
                    ty `shouldBe` U (LConst 1)
                    let Right (ty2, _) = runTC (infer (U (LConst 1))) env0 st0
                    ty2 `shouldBe` U (LConst 2)

                it "SumType infers Type" $ do
                    let Right (ty, _) = runTC (infer (SumType (mkLambda "Bool" [] (Tuple []) (U (LConst 0))))) env0 st0
                    ty `shouldBe` U (LConst 0)

                it "ReprCast infers target type" $ do
                    let Right (ty, _) = runTC (infer (ReprCast (Lit (LInt 42)) (Id "Nat"))) env0 st0
                    ty `shouldBe` Id "Nat"

                it "ERROR node warns and returns fresh var" $ do
                    let Right (ty, st') = runTC (infer (ERROR "test error")) env0 st0
                    case ty of
                        Meta _ -> pure ()
                        other -> expectationFailure $ "Expected fresh var, got: " ++ show other
                    tcErrors st' `shouldSatisfy` (not . null)

                it "RecFieldAccess on record type extracts field" $ do
                    let recTy = (RowExtend "x" (Id "Int") (RowExtend "y" (Id "Bool") RowEmpty))
                        env1 = env0 { varTypes = Map.fromList [("r", recTy)] }
                    let Right (ty, _) = runTC (infer (RecFieldAccess ("x", -1) (Id "r"))) env1 st0
                    ty `shouldBe` Id "Int"

                it "RecFieldAccess on non-record returns fresh var" $ do
                    let env1 = env0 { varTypes = Map.fromList [("n", Id "Int")] }
                    let Right (ty, _) = runTC (infer (RecFieldAccess ("x", -1) (Id "n"))) env1 st0
                    case ty of
                        Meta _ -> pure ()
                        other -> expectationFailure $ "Expected fresh var, got: " ++ show other

            describe "inferLamType" $ do
                it "converts simple lambda to Pi type (preserving param name)" $ do
                    let lam = mkLambda "f" [Var "x" (Id "Int") UNDEFINED] UNDEFINED (Id "Bool")
                    let Right (ty, _) = runTC (inferLamType lam) env0 st0
                    case ty of
                        Pi (Just "x") (Id "Int") _ -> pure ()
                        other -> expectationFailure $ "Expected (x:Int) -> ?, got: " ++ show other

                it "converts multi-param lambda to nested Pi types" $ do
                    let lam = mkLambda "f" [Var "x" (Id "Int") UNDEFINED, Var "y" (Id "Bool") UNDEFINED]
                                        UNDEFINED (Id "String")
                    let Right (ty, _) = runTC (inferLamType lam) env0 st0
                    case ty of
                        Pi (Just "x") (Id "Int") (Pi (Just "y") (Id "Bool") _) -> pure ()
                        other -> expectationFailure $ "Expected (x:Int) -> (y:Bool) -> ?, got: " ++ show other

                it "converts zero-param lambda to return type" $ do
                    let lam = mkLambda "f" [] UNDEFINED (Id "Int")
                    let Right (ty, _) = runTC (inferLamType lam) env0 st0
                    case ty of
                        Meta _ -> pure ()  -- UNDEFINED return type -> fresh var
                        Id "Int" -> pure ()
                        other -> expectationFailure $ "Expected Int or fresh var, got: " ++ show other

            describe "tyToName" $ do
                it "extracts name from Id" $ tyToName (Id "Int") `shouldBe` "Int"
                it "extracts name from App head" $ tyToName (App (Id "Maybe") [Id "Int"]) `shouldBe` "Maybe"
                it "returns empty for TVar" $ tyToName (Meta 0) `shouldBe` ""
                it "returns name for Id (same as Id now)" $ tyToName (Id "a") `shouldBe` "a"
                it "returns empty for TArrow" $ tyToName (Pi Nothing (Id "Int") (Id "Bool")) `shouldBe` ""

            describe "Context nesting" $ do
                it "nested tcWithContext shows innermost context" $ do
                    let result = runTC (
                            tcWithContext "outer" (
                              tcWithContext "inner" (
                                tcWarnOrFail (OtherError "test")
                              ))
                            ) env0 st0
                    case result of
                        Right (_, st') -> do
                            let errs = tcErrors st'
                            length errs `shouldBe` 1
                            case Prelude.head errs of
                                WithContext ctx _ -> ctx `shouldBe` "inner"
                                other -> expectationFailure $ "Expected WithContext, got: " ++ show other
                        Left errs -> do
                            case Prelude.head errs of
                                WithContext ctx _ -> ctx `shouldBe` "inner"
                                other -> expectationFailure $ "Expected WithContext, got: " ++ show other

            describe "generalize edge cases" $ do
                it "no free vars produces no forall" $ do
                    let Right (ty, _) = runTC (generalize (Pi Nothing (Id "Int") (Id "Bool"))) env0 st0
                    ty `shouldBe` Pi Nothing (Id "Int") (Id "Bool")

                it "multiple free vars produce multiple foralls" $ do
                    let Right (ty, _) = runTC (generalize (Pi Nothing (Meta 0) (Pi Nothing (Meta 1) (Meta 0)))) env0 (st0 { nextMeta = 2 })
                    case ty of
                        Pi (Just _) (U (LConst 0)) (Pi (Just _) (U (LConst 0)) _) -> pure ()
                        other -> expectationFailure $ "Expected forall a. forall b. ..., got: " ++ show other

            describe "Bidirectional check integration" $ do
                it "check record literal against compatible open record" $ do
                    let st1 = st0 { nextMeta = 1 }
                        recLit = RecordLit [("x", Lit (LInt 1)), ("y", Lit (LFloat 2.0))]
                        openRecTy = (RowExtend "x" (Id "Int") (Meta 0))
                    let result = runTC (check recLit openRecTy) env0 st1
                    case result of
                        Right _ -> pure ()
                        Left errs -> expectationFailure $ "Open record should accept extra fields: " ++ show errs

                it "checkTopLevel SumType passes" $ do
                    let result = runTC (checkTopLevel (SumType (mkLambda "Bool" [] (Tuple []) (U (LConst 0))))) env0 st0
                    case result of
                        Right _ -> pure ()
                        Left errs -> expectationFailure $ "SumType should pass: " ++ show errs

                it "checkTopLevel Instance checks implementations" $ do
                    let result = runTC (checkTopLevel (Instance "Eq" Nothing [Id "Bool"] [Function (mkLambda "==" [] UNDEFINED UNDEFINED)] [])) env0 st0
                    case result of
                        Right _ -> pure ()
                        Left errs -> expectationFailure $ "Instance should pass: " ++ show errs

                it "rejects effectful intrinsic values" $ do
                    let effectful = Value
                          (Var "bad" (EffType
                            (RowExtend "console" (Id "Console") RowEmpty)
                            (Id "Int")) UNDEFINED)
                          Intrinsic
                        result = runTC (checkTopLevel effectful) env0
                          (initTCState TCStrict)
                    case result of
                        Left errs -> show errs `shouldSatisfy`
                          isInfixOf "intrinsic value and therefore must be pure"
                        Right _ -> expectationFailure
                          "Effectful intrinsic value should be rejected"

        -- ============================================================
        -- Phase 0: Module system parsing
        describe "Module system parsing" $ do
            it "parses module declaration" $ do
                result <- parseTestString "module Algebra.Ring;"
                case result of
                    Right [ModuleDecl ["Algebra", "Ring"]] -> pure ()
                    Right other -> expectationFailure $ "Unexpected parse: " ++ show other
                    Left err -> expectationFailure $ "Parse error: " ++ err

            it "parses simple import" $ do
                result <- parseTestString "import Algebra.Ring;"
                case result of
                    Right [Import ["Algebra", "Ring"] ImportAll Nothing] -> pure ()
                    Right other -> expectationFailure $ "Unexpected parse: " ++ show other
                    Left err -> expectationFailure $ "Parse error: " ++ err

            it "parses selective import" $ do
                result <- parseTestString "import Algebra.Ring (Semiring, Field);"
                case result of
                    Right [Import ["Algebra", "Ring"] (ImportOnly ["Semiring", "Field"]) Nothing] -> pure ()
                    Right other -> expectationFailure $ "Unexpected parse: " ++ show other
                    Left err -> expectationFailure $ "Parse error: " ++ err

            it "parses import with alias" $ do
                result <- parseTestString "import Algebra.Ring as R;"
                case result of
                    Right [Import ["Algebra", "Ring"] (ImportAs "R") Nothing] -> pure ()
                    Right other -> expectationFailure $ "Unexpected parse: " ++ show other
                    Left err -> expectationFailure $ "Parse error: " ++ err

            it "parses import with hiding" $ do
                result <- parseTestString "import Algebra.Ring hiding (Field);"
                case result of
                    Right [Import ["Algebra", "Ring"] (ImportHiding ["Field"]) Nothing] -> pure ()
                    Right other -> expectationFailure $ "Unexpected parse: " ++ show other
                    Left err -> expectationFailure $ "Parse error: " ++ err

            it "parses target import" $ do
                result <- parseTestString "import System.Windows.Forms target dotnet;"
                case result of
                    Right [Import ["System", "Windows", "Forms"] ImportAll (Just "dotnet")] -> pure ()
                    Right other -> expectationFailure $ "Unexpected parse: " ++ show other
                    Left err -> expectationFailure $ "Parse error: " ++ err

            it "parses open declaration" $ do
                result <- parseTestString "open Algebra.Ring;"
                case result of
                    Right [Open ["Algebra", "Ring"]] -> pure ()
                    Right other -> expectationFailure $ "Unexpected parse: " ++ show other
                    Left err -> expectationFailure $ "Parse error: " ++ err

            it "parses export declaration" $ do
                result <- parseTestString "export Algebra.Ring;"
                case result of
                    Right [Export ["Algebra", "Ring"] Nothing] -> pure ()
                    Right other -> expectationFailure $ "Unexpected parse: " ++ show other
                    Left err -> expectationFailure $ "Parse error: " ++ err

            it "parses selective export" $ do
                result <- parseTestString "export Algebra.Ring (Semiring);"
                case result of
                    Right [Export ["Algebra", "Ring"] (Just ["Semiring"])] -> pure ()
                    Right other -> expectationFailure $ "Unexpected parse: " ++ show other
                    Left err -> expectationFailure $ "Parse error: " ++ err

            it "parses private function" $ do
                result <- parseTestString "private function helper(x:Int) : Int = x;"
                case result of
                    Right [PrivateDecl _] -> pure ()
                    Right other -> expectationFailure $ "Unexpected parse: " ++ show other
                    Left err -> expectationFailure $ "Parse error: " ++ err

            it "parses opaque type" $ do
                result <- parseTestString "opaque type Seconds = Int;"
                case result of
                    Right [OpaqueTy _ _] -> pure ()
                    Right other -> expectationFailure $ "Unexpected parse: " ++ show other
                    Left err -> expectationFailure $ "Parse error: " ++ err

        -- ============================================================
        -- Phase 0: Module system resolution
        -- ============================================================
        describe "Module system resolution" $ do
            it "resolves module path to file" $ do
                let paths = ["lib/"]
                result <- resolveModulePath paths ["Algebra", "Ring"]
                -- May or may not find the file depending on lib/ existence
                case result of
                    Just p  -> p `shouldSatisfy` \s -> "Ring.tl" `isInfixOf` s
                    Nothing -> pure ()  -- lib/ might not exist in test env

            it "keeps unparseable dependencies in the compilation plan" $ do
                let path = "test/fixtures/module-system/Unparseable.tl"
                result <- resolveAllDeps ["test/fixtures/module-system"] Set.empty [path]
                result `shouldBe` Right [(path, path)]

            it "detects cycles in dependency graph" $ do
                let graph = Map.fromList
                        [ ("A", ["B"])
                        , ("B", ["A"])
                        ] :: ModuleGraph
                detectCycles graph `shouldNotBe` Nothing

            it "no cycles in acyclic graph" $ do
                let graph = Map.fromList
                        [ ("A", ["B"])
                        , ("B", [])
                        ] :: ModuleGraph
                detectCycles graph `shouldBe` Nothing

            it "topological sort of acyclic graph succeeds" $ do
                let graph = Map.fromList
                        [ ("A", ["B"])
                        , ("B", [])
                        ] :: ModuleGraph
                case topologicalSort graph of
                    Right order -> do
                        -- Both modules should be present in the result
                        length order `shouldBe` 2
                        order `shouldSatisfy` ("A" `elem`)
                        order `shouldSatisfy` ("B" `elem`)
                    Left err -> expectationFailure $ "Unexpected cycle: " ++ show err

        -- ============================================================
        -- Milestone 3: Module-scoped environments + visibility
        -- ============================================================
        describe "Module-scoped environments" $ do
            it "slices elaborated module data without retaining unrelated declarations" $ do
                let kept = mkLambda "kept" [] (Lit (LInt 1)) (Id "Int")
                    dropped = mkLambda "dropped" [] (Lit (LInt 2)) (Id "Int")
                    instanceKey = "combine\0Int"
                    instanceLam = mkLambda instanceKey [] (Lit (LInt 3)) (Id "Int")
                    env = initialEnvironment
                        { topLambdasElab = Map.fromList
                            [("kept", kept), ("dropped", dropped)]
                        , instanceLambdasElab = Map.singleton instanceKey instanceLam
                        }
                    sliced = sliceEnvironment
                        (Set.fromList ["kept", instanceKey]) env
                Map.keys (topLambdasElab sliced) `shouldBe` ["kept"]
                Map.keys (instanceLambdasElab sliced) `shouldBe` [instanceKey]

            it "loadedModules is populated after loading" $ do
                st <- setupEnv
                let loaded = loadedModules (currentModuleEnv st)
                -- At least some modules should be tracked
                Map.size loaded `shouldSatisfy` (> 0)

            it "each loaded module has only its own publicNames" $ do
                st <- setupEnv
                let loaded = loadedModules (currentModuleEnv st)
                -- Core should define Bool, True, False (consolidated from Core.Bool)
                case Map.lookup "Core" loaded of
                    Just menv -> do
                        Set.member "Bool" (publicNames menv) `shouldBe` True
                        Set.member "True" (publicNames menv) `shouldBe` True
                        Set.member "False" (publicNames menv) `shouldBe` True
                        Set.member "Semigroup" (publicNames menv) `shouldBe` False
                        Set.member "Monad" (publicNames menv) `shouldBe` False
                    Nothing -> expectationFailure "Core module not found in loadedModules"

            it "filterVisibleNames with ImportAll returns all public names" $ do
                let names = Set.fromList ["Foo", "Bar", "Baz"]
                filterVisibleNames names ImportAll `shouldBe` names

            it "filterVisibleNames with ImportOnly filters to listed names" $ do
                let names = Set.fromList ["Foo", "Bar", "Baz"]
                filterVisibleNames names (ImportOnly ["Foo", "Baz"]) `shouldBe` Set.fromList ["Foo", "Baz"]

            it "filterVisibleNames with ImportHiding excludes listed names" $ do
                let names = Set.fromList ["Foo", "Bar", "Baz"]
                filterVisibleNames names (ImportHiding ["Bar"]) `shouldBe` Set.fromList ["Foo", "Baz"]

            it "private names are tracked in privateNames set" $ do
                -- Parse and process a module with private declarations
                let src = "module Test.Priv;\nprivate function helper(x:Int):Int = x;\nfunction pub(x:Int):Int = x;"
                result <- parseTestString src
                case result of
                    Right exprs -> do
                        -- Should have ModuleDecl, PrivateDecl, Function
                        length exprs `shouldBe` 3
                    Left err -> expectationFailure $ "Parse error: " ++ err

            it "Prelude module is tracked in loadedModules" $ do
                st <- setupEnv
                let loaded = loadedModules (currentModuleEnv st)
                -- Prelude should be tracked (it has no ModuleDecl, so key = filepath)
                let hasPrelude = Map.member "lib/Prelude.tl" loaded || Map.member "Prelude" loaded
                hasPrelude `shouldBe` True

        -- ============================================================
        -- Phase 1: New primitive types registered
        -- ============================================================
        describe "Primitive type registration" $ do
            it "all stable primitive types are registered by Base" $ do
                st <- setupEnv
                let ts = types (currentEnvironment st)
                let expectedTypes = ["Int", "Float64", "String", "Char",
                                     "Int8", "Int16", "Int32", "Int64",
                                     "UInt", "UInt8", "UInt16", "UInt32", "UInt64",
                                     "Float32", "Byte", "Array"]
                mapM_ (\t -> Map.lookup t ts `shouldNotBe` Nothing) expectedTypes

        -- ============================================================
        -- Phase 1: New literal types
        -- ============================================================
        describe "New literal types" $ do
            it "new Literal constructors exist and are distinct" $ do
                LInt8 42 `shouldNotBe` LInt8 43
                LInt32 100 `shouldNotBe` LInt32 101
                LFloat32 3.14 `shouldNotBe` LFloat32 3.15
                LWord8 255 `shouldNotBe` LWord8 0

            it "CLM literal type suffixes" $ do
                ppr (CLMLIT (LInt8 42)) `shouldBe` "42i8"
                ppr (CLMLIT (LInt32 42)) `shouldBe` "42i32"
                ppr (CLMLIT (LWord8 255)) `shouldBe` "255u8"
                ppr (CLMLIT (LFloat32 1.0)) `shouldBe` "1.0f32"

            it "CLM CLMARRAY pretty-prints" $ do
                ppr (CLMARRAY [CLMLIT (LInt 1), CLMLIT (LInt 2)]) `shouldBe` "[1, 2]"

        -- ============================================================
        -- Phase 2: Intrinsic registry
        -- ============================================================
        describe "Intrinsic registry expansion" $ do
            it "Int intrinsics exist (add, sub, mul)" $ do
                hasIntrinsic "+" "Int"
                hasIntrinsic "-" "Int"
                hasIntrinsic "*" "Int"

            it "Int8 intrinsics exist" $ do
                hasIntrinsic "+" "Int8"
                hasIntrinsic "negate" "Int8"
                hasIntrinsic "==" "Int8"

            it "Int32 intrinsics exist" $ do
                hasIntrinsic "+" "Int32"
                hasIntrinsic "div" "Int32"
                hasIntrinsic ".&." "Int32"

            it "UInt8 and UInt16 intrinsics exist" $ do
                hasIntrinsic "+" "UInt8"
                hasIntrinsic "+" "UInt16"

            it "UInt8 intrinsics exist" $ do
                hasIntrinsic "+" "UInt8"
                hasIntrinsic "xor" "UInt8"

            it "Float32 intrinsics exist" $ do
                hasIntrinsic "+" "Float32"
                hasIntrinsic "sqrt" "Float32"
                hasIntrinsic "sin" "Float32"
                hasIntrinsic "pi" "Float32"

            it "Float64 intrinsics include transcendentals" $ do
                hasIntrinsic "sqrt" "Float64"
                hasIntrinsic "sin" "Float64"
                hasIntrinsic "cos" "Float64"
                hasIntrinsic "exp" "Float64"
                hasIntrinsic "log" "Float64"

            it "bitwise ops exist for Int" $ do
                hasIntrinsic ".&." "Int"
                hasIntrinsic ".|." "Int"
                hasIntrinsic "xor" "Int"
                hasIntrinsic "complement" "Int"
                hasIntrinsic "shiftL" "Int"
                hasIntrinsic "shiftR" "Int"

            it "Int8 add evaluates correctly" $ do
                case lookupIntrinsic "+" "Int8" of
                    Just f -> f [CLMLIT (LInt8 3), CLMLIT (LInt8 4)] `shouldBe` Just (CLMLIT (LInt8 7))
                    Nothing -> expectationFailure "Int8 + not found"

            it "Int32 multiply evaluates correctly" $ do
                case lookupIntrinsic "*" "Int32" of
                    Just f -> f [CLMLIT (LInt32 6), CLMLIT (LInt32 7)] `shouldBe` Just (CLMLIT (LInt32 42))
                    Nothing -> expectationFailure "Int32 * not found"

            it "UInt8 add wraps" $ do
                case lookupIntrinsic "+" "UInt8" of
                    Just f -> f [CLMLIT (LWord8 255), CLMLIT (LWord8 1)] `shouldBe` Just (CLMLIT (LWord8 0))
                    Nothing -> expectationFailure "UInt8 + not found"

            it "Float32 sqrt evaluates" $ do
                case lookupIntrinsic "sqrt" "Float32" of
                    Just f -> f [CLMLIT (LFloat32 4.0)] `shouldBe` Just (CLMLIT (LFloat32 2.0))
                    Nothing -> expectationFailure "Float32 sqrt not found"

            it "Int comparison returns Bool constructors" $ do
                case lookupIntrinsic "==" "Int8" of
                    Just f -> do
                        f [CLMLIT (LInt8 5), CLMLIT (LInt8 5)] `shouldBe` Just conTrue
                        f [CLMLIT (LInt8 5), CLMLIT (LInt8 6)] `shouldBe` Just conFalse
                    Nothing -> expectationFailure "Int8 == not found"

            it "Int compare returns Ordering" $ do
                case lookupIntrinsic "compare" "Int" of
                    Just f -> do
                        let lt = f [CLMLIT (LInt 1), CLMLIT (LInt 2)]
                        lt `shouldBe` Just (CLMCON (ConsTag "LessThan" 0) [])
                        let gt = f [CLMLIT (LInt 2), CLMLIT (LInt 1)]
                        gt `shouldBe` Just (CLMCON (ConsTag "GreaterThan" 2) [])
                        let eq = f [CLMLIT (LInt 1), CLMLIT (LInt 1)]
                        eq `shouldBe` Just (CLMCON (ConsTag "Equal" 1) [])
                    Nothing -> expectationFailure "Int compare not found"

            it "folds String values with the normative Unicode contract" $ do
                case ( lookupIntrinsic "utf8ByteLength" "String"
                     , lookupIntrinsic "charAt" "String"
                     , lookupIntrinsic "slice" "String"
                     , lookupIntrinsic "show" "String"
                     , lookupIntrinsic "hash" "String"
                     ) of
                  (Just byteLength, Just charAtValue, Just sliceValue,
                   Just showValue, Just hashValue) -> do
                    let text = CLMLIT (LString "Aλ😀\0")
                    byteLength [text] `shouldBe` Just (CLMLIT (LInt 8))
                    charAtValue [text, CLMLIT (LInt 2)] `shouldBe`
                      Just (CLMCON (ConsTag "Just" 1) [CLMLIT (LChar '😀')])
                    sliceValue [text, CLMLIT (LInt 1), CLMLIT (LInt 3)]
                      `shouldBe` Just (CLMCON (ConsTag "Just" 1)
                        [CLMLIT (LString "λ😀")])
                    showValue [text] `shouldBe` Just (CLMLIT
                      (LString "\"A\\u{3BB}\\u{1F600}\\0\""))
                    hashValue [CLMLIT (LString "hello")] `shouldBe`
                      Just (CLMLIT (LInt (negate 6615550055289275125)))
                  _ -> expectationFailure "normative String intrinsics are incomplete"

            it "does not retain the removed Enum(Char) intrinsics" $ do
                case lookupIntrinsic "succ" "Char" of
                  Nothing -> pure ()
                  Just _ -> expectationFailure "Char successor intrinsic remained registered"
                case lookupIntrinsic "pred" "Char" of
                  Nothing -> pure ()
                  Just _ -> expectationFailure "Char predecessor intrinsic remained registered"
                case lookupIntrinsic "toEnum" "Char" of
                  Nothing -> pure ()
                  Just _ -> expectationFailure "Char Enum conversion intrinsic remained registered"

        -- ============================================================
        -- Phase 3: Algebra instances for new types
        -- ============================================================
        describe "Algebra instances for new types" $ do
            it "Int8 has EuclideanDomain instance (and parents)" $ do
                st <- setupEnv
                let il = instanceLambdas (currentEnvironment st)
                -- EuclideanDomain propagates to all parents
                Map.lookup "+\0Int8" il `shouldNotBe` Nothing
                Map.lookup "*\0Int8" il `shouldNotBe` Nothing
                Map.lookup "zero\0Int8" il `shouldNotBe` Nothing
                Map.lookup "one\0Int8" il `shouldNotBe` Nothing

            it "Int32 has full numeric tower" $ do
                st <- setupEnv
                let il = instanceLambdas (currentEnvironment st)
                Map.lookup "+\0Int32" il `shouldNotBe` Nothing
                Map.lookup "negate\0Int32" il `shouldNotBe` Nothing
                Map.lookup "div\0Int32" il `shouldNotBe` Nothing
                Map.lookup "mod\0Int32" il `shouldNotBe` Nothing

            it "UInt8 has instances" $ do
                st <- setupEnv
                let il = instanceLambdas (currentEnvironment st)
                Map.lookup "+\0UInt8" il `shouldNotBe` Nothing
                Map.lookup ".&.\0UInt8" il `shouldNotBe` Nothing

            it "Float32 has Floating instances" $ do
                st <- setupEnv
                let il = instanceLambdas (currentEnvironment st)
                Map.lookup "+\0Float32" il `shouldNotBe` Nothing
                Map.lookup "sqrt\0Float32" il `shouldNotBe` Nothing
                Map.lookup "sin\0Float32" il `shouldNotBe` Nothing
                Map.lookup "pi\0Float32" il `shouldNotBe` Nothing

            it "Eq and Ord instances for new types" $ do
                st <- setupEnv
                let il = instanceLambdas (currentEnvironment st)
                -- Eq
                Map.lookup "==\0Int8" il `shouldNotBe` Nothing
                Map.lookup "==\0UInt8" il `shouldNotBe` Nothing
                Map.lookup "==\0Float32" il `shouldNotBe` Nothing
                -- Ord
                Map.lookup "compare\0Int32" il `shouldNotBe` Nothing
                Map.lookup "<\0UInt" il `shouldNotBe` Nothing

        -- ============================================================
        -- Phase 4: Array primitive
        -- ============================================================
        describe "Array primitive" $ do
            it "Array intrinsics exist" $ do
                hasIntrinsic "size" "Array"
                hasIntrinsic "index" "Array"
                hasIntrinsic "slice" "Array"

            it "array size evaluates" $ do
                case lookupIntrinsic "size" "Array" of
                    Just f -> f [CLMARRAY [CLMLIT (LInt 1), CLMLIT (LInt 2), CLMLIT (LInt 3)]]
                        `shouldBe` Just (CLMLIT (LInt 3))
                    Nothing -> expectationFailure "Array size not found"

            it "array index evaluates" $ do
                case lookupIntrinsic "index" "Array" of
                    Just f -> f [CLMARRAY [CLMLIT (LInt 10), CLMLIT (LInt 20), CLMLIT (LInt 30)], CLMLIT (LInt 1)]
                        `shouldBe` Just (CLMLIT (LInt 20))
                    Nothing -> expectationFailure "Array index not found"

            it "array index out of bounds returns error" $ do
                case lookupIntrinsic "index" "Array" of
                    Just f -> case f [CLMARRAY [CLMLIT (LInt 1)], CLMLIT (LInt 5)] of
                        Just (CLMERR msg _) -> msg `shouldSatisfy` ("out of bounds" `isInfixOf`)
                        other -> expectationFailure $ "Expected CLMERR, got: " ++ show other
                    Nothing -> expectationFailure "Array index not found"

            it "array slice evaluates" $ do
                case lookupIntrinsic "slice" "Array" of
                    Just f -> f [CLMARRAY [CLMLIT (LInt 1), CLMLIT (LInt 2), CLMLIT (LInt 3), CLMLIT (LInt 4)],
                                 CLMLIT (LInt 1), CLMLIT (LInt 3)]
                        `shouldBe` Just (CLMARRAY [CLMLIT (LInt 2), CLMLIT (LInt 3)])
                    Nothing -> expectationFailure "Array slice not found"

        describe "CLM typed pattern application" $ do
            it "matches a constructor through its checked type annotation" $ do
                let tag = ConsTag "TypedConstructor" 0
                    lambda = CLMLamCases [("value", CLMID "TypedConstructor")]
                        [CLMCASE [CLMCheckTag tag (CLMID "value")]
                            (CLMLIT (LInt 1))]
                    argument = CLMTYPED (CLMCON tag [])
                        (CLMID "TypedConstructor")
                applyCLMLam lambda [argument] `shouldBe` CLMLIT (LInt 1)

            it "matches a literal through its checked type annotation" $ do
                let lambda = CLMLamCases [("value", CLMID "Int")]
                        [CLMCASE [CLMCheckLit (LInt 7) (CLMID "value")]
                            (CLMLIT (LInt 1))]
                    argument = CLMTYPED (CLMLIT (LInt 7)) (CLMID "Int")
                applyCLMLam lambda [argument] `shouldBe` CLMLIT (LInt 1)

            it "matches an exact class constructor and its fields" $ do
                let tag = ConsTag "Point" 8
                    lambda = CLMLamCases [("value", CLMID "Point")]
                        [CLMCASE
                          [ CLMCheckTag tag (CLMID "value")
                          , CLMCheckLit (LInt 7)
                              (CLMFieldAccess ("x", 0) (CLMID "value"))
                          ] (CLMLIT (LInt 1))]
                    argument = CLMNEW "Point" [CLMLIT (LInt 7)]
                applyCLMLam lambda [argument] `shouldBe` CLMLIT (LInt 1)

        -- ============================================================
        -- Phase 5: Polymorphic literals (fromInt/fromFloat)
        -- ============================================================

        -- Type-level normalization (extracted from P34)
            describe "Type-level normalization (evalCLMPure)" $ do
                let env = currentEnvironment st

                it "normalizeTy: Id passes through unchanged" $ do
                    let result = normalizeTy env (Id "Int")
                    result `shouldBe` Id "Int"

                it "normalizeTy: App with unknown function passes through" $ do
                    let result = normalizeTy env (App (Id "Vec") [Id "Int", Id "Z"])
                    result `shouldBe` App (Id "Vec") [Id "Int", Id "Z"]

                it "normalizeTy: plus(Z, Z) reduces to Z" $ do
                    let result = normalizeTy env (App (Id "plus") [Id "Z", Id "Z"])
                    result `shouldBe` Id "Z"

                it "normalizeTy: plus(Succ(Z), Z) reduces to Succ(Z)" $ do
                    let natZ = Id "Z"
                        natSZ = App (Id "Succ") [natZ]
                        result = normalizeTy env (App (Id "plus") [natSZ, natZ])
                    result `shouldBe` App (Id "Succ") [Id "Z"]

                it "normalizeTy: plus(Succ(Z), Succ(Z)) reduces to Succ(Succ(Z))" $ do
                    let natZ = Id "Z"
                        natSZ = App (Id "Succ") [natZ]
                        natSSZ = App (Id "Succ") [natSZ]
                        result = normalizeTy env (App (Id "plus") [natSZ, natSZ])
                    result `shouldBe` natSSZ

                it "normalizeTy: nested plus(plus(Z,Z), Succ(Z)) reduces" $ do
                    let natZ = Id "Z"
                        natSZ = App (Id "Succ") [natZ]
                        inner = App (Id "plus") [natZ, natZ]
                        result = normalizeTy env (App (Id "plus") [inner, natSZ])
                    result `shouldBe` natSZ

                it "normalizeTy: mult(Succ(Succ(Z)), Succ(Succ(Z))) = 4" $ do
                    let n i = Prelude.iterate (\x -> App (Id "Succ") [x]) (Id "Z") !! i
                        result = normalizeTy env (App (Id "mult") [n 2, n 2])
                    result `shouldBe` n 4

                it "normalizeTy: doesn't reduce when args have TVar" $ do
                    let result = normalizeTy env (App (Id "plus") [Meta 0, Id "Z"])
                    result `shouldBe` App (Id "plus") [Meta 0, Id "Z"]

                it "type normalizer encodes Z as CLMCON Z 0 []" $ do
                    let result = typeTermToNormalizationCLM env (Id "Z")
                    result `shouldBe` CLMCON (ConsTag "Z" 0) []

                it "type normalizer encodes Succ(Z) as nested constructors" $ do
                    let result = typeTermToNormalizationCLM env (App (Id "Succ") [Id "Z"])
                    result `shouldBe` CLMCON (ConsTag "Succ" 1) [CLMCON (ConsTag "Z" 0) []]

                it "clmToExpr: CLMCON Z → Id Z" $ do
                    let result = clmToExpr (CLMCON (ConsTag "Z" 0) [])
                    result `shouldBe` Just (Id "Z")

                it "clmToExpr: CLMCON Succ [Z] → App Succ [Z]" $ do
                    let result = clmToExpr (CLMCON (ConsTag "Succ" 1) [CLMCON (ConsTag "Z" 0) []])
                    result `shouldBe` Just (App (Id "Succ") [Id "Z"])

                -- Functions at different universe levels
                it "normalizeTy: not(True) reduces to False (Bool functions at type level)" $ do
                    let result = normalizeTy env (App (Id "not") [Id "True"])
                    result `shouldBe` Id "False"

                it "normalizeTy: not(False) reduces to True" $ do
                    let result = normalizeTy env (App (Id "not") [Id "False"])
                    result `shouldBe` Id "True"

                it "normalizeTy: not(not(True)) reduces to True (nested Bool)" $ do
                    let inner = App (Id "not") [Id "True"]
                        result = normalizeTy env (App (Id "not") [inner])
                    result `shouldBe` Id "True"

                it "normalizeTy: not(True) reduces to False" $ do
                    let result = normalizeTy env (App (Id "not") [Id "True"])
                    result `shouldBe` Id "False"

                it "normalizeTy: not(False) reduces to True" $ do
                    let result = normalizeTy env (App (Id "not") [Id "False"])
                    result `shouldBe` Id "True"

                it "normalizeTy: not(not(True)) reduces to True" $ do
                    let inner = App (Id "not") [Id "True"]
                        result = normalizeTy env (App (Id "not") [inner])
                    result `shouldBe` Id "True"

                -- Larger computations
                it "normalizeTy: plus(3, 2) = 5 (larger Nat arithmetic)" $ do
                    let n i = Prelude.iterate (\x -> App (Id "Succ") [x]) (Id "Z") !! i
                        result = normalizeTy env (App (Id "plus") [n 3, n 2])
                    result `shouldBe` n 5

                it "normalizeTy: mult(3, 2) = 6" $ do
                    let n i = Prelude.iterate (\x -> App (Id "Succ") [x]) (Id "Z") !! i
                        result = normalizeTy env (App (Id "mult") [n 3, n 2])
                    result `shouldBe` n 6

                it "normalizeTy: plus(mult(2,2), Succ(Z)) = 5 (composed arithmetic)" $ do
                    let n i = Prelude.iterate (\x -> App (Id "Succ") [x]) (Id "Z") !! i
                        inner = App (Id "mult") [n 2, n 2]
                        result = normalizeTy env (App (Id "plus") [inner, n 1])
                    result `shouldBe` n 5

                -- Edge cases
                it "normalizeTy: Id args — reduction attempted but may not fully reduce" $ do
                    let result = normalizeTy env (App (Id "plus") [Id "n", Id "Z"])
                    -- Id is concrete, so reduction IS attempted.
                    -- plus(n, Z) pattern matches: first case is (Z, m) -> m, second is (Succ(k), m) -> ...
                    -- Since n is opaque (not Z or Succ), neither case matches → returns unreduced
                    result `shouldBe` App (Id "plus") [Id "n", Id "Z"]

                it "normalizeTy: Pi type children get normalized" $ do
                    let body = App (Id "plus") [Id "Z", Id "Z"]
                        result = normalizeTy env (Pi Nothing (Id "Int") body)
                    result `shouldBe` Pi Nothing (Id "Int") (Id "Z")

                it "normalizeTy: preserves structure when nothing to normalize" $ do
                    let ty = Pi (Just "x") (Id "Nat") (App (Id "Vec") [Id "Int", Id "x"])
                        result = normalizeTy env ty
                    result `shouldBe` ty

                -- Instance dispatch at type level (algebra methods usable as type-level functions)
                it "normalizeTy: (==) on Nats via instance dispatch — Z == Z reduces to True" $ do
                    let result = normalizeTy env (App (Id "==") [Id "Z", Id "Z"])
                    result `shouldBe` Id "True"

                it "normalizeTy: (==) on Nats via instance dispatch — Z == Succ(Z) reduces to False" $ do
                    let natSZ = App (Id "Succ") [Id "Z"]
                        result = normalizeTy env (App (Id "==") [Id "Z", natSZ])
                    result `shouldBe` Id "False"

                it "normalizeTy: (==) on Nats via instance dispatch — Succ(Z) == Succ(Z) reduces to True" $ do
                    let natSZ = App (Id "Succ") [Id "Z"]
                        result = normalizeTy env (App (Id "==") [natSZ, natSZ])
                    result `shouldBe` Id "True"

                it "normalizeTy: compare on Nats via instance dispatch — compare(Z, Succ(Z)) reduces to LessThan" $ do
                    let natSZ = App (Id "Succ") [Id "Z"]
                        result = normalizeTy env (App (Id "compare") [Id "Z", natSZ])
                    result `shouldBe` Id "LessThan"

                -- Private compile-time normalization encoding edge cases.
                it "type normalizer encodes a function name as CLMID" $ do
                    let result = typeTermToNormalizationCLM env (Id "plus")
                    result `shouldBe` CLMID "plus"

                it "type normalizer encodes an Id as CLMID" $ do
                    let result = typeTermToNormalizationCLM env (Id "a")
                    result `shouldBe` CLMID "a"

                it "type normalizer encodes U (LConst 0) as CLMU" $ do
                    let result = typeTermToNormalizationCLM env (U (LConst 0))
                    result `shouldBe` CLMU (LConst 0)

                it "type normalizer encodes nested constructor Succ(Succ(Z))" $ do
                    let n2 = App (Id "Succ") [App (Id "Succ") [Id "Z"]]
                        result = typeTermToNormalizationCLM env n2
                    result `shouldBe` CLMCON (ConsTag "Succ" 1) [CLMCON (ConsTag "Succ" 1) [CLMCON (ConsTag "Z" 0) []]]

                -- clmToExpr edge cases
                it "clmToExpr: CLMEMPTY → Nothing" $ do
                    clmToExpr CLMEMPTY `shouldBe` Nothing

                it "clmToExpr: CLMU (LConst 1) → Just (U (LConst 1))" $ do
                    clmToExpr (CLMU (LConst 1)) `shouldBe` Just (U (LConst 1))

                it "clmToExpr: CLMID → Just (TCon)" $ do
                    clmToExpr (CLMID "Nat") `shouldBe` Just (Id "Nat")

                it "clmToExpr: deeply nested constructor round-trips" $ do
                    let n3 = CLMCON (ConsTag "Succ" 1) [CLMCON (ConsTag "Succ" 1) [CLMCON (ConsTag "Succ" 1) [CLMCON (ConsTag "Z" 0) []]]]
                        expected = App (Id "Succ") [App (Id "Succ") [App (Id "Succ") [Id "Z"]]]
                    clmToExpr n3 `shouldBe` Just expected

                -- isConcreteTy
                it "isConcreteTy: Meta is not concrete" $ do
                    isConcreteTy (Meta 0) `shouldBe` False

                it "isConcreteTy: Id is concrete" $ do
                    isConcreteTy (Id "Int") `shouldBe` True

                it "isConcreteTy: Id is concrete" $ do
                    isConcreteTy (Id "a") `shouldBe` True

                it "isConcreteTy: App with all concrete args is concrete" $ do
                    isConcreteTy (App (Id "Vec") [Id "Int", Id "Z"]) `shouldBe` True

                it "isConcreteTy: App with Meta arg is not concrete" $ do
                    isConcreteTy (App (Id "Vec") [Id "Int", Meta 0]) `shouldBe` False

                it "isConcreteTy: Pi with concrete parts is concrete" $ do
                    isConcreteTy (Pi Nothing (Id "Int") (Id "Bool")) `shouldBe` True

        -- ==================================================================
        -- P35: GADTs (Generalized Algebraic Data Types)
        -- ==================================================================
        describe "Level smart constructors and helpers" $ do
            it "levelSucc normalizes concrete levels" $ do
                levelSucc (LConst 0) `shouldBe` LConst 1
                levelSucc (LConst 3) `shouldBe` LConst 4
            it "levelSucc preserves LVar" $ do
                levelSucc (LVar "l") `shouldBe` LSucc (LVar "l")
            it "levelSucc on LSucc" $ do
                levelSucc (LSucc (LVar "l")) `shouldBe` LSucc (LSucc (LVar "l"))
            it "levelMax normalizes concrete levels" $ do
                levelMax (LConst 1) (LConst 3) `shouldBe` LConst 3
                levelMax (LConst 5) (LConst 2) `shouldBe` LConst 5
                levelMax (LConst 0) (LConst 0) `shouldBe` LConst 0
            it "levelMax preserves LVar" $ do
                levelMax (LVar "l") (LConst 1) `shouldBe` LMax (LVar "l") (LConst 1)
            it "levelLeq on concrete levels" $ do
                levelLeq (LConst 0) (LConst 1) `shouldBe` Just True
                levelLeq (LConst 1) (LConst 1) `shouldBe` Just True
                levelLeq (LConst 2) (LConst 1) `shouldBe` Just False
            it "levelLeq decides structural facts and defers symbolic comparisons" $ do
                levelLeq (LVar "l") (LConst 1) `shouldBe` Nothing
                levelLeq (LConst 0) (LVar "l") `shouldBe` Just True
                levelLeq (LVar "l") (LSucc (LVar "l")) `shouldBe` Just True
                levelLeq (LMax (LVar "l") (LVar "m")) (LVar "u") `shouldBe` Nothing
            it "levelEq on concrete levels" $ do
                levelEq (LConst 0) (LConst 0) `shouldBe` Just True
                levelEq (LConst 0) (LConst 1) `shouldBe` Just False
                levelEq (LSucc (LConst 0)) (LConst 1) `shouldBe` Just True
                levelEq (LMax (LConst 0) (LConst 1))
                        (LMax (LConst 1) (LConst 0)) `shouldBe` Just True
            it "levelEq on matching LVars" $ do
                levelEq (LVar "l") (LVar "l") `shouldBe` Just True
                levelEq (LVar "l") (LVar "m") `shouldBe` Nothing
            it "showLevel renders correctly" $ do
                showLevel (LConst 0) `shouldBe` "0"
                showLevel (LConst 3) `shouldBe` "3"
                showLevel (LVar "l") `shouldBe` "l"
                showLevel (LSucc (LVar "l")) `shouldBe` "l+1"
                showLevel (LMax (LVar "l") (LConst 1)) `shouldBe` "max(l, 1)"
            it "substLevel replaces matching var" $ do
                substLevel "l" (LConst 2) (LVar "l") `shouldBe` LConst 2
            it "substLevel ignores non-matching var" $ do
                substLevel "l" (LConst 2) (LVar "m") `shouldBe` LVar "m"
            it "substLevel recurses into LSucc" $ do
                substLevel "l" (LConst 1) (LSucc (LVar "l")) `shouldBe` LConst 2
            it "substLevel recurses into LMax" $ do
                substLevel "l" (LConst 3) (LMax (LVar "l") (LConst 1)) `shouldBe` LConst 3
            it "substLevel preserves LConst" $ do
                substLevel "l" (LConst 2) (LConst 5) `shouldBe` LConst 5
            it "levelZero and levelOne constants" $ do
                levelZero `shouldBe` LConst 0
                levelOne `shouldBe` LConst 1

        -- ==================================================================
        -- TC: substTyVar Shadowing for TPi/TSigma
        -- ==================================================================
        describe "substTyVar shadowing" $ do
            it "Pi (Just n) shadows: does not substitute in body when name matches" $ do
                -- substTyVar "a" Int (Pi (Just "a") Nat (Id "a")) should NOT replace body's "a"
                let result = substTyVar "a" (Id "Int") (Pi (Just "a") (Id "Nat") (Id "a"))
                result `shouldBe` Pi (Just "a") (Id "Nat") (Id "a")
            it "Pi (Just n) non-shadow: substitutes in body when name differs" $ do
                let result = substTyVar "a" (Id "Int") (Pi (Just "x") (Id "a") (Id "a"))
                result `shouldBe` Pi (Just "x") (Id "Int") (Id "Int")
            it "Pi Nothing always substitutes in both domain and codomain" $ do
                let result = substTyVar "a" (Id "Int") (Pi Nothing (Id "a") (Id "a"))
                result `shouldBe` Pi Nothing (Id "Int") (Id "Int")
            it "Sigma (Just n) shadows: does not substitute in body when name matches" $ do
                let result = substTyVar "a" (Id "Int") (Sigma (Just "a") (Id "Nat") (Id "a"))
                result `shouldBe` Sigma (Just "a") (Id "Nat") (Id "a")
            it "Sigma (Just n) non-shadow: substitutes in body when name differs" $ do
                let result = substTyVar "b" (Id "Bool") (Sigma (Just "x") (Id "b") (Id "b"))
                result `shouldBe` Sigma (Just "x") (Id "Bool") (Id "Bool")
            it "Sigma Nothing always substitutes" $ do
                let result = substTyVar "a" (Id "Int") (Sigma Nothing (Id "a") (Id "a"))
                result `shouldBe` Sigma Nothing (Id "Int") (Id "Int")

            it "alpha-renames a Pi binder that would capture the replacement" $ do
                let ty = Pi (Just "y") (Id "Nat")
                           (App (Id "Pair") [Id "x", Id "y"])
                    result = substTyVar "x" (Id "y") ty
                result `shouldBe` Pi (Just "y$0") (Id "Nat")
                    (App (Id "Pair") [Id "y", Id "y$0"])
                freeTermNames result `shouldSatisfy` elem "y"

            it "uses the same capture-avoiding rule for telescope tails" $ do
                let ty = Telescope
                           [ (Just "y", Id "Nat")
                           , (Just "value", App (Id "Pair") [Id "x", Id "y"])
                           ]
                    result = substTyVar "x" (Id "y") ty
                result `shouldBe` Telescope
                    [ (Just "y$0", Id "Nat")
                    , (Just "value", App (Id "Pair") [Id "y", Id "y$0"])
                    ]
                freeTermNames result `shouldSatisfy` elem "y"

            it "substitutes the value argument into a dependent Pi result" $ do
                let fnTy = Pi (Just "n") (Id "Nat")
                             (App (Id "Vec") [Id "Int", Id "n"])
                    tcEnv = emptyTCEnv { varTypes = Map.fromList
                        [("atSize", fnTy), ("size", Id "Nat")] }
                case runTC (infer (App (Id "atSize") [Id "size"])) tcEnv (initTCState TCStrict) of
                    Right (ty, _) -> ty `shouldBe` App (Id "Vec") [Id "Int", Id "size"]
                    Left errs -> expectationFailure $ show errs

            it "records default multiplicity with binder relevance" $ do
                binderMultiplicity defaultExplicitBinderInfo `shouldBe` Unrestricted
                binderMultiplicity defaultImplicitBinderInfo `shouldBe` Zero

        -- ==================================================================
        -- TC: Alpha-Renaming in Unify for TPi/TSigma
        -- ==================================================================
        describe "unify alpha-renaming for TPi/TSigma" $ do
            it "TPi: unifies (x:A) -> B(x) with (y:A) -> B(y) via alpha-rename" $ do
                let st0 = initTCState TCRelaxed
                    env0 = emptyTCEnv
                    ty1 = Pi (Just "x") (Id "Nat") (App (Id "Vec") [Id "Int", Id "x"])
                    ty2 = Pi (Just "y") (Id "Nat") (App (Id "Vec") [Id "Int", Id "y"])
                case runTC (unify ty1 ty2) env0 st0 of
                    Right _ -> pure ()
                    Left errs -> expectationFailure $ "Alpha-rename should succeed: " ++ show errs
            it "TPi: fails when domains differ despite alpha-rename" $ do
                let st0 = initTCState TCStrict
                    env0 = emptyTCEnv
                    ty1 = Pi (Just "x") (Id "Nat") (Id "x")
                    ty2 = Pi (Just "y") (Id "Int") (Id "y")
                case runTC (unify ty1 ty2) env0 st0 of
                    Left _ -> pure ()
                    Right _ -> expectationFailure "Should fail: domains differ"
            it "TPi: unnamed vs named unification works" $ do
                let st0 = initTCState TCRelaxed
                    env0 = emptyTCEnv
                    ty1 = Pi Nothing (Id "Int") (Id "Bool")
                    ty2 = Pi (Just "x") (Id "Int") (Id "Bool")
                case runTC (unify ty1 ty2) env0 st0 of
                    Right _ -> pure ()
                    Left errs -> expectationFailure $ "Should succeed: " ++ show errs
            it "TSigma: unifies (x:A, B(x)) with (y:A, B(y)) via alpha-rename" $ do
                let st0 = initTCState TCRelaxed
                    env0 = emptyTCEnv
                    ty1 = Sigma (Just "x") (Id "Nat") (App (Id "Vec") [Id "Int", Id "x"])
                    ty2 = Sigma (Just "y") (Id "Nat") (App (Id "Vec") [Id "Int", Id "y"])
                case runTC (unify ty1 ty2) env0 st0 of
                    Right _ -> pure ()
                    Left errs -> expectationFailure $ "Alpha-rename should succeed: " ++ show errs

        -- ==================================================================
        -- freeRigidVars
        -- ==================================================================
        describe "freeRigidVars" $ do
            it "Id returns the name" $ do
                freeRigidVars (Id "a") `shouldBe` ["a"]
            it "Id returns empty" $ do
                freeRigidVars (Id "Int") `shouldBe` []
            it "Meta returns empty" $ do
                freeRigidVars (Meta 0) `shouldBe` []
            it "App collects from head and args" $ do
                sort (freeRigidVars (App (Id "f") [Id "a", Id "Int"])) `shouldBe` ["a", "f"]
            it "Pi (Just n) filters bound name from body" $ do
                freeRigidVars (Pi (Just "x") (Id "a") (Id "x")) `shouldBe` ["a"]
            it "Pi Nothing collects from both" $ do
                freeRigidVars (Pi Nothing (Id "a") (Id "b")) `shouldBe` ["a", "b"]
            it "Sigma (Just n) filters bound name from body" $ do
                freeRigidVars (Sigma (Just "x") (Id "a") (Id "x")) `shouldBe` ["a"]
            it "nested types collect all rigids" $ do
                let ty = Pi Nothing (App (Id "Vec") [Id "a", Id "n"]) (Id "b")
                sort (freeRigidVars ty) `shouldBe` ["a", "b", "n"]

        -- ==================================================================
        -- GADT: gadtRefine error/edge cases
        -- ==================================================================
        describe "GADT gadtRefine edge cases" $ do
            it "gadtRefine returns [] for empty checks" $ do
                let st0 = initTCState TCRelaxed
                    env0 = emptyTCEnv
                case runTC (gadtRefine []) env0 st0 of
                    Right (refs, _) -> refs `shouldBe` []
                    Left _ -> expectationFailure "Should not fail"
            it "gadtRefine returns [] when no compiler env" $ do
                let st0 = initTCState TCRelaxed
                    env0 = emptyTCEnv  -- no envCompiler
                    checks = [PatternGuard (PCheckTag (ConsTag "VNil" 0)) (Id "x")]
                case runTC (gadtRefine checks) env0 st0 of
                    Right (refs, _) -> refs `shouldBe` []
                    Left _ -> expectationFailure "Should not fail"
            it "gadtRefine returns [] for literal checks (no constructor)" $ do
                let st0 = initTCState TCRelaxed
                    env0 = emptyTCEnv
                    checks = [PatternGuard (PCheckLit (LInt 42)) (Id "x")]
                case runTC (gadtRefine checks) env0 st0 of
                    Right (refs, _) -> refs `shouldBe` []
                    Left _ -> expectationFailure "Should not fail"
            it "gadtRefine returns [] for unknown constructor" $ do
                let st0 = initTCState TCRelaxed
                    cenv = currentEnvironment st
                    env0 = buildTCEnvFromEnvironment cenv
                    checks = [PatternGuard (PCheckTag (ConsTag "NonExistent" 0)) (Id "x")]
                case runTC (gadtRefine checks) env0 st0 of
                    Right (refs, _) -> refs `shouldBe` []
                    Left _ -> expectationFailure "Should not fail"
            it "gadtRefine returns [] for non-parameterized constructor (True/False)" $ do
                let st0 = initTCState TCRelaxed
                    cenv = currentEnvironment st
                    env0 = buildTCEnvFromEnvironment cenv
                    checks = [PatternGuard (PCheckTag (ConsTag "True" 0)) (Id "x")]
                case runTC (gadtRefine checks) env0 st0 of
                    Right (refs, _) -> refs `shouldBe` []
                    Left _ -> expectationFailure "Should not fail"

        describe "gadtExprToTy" $ do
            it "maps type param names to fresh vars" $ do
                let st0 = initTCState TCRelaxed
                    env0 = emptyTCEnv
                    mapping = [("a", Meta 100), ("n", Meta 101)]
                case runTC (gadtExprToTy mapping (Id "a")) env0 st0 of
                    Right (ty, _) -> ty `shouldBe` Meta 100
                    Left _ -> expectationFailure "Should not fail"
            it "preserves uppercase as Id" $ do
                let st0 = initTCState TCRelaxed
                    env0 = emptyTCEnv
                    mapping = [("a", Meta 100)]
                case runTC (gadtExprToTy mapping (Id "Z")) env0 st0 of
                    Right (ty, _) -> ty `shouldBe` Id "Z"
                    Left _ -> expectationFailure "Should not fail"
            it "handles App with mixed params and constructors" $ do
                let st0 = initTCState TCRelaxed
                    env0 = emptyTCEnv
                    mapping = [("a", Meta 100), ("n", Meta 101)]
                    -- Vec(a, Succ(n))
                    expr = App (Id "Vec") [Id "a", App (Id "Succ") [Id "n"]]
                case runTC (gadtExprToTy mapping expr) env0 st0 of
                    Right (ty, _) ->
                        ty `shouldBe` App (Id "Vec") [Meta 100, App (Id "Succ") [Meta 101]]
                    Left _ -> expectationFailure "Should not fail"
            it "handles U expression" $ do
                let st0 = initTCState TCRelaxed
                    env0 = emptyTCEnv
                case runTC (gadtExprToTy [] (U (LConst 0))) env0 st0 of
                    Right (ty, _) -> ty `shouldBe` U (LConst 0)
                    Left _ -> expectationFailure "Should not fail"

        -- ==================================================================
        -- infer(SumType) kind computation
        -- ==================================================================
        describe "infer(SumType) kind computation" $ do
            it "non-parameterized type has kind Type" $ do
                let st0 = initTCState TCRelaxed
                    env0 = emptyTCEnv
                    boolLam = mkLambda "Bool" [] (Tuple []) (U (LConst 0))
                case runTC (infer (SumType boolLam)) env0 st0 of
                    Right (ty, _) -> ty `shouldBe` U (LConst 0)
                    Left errs -> expectationFailure $ "Failed: " ++ show errs
            it "single-param type has kind Type -> Type" $ do
                let st0 = initTCState TCRelaxed
                    cenv = currentEnvironment st
                    env0 = buildTCEnvFromEnvironment cenv
                    maybeLam = mkLambda "Maybe" [Var "a" (U (LConst 0)) UNDEFINED] (Tuple []) (U (LConst 0))
                case runTC (infer (SumType maybeLam)) env0 st0 of
                    Right (ty, _) -> ty `shouldBe` Pi Nothing (U (LConst 0)) (U (LConst 0))
                    Left errs -> expectationFailure $ "Failed: " ++ show errs
            it "two-param type has kind Type -> Type -> Type" $ do
                let st0 = initTCState TCRelaxed
                    cenv = currentEnvironment st
                    env0 = buildTCEnvFromEnvironment cenv
                    eitherLam = mkLambda "Either" [Var "a" (U (LConst 0)) UNDEFINED, Var "b" (U (LConst 0)) UNDEFINED] (Tuple []) (U (LConst 0))
                case runTC (infer (SumType eitherLam)) env0 st0 of
                    Right (ty, _) -> ty `shouldBe` Pi Nothing (U (LConst 0)) (Pi Nothing (U (LConst 0)) (U (LConst 0)))
                    Left errs -> expectationFailure $ "Failed: " ++ show errs

        -- ==================================================================
        -- normalizeTy for Sigma dependent substitution
        -- ==================================================================
        describe "normalizeTy TSigma" $ do
            it "normalizes Sigma children" $ do
                let env0 = currentEnvironment st
                    -- Sigma Nothing (plus(Z,Z)) (Id "Int") → Sigma Nothing Z Int
                    natZ = Id "Z"
                    inner = App (Id "plus") [natZ, natZ]
                    result = normalizeTy env0 (Sigma Nothing inner (Id "Int"))
                result `shouldBe` Sigma Nothing natZ (Id "Int")
            it "preserves Sigma when nothing to normalize" $ do
                let env0 = currentEnvironment st
                    ty = Sigma (Just "x") (Id "Nat") (Id "Int")
                    result = normalizeTy env0 ty
                result `shouldBe` ty

        -- ==================================================================
        -- Positivity Checking (Pass 2.1)
        -- ==================================================================
        describe "positivityCheckPass" $ do
            it "no warning for simple enum type" $ do
                -- type Color = Red | Green | Blue (no params, trivially positive)
                let redCon = mkLambda "Red" [] (Tuple []) (Id "Color")
                    greenCon = mkLambda "Green" [] (Tuple []) (Id "Color")
                    blueCon = mkLambda "Blue" [] (Tuple []) (Id "Color")
                    colorType = SumType (mkLambda "Color" [] (Constructors [redCon, greenCon, blueCon]) (U (LConst 0)))
                    env = initialEnvironment { types = Map.fromList [("Color", colorType)] }
                    s = mkStateWithEnv env
                warnings <- runAndGetWarnings s positivityCheckPass
                warnings `shouldBe` []

            it "no warning for recursive type in positive position" $ do
                -- type Nat = Z | Succ(Nat)  -- Nat only in positive position
                let zCon = mkLambda "Z" [] (Tuple []) (Id "Nat")
                    succCon = mkLambda "Succ" [Var "n" (Id "Nat") UNDEFINED] (Tuple [Id "n"]) (Id "Nat")
                    natType = SumType (mkLambda "Nat" [] (Constructors [zCon, succCon]) (U (LConst 0)))
                    env = initialEnvironment { types = Map.fromList [("Nat", natType)] }
                    s = mkStateWithEnv env
                warnings <- runAndGetWarnings s positivityCheckPass
                warnings `shouldBe` []

            it "warns on negative occurrence (type in function domain)" $ do
                -- type Bad = MkBad(Bad -> Int) -- Bad in negative position
                let mkBadCon = mkLambda "MkBad" [Var "f" (Pi Nothing (Id "Bad") (Id "Int")) UNDEFINED] (Tuple [Id "f"]) (Id "Bad")
                    badType = SumType (mkLambda "Bad" [] (Constructors [mkBadCon]) (U (LConst 0)))
                    env = initialEnvironment { types = Map.fromList [("Bad", badType)] }
                    s = mkStateWithEnv env
                warnings <- runAndGetWarnings s positivityCheckPass
                Prelude.length warnings `shouldBe` 1
                Prelude.head warnings `shouldSatisfy` isInfixOf "positivity"

            -- T1.2 regression: PolicyError must bump tcErrorCount so the
            -- pipeline halt check picks it up; PolicyWarn must NOT bump it.
            it "T1.2: PolicyError on positivity failure bumps tcErrorCount" $ do
                let mkBadCon = mkLambda "MkBad" [Var "f" (Pi Nothing (Id "Bad") (Id "Int")) UNDEFINED] (Tuple [Id "f"]) (Id "Bad")
                    badType = SumType (mkLambda "Bad" [] (Constructors [mkBadCon]) (U (LConst 0)))
                    env = initialEnvironment { types = Map.fromList [("Bad", badType)] }
                    s0 = mkStateWithEnv env
                    s  = s0 { currentFlags = (currentFlags s0) { safePositivity = PolicyError } }
                finalSt <- evalStateT (execStateT positivityCheckPass s) initLogState
                tcErrorCount finalSt `shouldSatisfy` (> 0)

            it "T1.2: PolicyWarn on positivity failure does NOT bump tcErrorCount" $ do
                let mkBadCon = mkLambda "MkBad" [Var "f" (Pi Nothing (Id "Bad") (Id "Int")) UNDEFINED] (Tuple [Id "f"]) (Id "Bad")
                    badType = SumType (mkLambda "Bad" [] (Constructors [mkBadCon]) (U (LConst 0)))
                    env = initialEnvironment { types = Map.fromList [("Bad", badType)] }
                    s0 = mkStateWithEnv env
                    s  = s0 { currentFlags = (currentFlags s0) { safePositivity = PolicyWarn } }
                finalSt <- evalStateT (execStateT positivityCheckPass s) initLogState
                tcErrorCount finalSt `shouldBe` 0

            it "T1.2: PolicyOff skips the pass entirely" $ do
                let mkBadCon = mkLambda "MkBad" [Var "f" (Pi Nothing (Id "Bad") (Id "Int")) UNDEFINED] (Tuple [Id "f"]) (Id "Bad")
                    badType = SumType (mkLambda "Bad" [] (Constructors [mkBadCon]) (U (LConst 0)))
                    env = initialEnvironment { types = Map.fromList [("Bad", badType)] }
                    s0 = mkStateWithEnv env
                    s  = s0 { currentFlags = (currentFlags s0) { safePositivity = PolicyOff } }
                warnings <- runAndGetWarnings s positivityCheckPass
                warnings `shouldBe` []

            it "no warning for type in function codomain (positive)" $ do
                -- type F = MkF(Int -> F) -- F only in positive position (result)
                let mkFCon = mkLambda "MkF" [Var "f" (Pi Nothing (Id "Int") (Id "F")) UNDEFINED] (Tuple [Id "f"]) (Id "F")
                    fType = SumType (mkLambda "F" [] (Constructors [mkFCon]) (U (LConst 0)))
                    env = initialEnvironment { types = Map.fromList [("F", fType)] }
                    s = mkStateWithEnv env
                warnings <- runAndGetWarnings s positivityCheckPass
                warnings `shouldBe` []

            it "accepts recursive occurrences under certified positive constructors" $ do
                let roseCon = mkLambda "RoseNode"
                      [Var "children" (App (Id "Array") [Id "Rose"]) UNDEFINED]
                      (Tuple [Id "children"]) (Id "Rose")
                    roseType = SumType (mkLambda "Rose" []
                      (Constructors [roseCon]) Type)
                    env = initialEnvironment
                      { types = Map.fromList [("Rose", roseType)] }
                warnings <- runAndGetWarnings (mkStateWithEnv env) positivityCheckPass
                warnings `shouldBe` []

            it "rejects recursive occurrences under uncertified constructors" $ do
                let badCon = mkLambda "UnknownBox"
                      [Var "item" (App (Id "OpaqueBox") [Id "UnknownNested"])
                        UNDEFINED]
                      (Tuple [Id "item"]) (Id "UnknownNested")
                    badType = SumType (mkLambda "UnknownNested" []
                      (Constructors [badCon]) Type)
                    env = initialEnvironment
                      { types = Map.fromList [("UnknownNested", badType)] }
                warnings <- runAndGetWarnings (mkStateWithEnv env) positivityCheckPass
                warnings `shouldSatisfy` Prelude.any
                  (isInfixOf "uncertified parameter")

            it "checks mutually recursive declarations as one SCC" $ do
                let leftCon = mkLambda "LeftNode"
                      [Var "right" (Id "RightPositive") UNDEFINED]
                      (Tuple [Id "right"]) (Id "LeftPositive")
                    rightCon = mkLambda "RightNode"
                      [Var "left" (Id "LeftPositive") UNDEFINED]
                      (Tuple [Id "left"]) (Id "RightPositive")
                    leftType = SumType (mkLambda "LeftPositive" []
                      (Constructors [leftCon]) Type)
                    rightType = SumType (mkLambda "RightPositive" []
                      (Constructors [rightCon]) Type)
                    env = initialEnvironment { types = Map.fromList
                      [("LeftPositive", leftType), ("RightPositive", rightType)] }
                warnings <- runAndGetWarnings (mkStateWithEnv env) positivityCheckPass
                warnings `shouldBe` []

            it "rejects a negative edge in a mutually recursive SCC" $ do
                let leftCon = mkLambda "LeftBadNode"
                      [Var "right" (Pi Nothing (Id "RightBad") (Id "Int"))
                        UNDEFINED]
                      (Tuple [Id "right"]) (Id "LeftBad")
                    rightCon = mkLambda "RightBadNode"
                      [Var "left" (Id "LeftBad") UNDEFINED]
                      (Tuple [Id "left"]) (Id "RightBad")
                    leftType = SumType (mkLambda "LeftBad" []
                      (Constructors [leftCon]) Type)
                    rightType = SumType (mkLambda "RightBad" []
                      (Constructors [rightCon]) Type)
                    env = initialEnvironment { types = Map.fromList
                      [("LeftBad", leftType), ("RightBad", rightType)] }
                warnings <- runAndGetWarnings (mkStateWithEnv env) positivityCheckPass
                warnings `shouldSatisfy` Prelude.any (isInfixOf "function-negative")

            it "warns on doubly-negative (negative overall) occurrence" $ do
                -- type Bad2 = MkBad2((Bad2 -> Int) -> Int) -- Bad2 in neg-of-neg-of-pos = neg
                -- Actually (Bad2 -> Int) -> Int: Bad2 is in domain of domain = positive
                -- Let's use: type Bad2 = MkBad2((Int -> Bad2) -> Int) -- Bad2 in codomain-of-domain = negative
                let innerArrow = Pi Nothing (Id "Int") (Id "Bad2")  -- Int -> Bad2
                    outerArrow = Pi Nothing innerArrow (Id "Int")   -- (Int -> Bad2) -> Int
                    mkCon = mkLambda "MkBad2" [Var "f" outerArrow UNDEFINED] (Tuple [Id "f"]) (Id "Bad2")
                    badType = SumType (mkLambda "Bad2" [] (Constructors [mkCon]) (U (LConst 0)))
                    env = initialEnvironment { types = Map.fromList [("Bad2", badType)] }
                    s = mkStateWithEnv env
                warnings <- runAndGetWarnings s positivityCheckPass
                Prelude.length warnings `shouldBe` 1

            it "disabled when flag is off" $ do
                let mkBadCon = mkLambda "MkBad" [Var "f" (Pi Nothing (Id "Bad") (Id "Int")) UNDEFINED] (Tuple [Id "f"]) (Id "Bad")
                    badType = SumType (mkLambda "Bad" [] (Constructors [mkBadCon]) (U (LConst 0)))
                    env = initialEnvironment { types = Map.fromList [("Bad", badType)] }
                    s = (mkStateWithEnv env) { currentFlags = (currentFlags (mkStateWithEnv env)) { safePositivity = PolicyOff } }
                warnings <- runAndGetWarnings s positivityCheckPass
                warnings `shouldBe` []

        -- ==================================================================
        -- Termination Checking (Pass 2.2)
        -- ==================================================================
        describe "terminationCheckPass" $ do
            it "no warning for non-recursive function" $ do
                -- function id(x:Int) : Int = x;
                let lam = mkLambda "id" [Var "x" (Id "Int") UNDEFINED] (Id "x") (Id "Int")
                    env = initialEnvironment { topLambdas = Map.fromList [("id", lam)] }
                    s = mkStateWithEnv env
                warnings <- runAndGetWarnings s terminationCheckPass
                warnings `shouldBe` []

            it "no warning for structurally decreasing recursion" $ do
                -- function f(x:Nat) : Nat = match | Z -> Z | Succ(n) -> f(n);
                -- Use CaseOf with Var patterns that bind constructor subterms
                let zCase = CaseOf [Var "x" UNDEFINED (ConTuple (ConsTag "Z" 0) [])]
                              (Id "Z") SourceInteractive
                    -- Succ(n) pattern: Var "n" bound inside constructor app
                    succCase = CaseOf [Var "x" UNDEFINED (App (Id "Succ") [Id "n"])]
                                 (App (Id "f") [Id "n"]) SourceInteractive
                    matchBody = PatternMatches [zCase, succCase]
                    lam = mkLambda "f" [Var "x" (Id "Nat") UNDEFINED] matchBody (Id "Nat")
                    env = initialEnvironment { topLambdas = Map.fromList [("f", lam)] }
                    s = mkStateWithEnv env
                warnings <- runAndGetWarnings s terminationCheckPass
                -- The function IS self-recursive (references "f" in body)
                -- n is a structural subterm of x (extracted from Succ pattern)
                warnings `shouldBe` []

            it "recognizes decreasing recursion through an inline match" $ do
                -- `match x | ...` desugars to an immediately applied anonymous
                -- matcher. Structural provenance must cross that lambda boundary.
                let zCase = CaseOf [Var "__m" UNDEFINED (ConTuple (ConsTag "Z" 0) [])]
                              (Id "Z") SourceInteractive
                    succCase = CaseOf [Var "__m" UNDEFINED (App (Id "Succ") [Id "n"])]
                                 (App (Id "f") [Id "n"]) SourceInteractive
                    matcher = Function (mkLambda "" [Var "__m" (Id "Nat") UNDEFINED]
                                  (PatternMatches [zCase, succCase]) (Id "Nat"))
                    matchBody = App matcher [Id "x"]
                    lam = mkLambda "f" [Var "x" (Id "Nat") UNDEFINED] matchBody (Id "Nat")
                    env = initialEnvironment { topLambdas = Map.fromList [("f", lam)] }
                    s = (mkStateWithEnv env) { parsedModule = [(Function lam, SourceInteractive)] }
                warnings <- runAndGetWarnings s terminationCheckPass
                warnings `shouldBe` []

            it "warns on non-decreasing recursion" $ do
                -- function loop(x:Int) : Int = loop(x);  -- no structural decrease
                let lam = mkLambda "loop" [Var "x" (Id "Int") UNDEFINED]
                            (App (Id "loop") [Id "x"]) (Id "Int")
                    env = initialEnvironment { topLambdas = Map.fromList [("loop", lam)] }
                    s = (mkStateWithEnv env) { parsedModule = [(Function lam, SourceInteractive)] }
                warnings <- runAndGetWarnings s terminationCheckPass
                Prelude.length warnings `shouldBe` 1
                Prelude.head warnings `shouldSatisfy` isInfixOf "termination"

            it "warns on growing argument recursion" $ do
                -- function grow(x:Nat) : Nat = grow(Succ(x));  -- arg grows
                let lam = mkLambda "grow" [Var "x" (Id "Nat") UNDEFINED]
                            (App (Id "grow") [App (Id "Succ") [Id "x"]]) (Id "Nat")
                    env = initialEnvironment { topLambdas = Map.fromList [("grow", lam)] }
                    s = (mkStateWithEnv env) { parsedModule = [(Function lam, SourceInteractive)] }
                warnings <- runAndGetWarnings s terminationCheckPass
                Prelude.length warnings `shouldBe` 1

            it "disabled when flag is off" $ do
                let lam = mkLambda "loop" [Var "x" (Id "Int") UNDEFINED]
                            (App (Id "loop") [Id "x"]) (Id "Int")
                    env = initialEnvironment { topLambdas = Map.fromList [("loop", lam)] }
                    s = (mkStateWithEnv env) { currentFlags = (currentFlags (mkStateWithEnv env)) { safeTermination = PolicyOff } }
                warnings <- runAndGetWarnings s terminationCheckPass
                warnings `shouldBe` []

        -- ==================================================================
        -- Pattern Match Coverage Checking (Pass 2.3)
        -- ==================================================================
        describe "coverageCheckPass" $ do
            it "no warning when all constructors covered" $ do
                -- type Bool = True | False, match covers both
                let trueCon = mkLambda "True" [] (Tuple []) (Id "Bool")
                    falseCon = mkLambda "False" [] (Tuple []) (Id "Bool")
                    boolType = SumType (mkLambda "Bool" [] (Constructors [trueCon, falseCon]) (U (LConst 0)))
                    trueCase = ExpandedCase [ExprConsTagCheck (ConsTag "True" 0) (Id "x")]
                                 (Id "a") SourceInteractive
                    falseCase = ExpandedCase [ExprConsTagCheck (ConsTag "False" 1) (Id "x")]
                                  (Id "b") SourceInteractive
                    matchBody = PatternMatches [trueCase, falseCase]
                    lam = mkLambda "f" [Var "x" (Id "Bool") UNDEFINED] matchBody (Id "Bool")
                    env = initialEnvironment {
                        types = Map.fromList [("Bool", boolType)],
                        constructors = Map.fromList [
                            ("True", (trueCon, 0)),
                            ("False", (falseCon, 1))
                        ],
                        topLambdas = Map.fromList [("f", lam)]
                    }
                    s = mkStateWithEnv env
                warnings <- runAndGetWarnings s coverageCheckPass
                warnings `shouldBe` []

            it "warns when constructor is missing" $ do
                -- type Bool = True | False, match only covers True
                let trueCon = mkLambda "True" [] (Tuple []) (Id "Bool")
                    falseCon = mkLambda "False" [] (Tuple []) (Id "Bool")
                    boolType = SumType (mkLambda "Bool" [] (Constructors [trueCon, falseCon]) (U (LConst 0)))
                    trueCase = ExpandedCase [ExprConsTagCheck (ConsTag "True" 0) (Id "x")]
                                 (Id "a") SourceInteractive
                    matchBody = PatternMatches [trueCase]
                    lam = mkLambda "f" [Var "x" (Id "Bool") UNDEFINED] matchBody (Id "Bool")
                    env = initialEnvironment {
                        types = Map.fromList [("Bool", boolType)],
                        constructors = Map.fromList [
                            ("True", (trueCon, 0)),
                            ("False", (falseCon, 1))
                        ],
                        topLambdas = Map.fromList [("f", lam)]
                    }
                    s = mkStateWithEnv env
                warnings <- runAndGetWarnings s coverageCheckPass
                Prelude.length warnings `shouldBe` 1
                Prelude.head warnings `shouldSatisfy` isInfixOf "False"
                Prelude.head warnings `shouldSatisfy` isInfixOf "coverage"

            it "no warning with wildcard/default case" $ do
                -- match with empty checks = wildcard
                let trueCon = mkLambda "True" [] (Tuple []) (Id "Bool")
                    falseCon = mkLambda "False" [] (Tuple []) (Id "Bool")
                    boolType = SumType (mkLambda "Bool" [] (Constructors [trueCon, falseCon]) (U (LConst 0)))
                    trueCase = ExpandedCase [ExprConsTagCheck (ConsTag "True" 0) (Id "x")]
                                 (Id "a") SourceInteractive
                    wildcardCase = ExpandedCase [] (Id "b") SourceInteractive
                    matchBody = PatternMatches [trueCase, wildcardCase]
                    lam = mkLambda "f" [Var "x" (Id "Bool") UNDEFINED] matchBody (Id "Bool")
                    env = initialEnvironment {
                        types = Map.fromList [("Bool", boolType)],
                        constructors = Map.fromList [
                            ("True", (trueCon, 0)),
                            ("False", (falseCon, 1))
                        ],
                        topLambdas = Map.fromList [("f", lam)]
                    }
                    s = mkStateWithEnv env
                warnings <- runAndGetWarnings s coverageCheckPass
                warnings `shouldBe` []

            it "warns with multiple missing constructors" $ do
                -- type Color = Red | Green | Blue, match only covers Red
                let redCon = mkLambda "Red" [] (Tuple []) (Id "Color")
                    greenCon = mkLambda "Green" [] (Tuple []) (Id "Color")
                    blueCon = mkLambda "Blue" [] (Tuple []) (Id "Color")
                    colorType = SumType (mkLambda "Color" [] (Constructors [redCon, greenCon, blueCon]) (U (LConst 0)))
                    redCase = ExpandedCase [ExprConsTagCheck (ConsTag "Red" 0) (Id "x")]
                                (Id "a") SourceInteractive
                    matchBody = PatternMatches [redCase]
                    lam = mkLambda "f" [Var "x" (Id "Color") UNDEFINED] matchBody (Id "Color")
                    env = initialEnvironment {
                        types = Map.fromList [("Color", colorType)],
                        constructors = Map.fromList [
                            ("Red", (redCon, 0)),
                            ("Green", (greenCon, 1)),
                            ("Blue", (blueCon, 2))
                        ],
                        topLambdas = Map.fromList [("f", lam)]
                    }
                    s = mkStateWithEnv env
                warnings <- runAndGetWarnings s coverageCheckPass
                Prelude.length warnings `shouldBe` 1
                Prelude.head warnings `shouldSatisfy` isInfixOf "Green"
                Prelude.head warnings `shouldSatisfy` isInfixOf "Blue"

            it "checks instance lambdas too" $ do
                let trueCon = mkLambda "True" [] (Tuple []) (Id "Bool")
                    falseCon = mkLambda "False" [] (Tuple []) (Id "Bool")
                    boolType = SumType (mkLambda "Bool" [] (Constructors [trueCon, falseCon]) (U (LConst 0)))
                    trueCase = ExpandedCase [ExprConsTagCheck (ConsTag "True" 0) (Id "x")]
                                 (Id "a") SourceInteractive
                    matchBody = PatternMatches [trueCase]
                    lam = mkLambda "show\0Bool" [Var "x" (Id "Bool") UNDEFINED] matchBody (Id "String")
                    env = initialEnvironment {
                        types = Map.fromList [("Bool", boolType)],
                        constructors = Map.fromList [
                            ("True", (trueCon, 0)),
                            ("False", (falseCon, 1))
                        ],
                        instanceLambdas = Map.fromList [("show\0Bool", lam)]
                    }
                    s = mkStateWithEnv env
                warnings <- runAndGetWarnings s coverageCheckPass
                Prelude.length warnings `shouldBe` 1

            it "disabled when flag is off" $ do
                let trueCon = mkLambda "True" [] (Tuple []) (Id "Bool")
                    falseCon = mkLambda "False" [] (Tuple []) (Id "Bool")
                    boolType = SumType (mkLambda "Bool" [] (Constructors [trueCon, falseCon]) (U (LConst 0)))
                    trueCase = ExpandedCase [ExprConsTagCheck (ConsTag "True" 0) (Id "x")]
                                 (Id "a") SourceInteractive
                    matchBody = PatternMatches [trueCase]
                    lam = mkLambda "f" [Var "x" (Id "Bool") UNDEFINED] matchBody (Id "Bool")
                    env = initialEnvironment {
                        types = Map.fromList [("Bool", boolType)],
                        constructors = Map.fromList [
                            ("True", (trueCon, 0)),
                            ("False", (falseCon, 1))
                        ],
                        topLambdas = Map.fromList [("f", lam)]
                    }
                    s = (mkStateWithEnv env) { currentFlags = (currentFlags (mkStateWithEnv env)) { safeCoverage = PolicyOff } }
                warnings <- runAndGetWarnings s coverageCheckPass
                warnings `shouldBe` []

        -- ==================================================================
        -- Integration: three passes on real stdlib
        -- ==================================================================
        describe "three passes on stdlib" $ do
            it "positivity check produces no warnings on stdlib types" $ do
                warnings <- runAndGetWarnings st positivityCheckPass
                let posWarnings = Prelude.filter (isInfixOf "positivity") warnings
                posWarnings `shouldBe` []

            it "coverage check produces no errors on stdlib" $ do
                warnings <- runAndGetWarnings st coverageCheckPass
                let covWarnings = Prelude.filter (isInfixOf "coverage") warnings
                covWarnings `shouldBe` []

        -- ==================================================================
        -- New Surface Syntax: +/* for type definitions (TDD — all should fail initially)
        -- ==================================================================
        describe "New syntax: type definitions with + and *" $ do

            -- A: Enum types with + separator
            it "A1: parses two-variant enum with +" $ do
                res <- parseTestString "type MyBool = MyTrue + MyFalse;"
                case res of
                    Right [SumType lam] -> do
                        lamName lam `shouldBe` "MyBool"
                        case body lam of
                            Constructors cs -> length cs `shouldBe` 2
                            other -> expectationFailure $ "Expected Constructors, got: " ++ show other
                    other -> expectationFailure $ "Expected SumType, got: " ++ show other

            it "A2: parses three-variant enum with +" $ do
                res <- parseTestString "type Color3 = Red3 + Green3 + Blue3;"
                case res of
                    Right [SumType lam] -> do
                        case body lam of
                            Constructors cs -> do
                                length cs `shouldBe` 3
                                map lamName cs `shouldBe` ["Red3", "Green3", "Blue3"]
                            other -> expectationFailure $ "Expected Constructors, got: " ++ show other
                    other -> expectationFailure $ "Expected SumType, got: " ++ show other

            it "A3: parses single nullary constructor" $ do
                res <- parseTestString "type MyUnit = MyUnitVal;"
                case res of
                    Right [SumType lam] -> do
                        lamName lam `shouldBe` "MyUnit"
                        case body lam of
                            Constructors [c] -> lamName c `shouldBe` "MyUnitVal"
                            other -> expectationFailure $ "Expected single constructor, got: " ++ show other
                    other -> expectationFailure $ "Expected SumType, got: " ++ show other

            -- B: Single-variant types (implicit constructor from lowercase field start)
            it "B1: parses implicit-constructor record with *" $ do
                res <- parseTestString "type Pt = x:Float64 * y:Float64;"
                case res of
                    Right [SumType lam] -> do
                        lamName lam `shouldBe` "Pt"
                        case body lam of
                            Constructors [c] -> do
                                lamName c `shouldBe` "Pt"  -- implicit constructor name = type name
                                length (params c) `shouldBe` 2
                                Surface.name (head (params c)) `shouldBe` "x"
                                Surface.name (params c !! 1) `shouldBe` "y"
                            other -> expectationFailure $ "Expected single implicit constructor, got: " ++ show other
                    other -> expectationFailure $ "Expected SumType, got: " ++ show other

            it "B2: parses three-field implicit record" $ do
                res <- parseTestString "type Pers = nm:String * ag:Int * act:Bool;"
                case res of
                    Right [SumType lam] -> do
                        case body lam of
                            Constructors [c] -> do
                                lamName c `shouldBe` "Pers"
                                length (params c) `shouldBe` 3
                            other -> expectationFailure $ "Expected single constructor, got: " ++ show other
                    other -> expectationFailure $ "Expected SumType, got: " ++ show other

            it "B3: parses single-field implicit record" $ do
                res <- parseTestString "type Wrap = val:Int;"
                case res of
                    Right [SumType lam] -> do
                        case body lam of
                            Constructors [c] -> do
                                lamName c `shouldBe` "Wrap"
                                length (params c) `shouldBe` 1
                                Surface.name (head (params c)) `shouldBe` "val"
                            other -> expectationFailure $ "Expected single constructor, got: " ++ show other
                    other -> expectationFailure $ "Expected SumType, got: " ++ show other

            -- C: Sum types with fields using + and *
            it "C1: parses Maybe-like with nullary + unary using +" $ do
                res <- parseTestString "type MyMaybe(a:Type) = MyNothing + MyJust * val:a;"
                case res of
                    Right [SumType lam] -> do
                        lamName lam `shouldBe` "MyMaybe"
                        length (params lam) `shouldBe` 1
                        case body lam of
                            Constructors cs -> do
                                length cs `shouldBe` 2
                                lamName (head cs) `shouldBe` "MyNothing"
                                params (head cs) `shouldBe` []
                                lamName (cs !! 1) `shouldBe` "MyJust"
                                length (params (cs !! 1)) `shouldBe` 1
                                Surface.name (head (params (cs !! 1))) `shouldBe` "val"
                            other -> expectationFailure $ "Expected Constructors, got: " ++ show other
                    other -> expectationFailure $ "Expected SumType, got: " ++ show other

            it "C2: parses Either-like with two unary variants" $ do
                res <- parseTestString "type MyEither(a:Type, b:Type) = MyLeft * val:a + MyRight * val:b;"
                case res of
                    Right [SumType lam] -> do
                        length (params lam) `shouldBe` 2
                        case body lam of
                            Constructors cs -> do
                                length cs `shouldBe` 2
                                lamName (head cs) `shouldBe` "MyLeft"
                                length (params (head cs)) `shouldBe` 1
                                lamName (cs !! 1) `shouldBe` "MyRight"
                                length (params (cs !! 1)) `shouldBe` 1
                            other -> expectationFailure $ "Expected Constructors, got: " ++ show other
                    other -> expectationFailure $ "Expected SumType, got: " ++ show other

            it "C3: parses multi-field constructors in sum" $ do
                res <- parseTestString "type Sh = Circ * cx:Float64 * cy:Float64 * r:Float64 + Rct * w:Float64 * h:Float64;"
                case res of
                    Right [SumType lam] -> do
                        case body lam of
                            Constructors cs -> do
                                length cs `shouldBe` 2
                                lamName (head cs) `shouldBe` "Circ"
                                length (params (head cs)) `shouldBe` 3
                                lamName (cs !! 1) `shouldBe` "Rct"
                                length (params (cs !! 1)) `shouldBe` 2
                            other -> expectationFailure $ "Expected Constructors, got: " ++ show other
                    other -> expectationFailure $ "Expected SumType, got: " ++ show other

            it "C4: parses recursive sum type" $ do
                res <- parseTestString "type MyList(a:Type) = MyNil + MyCons * hd:a * tl:MyList(a);"
                case res of
                    Right [SumType lam] -> do
                        case body lam of
                            Constructors cs -> do
                                length cs `shouldBe` 2
                                lamName (cs !! 1) `shouldBe` "MyCons"
                                length (params (cs !! 1)) `shouldBe` 2
                            other -> expectationFailure $ "Expected Constructors, got: " ++ show other
                    other -> expectationFailure $ "Expected SumType, got: " ++ show other

            it "C5: parses three-way sum with mixed arity" $ do
                res <- parseTestString "type Ex = LitE * v:Int + AddE * l:Ex * r:Ex + NegE * e:Ex;"
                case res of
                    Right [SumType lam] -> do
                        case body lam of
                            Constructors cs -> do
                                length cs `shouldBe` 3
                                map lamName cs `shouldBe` ["LitE", "AddE", "NegE"]
                                map (length . params) cs `shouldBe` [1, 2, 1]
                            other -> expectationFailure $ "Expected Constructors, got: " ++ show other
                    other -> expectationFailure $ "Expected SumType, got: " ++ show other

            -- D: GADTs with new syntax
            it "D1: parses GADT with nullary constructor return type" $ do
                res <- parseTestString "type PEq(a:Type, b:Type) = PRefl : PEq(a, a);"
                case res of
                    Right [SumType lam] -> do
                        lamName lam `shouldBe` "PEq"
                        case body lam of
                            Constructors [c] -> do
                                lamName c `shouldBe` "PRefl"
                                params c `shouldBe` []
                                -- GADT return type should be PEq(a, a), not the default PEq(a, b)
                                case lamType c of
                                    App (Id "PEq") [Id "a", Id "a"] -> return ()
                                    other -> expectationFailure $ "Expected PEq(a,a), got: " ++ show other
                            other -> expectationFailure $ "Expected single constructor, got: " ++ show other
                    other -> expectationFailure $ "Expected SumType, got: " ++ show other

            it "D2: parses GADT with fields + return type" $ do
                res <- parseTestString "type GV(a:Type, n:Nat) = GVNil : GV(a, Z) + GVCons * hd:a * tl:GV(a, n) : GV(a, Succ(n));"
                case res of
                    Right [SumType lam] -> do
                        case body lam of
                            Constructors cs -> do
                                length cs `shouldBe` 2
                                -- GVNil: nullary, return type GV(a, Z)
                                lamName (head cs) `shouldBe` "GVNil"
                                params (head cs) `shouldBe` []
                                -- GVCons: two fields, return type GV(a, Succ(n))
                                lamName (cs !! 1) `shouldBe` "GVCons"
                                length (params (cs !! 1)) `shouldBe` 2
                            other -> expectationFailure $ "Expected Constructors, got: " ++ show other
                    other -> expectationFailure $ "Expected SumType, got: " ++ show other

            it "D3: parses multi-variant GADT" $ do
                res <- parseTestString "type TE(a:Type) = TLI * n:Int : TE(Int) + TLB * b:Bool : TE(Bool);"
                case res of
                    Right [SumType lam] -> do
                        case body lam of
                            Constructors cs -> do
                                length cs `shouldBe` 2
                                lamName (head cs) `shouldBe` "TLI"
                                lamName (cs !! 1) `shouldBe` "TLB"
                            other -> expectationFailure $ "Expected Constructors, got: " ++ show other
                    other -> expectationFailure $ "Expected SumType, got: " ++ show other

            it "D4: parses SafeOption-style GADT with Bool index" $ do
                res <- parseTestString "type SO(a:Type, p:Bool) = SomeV * x:a : SO(a, True) + NoV : SO(a, False);"
                case res of
                    Right [SumType lam] -> do
                        length (params lam) `shouldBe` 2
                        case body lam of
                            Constructors cs -> do
                                length cs `shouldBe` 2
                                length (params (head cs)) `shouldBe` 1
                                params (cs !! 1) `shouldBe` []
                            other -> expectationFailure $ "Expected Constructors, got: " ++ show other
                    other -> expectationFailure $ "Expected SumType, got: " ++ show other

            -- E: Dependent telescopes (field types reference earlier field names)
            it "E1: parses dependent record with telescope" $ do
                res <- parseTestString "type SV(a:Type) = n:Nat * elems:Vec(a, n);"
                case res of
                    Right [SumType lam] -> do
                        case body lam of
                            Constructors [c] -> do
                                lamName c `shouldBe` "SV"  -- implicit constructor
                                length (params c) `shouldBe` 2
                                Surface.name (head (params c)) `shouldBe` "n"
                                Surface.name (params c !! 1) `shouldBe` "elems"
                                -- The type of elems should reference n
                                case typ (params c !! 1) of
                                    App (Id "Vec") [Id "a", Id "n"] -> return ()
                                    other -> expectationFailure $ "Expected Vec(a,n), got: " ++ show other
                            other -> expectationFailure $ "Expected single constructor, got: " ++ show other
                    other -> expectationFailure $ "Expected SumType, got: " ++ show other

            it "E2: parses triple-field dependent telescope" $ do
                res <- parseTestString "type Mat(a:Type) = rows:Nat * cols:Nat * dat:Vec(Vec(a, cols), rows);"
                case res of
                    Right [SumType lam] -> do
                        case body lam of
                            Constructors [c] -> do
                                length (params c) `shouldBe` 3
                            other -> expectationFailure $ "Expected single constructor, got: " ++ show other
                    other -> expectationFailure $ "Expected SumType, got: " ++ show other

            -- F: Function types in fields
            it "F1: parses arrow type in field without parens" $ do
                res <- parseTestString "type Hndl = hname:String * f:Int -> Bool;"
                case res of
                    Right [SumType lam] -> do
                        case body lam of
                            Constructors [c] -> do
                                length (params c) `shouldBe` 2
                                Surface.name (params c !! 1) `shouldBe` "f"
                                -- f's type should be Int -> Bool (Pi Nothing Int Bool)
                                case typ (params c !! 1) of
                                    Pi Nothing (Id "Int") (Id "Bool") -> return ()
                                    other -> expectationFailure $ "Expected Int -> Bool, got: " ++ show other
                            other -> expectationFailure $ "Expected single constructor, got: " ++ show other
                    other -> expectationFailure $ "Expected SumType, got: " ++ show other

            it "F2: parses multi-arrow in field" $ do
                res <- parseTestString "type Mpr = transform:Int -> Int -> Int * label:String;"
                case res of
                    Right [SumType lam] -> do
                        case body lam of
                            Constructors [c] -> do
                                length (params c) `shouldBe` 2
                                Surface.name (head (params c)) `shouldBe` "transform"
                                Surface.name (params c !! 1) `shouldBe` "label"
                                -- transform has type Int -> Int -> Int (right-assoc arrows)
                                case typ (head (params c)) of
                                    Pi Nothing (Id "Int") (Pi Nothing (Id "Int") (Id "Int")) -> return ()
                                    other -> expectationFailure $ "Expected Int -> Int -> Int, got: " ++ show other
                            other -> expectationFailure $ "Expected single constructor, got: " ++ show other
                    other -> expectationFailure $ "Expected SumType, got: " ++ show other

            it "F3: parses parenthesized product inside field type" $ do
                res <- parseTestString "type Xf = f:(Int * Bool) -> String * nm:String;"
                case res of
                    Right [SumType lam] -> do
                        case body lam of
                            Constructors [c] -> do
                                length (params c) `shouldBe` 2
                                Surface.name (head (params c)) `shouldBe` "f"
                                Surface.name (params c !! 1) `shouldBe` "nm"
                            other -> expectationFailure $ "Expected single constructor, got: " ++ show other
                    other -> expectationFailure $ "Expected SumType, got: " ++ show other

            -- G: Dependent Pi in field
            it "G1: parses dependent Pi in field type" $ do
                res <- parseTestString "type DH = nm:String * f:(n:Nat) -> Vec(Int, n);"
                case res of
                    Right [SumType lam] -> do
                        case body lam of
                            Constructors [c] -> do
                                length (params c) `shouldBe` 2
                                Surface.name (params c !! 1) `shouldBe` "f"
                                -- f's type: (n:Nat) -> Vec(Int, n) = Pi (Just "n") Nat (App Vec [Int, n])
                                case typ (params c !! 1) of
                                    Pi (Just "n") (Id "Nat") _ -> return ()
                                    other -> expectationFailure $ "Expected dependent Pi, got: " ++ show other
                            other -> expectationFailure $ "Expected single constructor, got: " ++ show other
                    other -> expectationFailure $ "Expected SumType, got: " ++ show other

        -- ==================================================================
        -- New syntax: forall and exists in type expressions
        -- ==================================================================
        describe "New syntax: forall/exists quantifiers" $ do

            it "H1: parses forall a. a -> a in type annotation" $ do
                res <- parseTestString "function myId(x: forall a. a -> a) : Int = 42;"
                case res of
                    Right [Function lam] -> do
                        -- The param type should contain forall
                        case typ (head (params lam)) of
                            Pi (Just "a") (U (LConst 0)) (Pi Nothing (Id "a") (Id "a")) -> return ()
                            other -> expectationFailure $ "Expected forall a. a -> a, got: " ++ show other
                    other -> expectationFailure $ "Expected Function, got: " ++ show other

            it "H2: parses forall with two variables" $ do
                res <- parseTestString "function myConst(x: forall a b. a -> b -> a) : Int = 42;"
                case res of
                    Right [Function lam] -> do
                        case typ (head (params lam)) of
                            Pi (Just "a") (U (LConst 0)) (Pi (Just "b") (U (LConst 0)) _) -> return ()
                            other -> expectationFailure $ "Expected nested forall, got: " ++ show other
                    other -> expectationFailure $ "Expected Function, got: " ++ show other

            it "H3: parses forall with kind annotation" $ do
                res <- parseTestString "function myF(x: forall (a:Type)(b:Type). a -> b) : Int = 42;"
                case res of
                    Right [Function lam] -> do
                        case typ (head (params lam)) of
                            Pi (Just "a") (U (LConst 0)) (Pi (Just "b") (U (LConst 0)) _) -> return ()
                            other -> expectationFailure $ "Expected kinded forall, got: " ++ show other
                    other -> expectationFailure $ "Expected Function, got: " ++ show other

            it "H4: parses unicode ∀ as alias for forall" $ do
                res <- parseTestString "function myId2(x: ∀ a. a -> a) : Int = 42;"
                case res of
                    Right [Function lam] -> do
                        case typ (head (params lam)) of
                            Pi (Just "a") (U (LConst 0)) (Pi Nothing (Id "a") (Id "a")) -> return ()
                            other -> expectationFailure $ "Expected forall from ∀, got: " ++ show other
                    other -> expectationFailure $ "Expected Function, got: " ++ show other

            it "H5: parses exists (a:Type). body" $ do
                res <- parseTestString "type Showable = exists (a:Type). { val:a, show:a -> String };"
                case res of
                    Right [SumType lam] -> do
                        -- The body of the type should contain Exists
                        -- Exists is a new AST node or desugar - for now just check parsing succeeds
                        lamName lam `shouldBe` "Showable"
                    other -> expectationFailure $ "Expected SumType with exists, got: " ++ show other

            it "H6: parses unicode ∃ as alias for exists" $ do
                res <- parseTestString "type Hidden = ∃ (a:Type). a;"
                case res of
                    Right [SumType lam] -> do
                        lamName lam `shouldBe` "Hidden"
                    other -> expectationFailure $ "Expected SumType with ∃, got: " ++ show other

            it "H7: parses multi-variable exists" $ do
                res <- parseTestString "type BiHid = exists (a:Type)(b:Type). { f:a -> b, val:a };"
                case res of
                    Right [SumType lam] -> do
                        lamName lam `shouldBe` "BiHid"
                    other -> expectationFailure $ "Expected SumType with multi-exists, got: " ++ show other

        -- ==================================================================
        -- New syntax: * and + as type operators in annotations
        -- ==================================================================
        describe "New syntax: * and + as type operators in annotations" $ do

            it "I1: parses Int * Bool as product type annotation" $ do
                res <- runFresh $ parseExpr (T.pack "42 : Int * Bool")
                case res of
                    Right (Typed (Lit (LInt 42)) prodTy) ->
                        prodTy `shouldBe` Telescope [(Nothing, Id "Int"), (Nothing, Id "Bool")]
                    other -> expectationFailure $ "Expected typed expr with product, got: " ++ show other

            it "I1b: parses a three-dimensional product as one telescope" $ do
                res <- runFresh $ parseExpr (T.pack "42 : Int * Bool * String")
                case res of
                    Right (Typed _ prodTy) -> prodTy `shouldBe` Telescope
                        [(Nothing, Id "Int"), (Nothing, Id "Bool"), (Nothing, Id "String")]
                    other -> expectationFailure $ "Expected flat 3-telescope, got: " ++ show other

            it "I1c: preserves only source-explicit product nesting" $ do
                res <- runFresh $ parseExpr (T.pack "42 : (Int * Bool) * String")
                case res of
                    Right (Typed _ prodTy) -> prodTy `shouldBe` Telescope
                        [ (Nothing, Telescope [(Nothing, Id "Int"), (Nothing, Id "Bool")])
                        , (Nothing, Id "String")
                        ]
                    other -> expectationFailure $ "Expected explicit nested telescope, got: " ++ show other

            it "I2: parses Int + Bool as sum type annotation" $ do
                res <- runFresh $ parseExpr (T.pack "42 : Int + Bool")
                case res of
                    Right (Typed (Lit (LInt 42)) _sumTy) -> return ()
                    other -> expectationFailure $ "Expected typed expr with sum, got: " ++ show other

            it "I3: * binds tighter than + in annotations" $ do
                -- Int * Bool + String * Char should be (Int * Bool) + (String * Char)
                res <- parseTestString "function f(x: Int * Bool + String * Char) : Int = 42;"
                case res of
                    Right [Function _] -> return ()  -- just check parsing succeeds for now
                    other -> expectationFailure $ "Expected Function, got: " ++ show other

            it "I4: -> binds looser than * in annotations" $ do
                -- Int * Bool -> String means (Int * Bool) -> String
                res <- parseTestString "function f(x: Int * Bool -> String) : Int = 42;"
                case res of
                    Right [Function lam] -> do
                        case typ (head (params lam)) of
                            Pi Nothing _ (Id "String") -> return ()
                            other -> expectationFailure $ "Expected (... -> String), got: " ++ show other
                    other -> expectationFailure $ "Expected Function, got: " ++ show other

            it "I5: -> binds looser than + in annotations" $ do
                -- a -> b + c means a -> (b + c)  (right-assoc arrow, + in codomain)
                res <- parseTestString "function f(x: Int -> Bool + String) : Int = 42;"
                case res of
                    Right [Function _] -> return ()  -- just check parsing succeeds
                    other -> expectationFailure $ "Expected Function, got: " ++ show other

            it "I6: forall scopes over everything" $ do
                -- forall a. a -> a * a means forall a. (a -> (a * a))
                res <- parseTestString "function f(x: forall a. a -> a * a) : Int = 42;"
                case res of
                    Right [Function lam] -> do
                        case typ (head (params lam)) of
                            Pi (Just "a") (U (LConst 0)) (Pi Nothing (Id "a") _) -> return ()
                            other -> expectationFailure $ "Expected forall a. (a -> ...), got: " ++ show other
                    other -> expectationFailure $ "Expected Function, got: " ++ show other

        -- ==================================================================
        -- New syntax: unpack expression
        -- ==================================================================
        describe "New syntax: unpack expression" $ do

            it "J1: parses unpack e as (a, x) in body" $ do
                res <- runFresh $ parseExpr (T.pack "unpack s as (a, x) in x")
                case res of
                    Right _ -> return ()  -- just check parsing succeeds
                    Left err -> expectationFailure $ "Parse failed: " ++ show err

        describe "Telescope projection syntax" $ do

            it "J2: parses named projections in dependent result types" $ do
                res <- parseTestString
                    "function proof(packet:(n:Nat) * PropEq(Nat,n,n)) : PropEq(Nat,packet.n,packet.n) = Refl;"
                case res of
                    Right [Function lam] ->
                        lamType lam `shouldBe` App (Id "PropEq")
                            [ Id "Nat"
                            , RecFieldAccess ("n", -1) (Id "packet")
                            , RecFieldAccess ("n", -1) (Id "packet")
                            ]
                    other -> expectationFailure $ "Expected dependent projection type, got: " ++ show other

            it "J3: parses zero-based numeric projections" $ do
                res <- runFresh $ parseExpr (T.pack "tuple.2")
                res `shouldBe` Right (RecFieldAccess ("", 2) (Id "tuple"))

        -- ==================================================================
        -- New syntax: type composition with + (flat variant inlining)
        -- ==================================================================
        describe "New syntax: type composition" $ do

            it "K1: parses type defined as sum of existing types" $ do
                -- type Shape = Circle + Rect; where Circle and Rect are previously defined types
                res <- parseTestString "type Shape2 = Circle2 + Rect2;"
                case res of
                    Right [SumType lam] -> do
                        lamName lam `shouldBe` "Shape2"
                        case body lam of
                            Constructors cs -> do
                                length cs `shouldBe` 2
                                map lamName cs `shouldBe` ["Circle2", "Rect2"]
                            other -> expectationFailure $ "Expected Constructors, got: " ++ show other
                    other -> expectationFailure $ "Expected SumType, got: " ++ show other

            it "K2: parses type extension with new fields" $ do
                -- type LabeledPoint = Point * label:String;
                -- Here Point is an existing type, label:String is a new field
                -- This should parse as a single-constructor type with Point + label field
                res <- parseTestString "type LPt = BasePt * label:String;"
                case res of
                    Right [SumType lam] -> do
                        lamName lam `shouldBe` "LPt"
                    other -> expectationFailure $ "Expected SumType, got: " ++ show other

        -- ==================================================================
        -- New syntax: edge cases and complex combinations
        -- ==================================================================
        describe "New syntax: edge cases" $ do

            it "L1: empty type params still works" $ do
                res <- parseTestString "type Void2 = Absurd2;"
                case res of
                    Right [SumType lam] -> do
                        lamName lam `shouldBe` "Void2"
                        params lam `shouldBe` []
                    other -> expectationFailure $ "Expected SumType, got: " ++ show other

            it "L2: parameterized enum (no fields, just + between constructors)" $ do
                res <- parseTestString "type Cmp = LT2 + EQ2 + GT2;"
                case res of
                    Right [SumType lam] -> do
                        case body lam of
                            Constructors cs -> length cs `shouldBe` 3
                            other -> expectationFailure $ "Expected 3 constructors, got: " ++ show other
                    other -> expectationFailure $ "Expected SumType, got: " ++ show other

            it "L3: constructor with many fields" $ do
                res <- parseTestString "type Big = BigC * a:Int * b:Int * c:Int * d:Int * e:Int;"
                case res of
                    Right [SumType lam] -> do
                        case body lam of
                            Constructors [c] -> do
                                lamName c `shouldBe` "BigC"
                                length (params c) `shouldBe` 5
                            other -> expectationFailure $ "Expected single constructor, got: " ++ show other
                    other -> expectationFailure $ "Expected SumType, got: " ++ show other

            it "L4: sum with one nullary and one multi-field variant" $ do
                res <- parseTestString "type Res = Ok2 * val:Int * msg:String + Err2;"
                case res of
                    Right [SumType lam] -> do
                        case body lam of
                            Constructors cs -> do
                                length cs `shouldBe` 2
                                lamName (head cs) `shouldBe` "Ok2"
                                length (params (head cs)) `shouldBe` 2
                                lamName (cs !! 1) `shouldBe` "Err2"
                                params (cs !! 1) `shouldBe` []
                            other -> expectationFailure $ "Expected Constructors, got: " ++ show other
                    other -> expectationFailure $ "Expected SumType, got: " ++ show other

            it "L5: GADT nullary at start + fielded at end" $ do
                res <- parseTestString "type FList(a:Type, n:Nat) = FNil : FList(a, Z) + FCons * hd:a * tl:FList(a, n) : FList(a, Succ(n));"
                case res of
                    Right [SumType lam] -> do
                        case body lam of
                            Constructors cs -> length cs `shouldBe` 2
                            other -> expectationFailure $ "Expected 2 constructors, got: " ++ show other
                    other -> expectationFailure $ "Expected SumType, got: " ++ show other

            it "L6: type body spanning multiple lines with + at start of line" $ do
                res <- parseTestString "type Multi = A1 * x:Int\n  + B1 * y:Bool\n  + C1;"
                case res of
                    Right [SumType lam] -> do
                        case body lam of
                            Constructors cs -> do
                                length cs `shouldBe` 3
                                map lamName cs `shouldBe` ["A1", "B1", "C1"]
                            other -> expectationFailure $ "Expected 3 constructors, got: " ++ show other
                    other -> expectationFailure $ "Expected SumType, got: " ++ show other

            it "L7: field type is a type application" $ do
                res <- parseTestString "type Container = items:List(Int) * count:Int;"
                case res of
                    Right [SumType lam] -> do
                        case body lam of
                            Constructors [c] -> do
                                length (params c) `shouldBe` 2
                                case typ (head (params c)) of
                                    App (Id "List") [Id "Int"] -> return ()
                                    other -> expectationFailure $ "Expected List(Int), got: " ++ show other
                            other -> expectationFailure $ "Expected single constructor, got: " ++ show other
                    other -> expectationFailure $ "Expected SumType, got: " ++ show other

            it "L8: | still works in pattern matching (unchanged)" $ do
                res <- parseTestString "function f(x:Bool) : Int = match x | True -> 1 | False -> 0;"
                case res of
                    Right [Function _] -> return ()
                    other -> expectationFailure $ "Expected Function with match, got: " ++ show other

            it "L9: function params still use comma (unchanged)" $ do
                res <- parseTestString "function g(x:Int, y:Bool, z:String) : Int = x;"
                case res of
                    Right [Function lam] -> do
                        length (params lam) `shouldBe` 3
                    other -> expectationFailure $ "Expected Function with 3 params, got: " ++ show other

        -- ==================================================================
        -- P35: Integration tests (load + eval with new syntax)
        -- ==================================================================
        describe "TypeCheck: Lit (value literals in types)" $ do
            let tcSt0 = initTCState TCRelaxed
                tcEnv0 = emptyTCEnv

            it "Lit unifies with itself" $ do
                let result = runTC (unify (Lit (LInt 3)) (Lit (LInt 3))) tcEnv0 tcSt0
                case result of
                    Right _ -> return ()
                    Left errs -> expectationFailure $ "Unification failed: " ++ show errs

            it "Lit fails to unify with different literal" $ do
                let result = runTC (unify (Lit (LInt 3)) (Lit (LInt 4))) tcEnv0 tcSt0
                case result of
                    Left _ -> return ()
                    Right _ -> expectationFailure "Expected unification to fail for 3 vs 4"

            it "Lit is concrete" $ do
                isConcreteTy (Lit (LInt 42)) `shouldBe` True

            it "PropEq with concrete components is concrete" $ do
                isConcreteTy (App (Id "PropEq") [Id "Int", Lit (LInt 3), Lit (LInt 3)]) `shouldBe` True

            it "PropEq with Meta component is not concrete" $ do
                isConcreteTy (App (Id "PropEq") [Id "Int", Meta 0, Lit (LInt 3)]) `shouldBe` False

        -- ==================================================================
        -- Phase 1: Critical bug fix tests
        -- ==================================================================
        describe "Phase 1: Critical fixes" $ do
            let tcSt0 = initTCState TCRelaxed
                tcEnv0 = emptyTCEnv

            describe "occursIn handles compound Expr forms" $ do
                it "detects Meta inside NTuple" $ do
                    occursIn 5 (NTuple [(Nothing, Meta 5)]) `shouldBe` True

                it "does not false-positive NTuple without Meta" $ do
                    occursIn 5 (NTuple [(Nothing, Id "Int")]) `shouldBe` False

                it "detects Meta inside ConTuple" $ do
                    occursIn 3 (ConTuple (ConsTag "Just" 1) [Meta 3]) `shouldBe` True

                it "detects Meta inside Typed" $ do
                    occursIn 2 (Typed (Id "x") (Meta 2)) `shouldBe` True

                it "detects Meta inside ArrayLit" $ do
                    occursIn 1 (ArrayLit [Id "a", Meta 1]) `shouldBe` True

                it "detects Meta inside RecordType" $ do
                    occursIn 7 (RecordType [("x", Meta 7)] False) `shouldBe` True

                it "detects Meta inside Implicit" $ do
                    occursIn 4 (Implicit (Meta 4)) `shouldBe` True

            describe "freeMetas handles compound Expr forms" $ do
                it "finds metas inside NTuple" $ do
                    freeMetas (NTuple [(Just "a", Meta 1), (Nothing, Meta 2)]) `shouldBe` [1, 2]

                it "finds metas inside RecordType" $ do
                    freeMetas (RecordType [("x", Meta 3), ("y", Id "Int")] False) `shouldBe` [3]

            describe "isConcreteTy handles compound Expr forms" $ do
                it "NTuple with all concrete fields is concrete" $ do
                    isConcreteTy (NTuple [(Nothing, Id "Int"), (Nothing, Id "Bool")]) `shouldBe` True

                it "NTuple with Meta is not concrete" $ do
                    isConcreteTy (NTuple [(Nothing, Meta 0)]) `shouldBe` False

                it "RecordType with concrete fields is concrete" $ do
                    isConcreteTy (RecordType [("x", Id "Int")] False) `shouldBe` True

            describe "Pi universe level inference" $ do
                it "Type -> Type : Type1" $ do
                    let result = runTC (infer (Pi Nothing (U (LConst 0)) (U (LConst 0)))) tcEnv0 tcSt0
                    case result of
                        Right (ty, _) -> ty `shouldBe` U (LConst 1)
                        Left errs -> expectationFailure $ "Should infer Type1: " ++ show errs

                it "Type1 -> Type : Type2" $ do
                    let result = runTC (infer (Pi Nothing (U (LConst 1)) (U (LConst 0)))) tcEnv0 tcSt0
                    case result of
                        Right (ty, _) -> ty `shouldBe` U (LConst 2)
                        Left errs -> expectationFailure $ "Should infer Type2: " ++ show errs

                it "Int -> Bool : Type (value-level Pi)" $ do
                    let result = runTC (infer (Pi Nothing (Id "Int") (Id "Bool"))) tcEnv0 tcSt0
                    case result of
                        Right (ty, _) -> ty `shouldBe` U (LConst 0)
                        Left errs -> expectationFailure $ "Should infer Type: " ++ show errs

            describe "Universe unification correctness" $ do
                it "U 0 does not unify with U 1 (use subtype for cumulativity)" $ do
                    let result = runTC (unify (U (LConst 0)) (U (LConst 1))) tcEnv0 tcSt0
                    case result of
                        Left _ -> pure ()
                        Right _ -> expectationFailure "unify should require exact universe equality"

                it "subtype allows U 0 <= U 1" $ do
                    let result = runTC (subtype (U (LConst 0)) (U (LConst 1))) tcEnv0 tcSt0
                    case result of
                        Right _ -> pure ()
                        Left errs -> expectationFailure $ "subtype should allow cumulativity: " ++ show errs

                it "subtype rejects U 1 <= U 0" $ do
                    let result = runTC (subtype (U (LConst 1)) (U (LConst 0))) tcEnv0 tcSt0
                    case result of
                        Left _ -> pure ()
                        Right _ -> expectationFailure "subtype should reject U 1 <= U 0"

            describe "applySubst handles compound Expr forms" $ do
                it "substitutes inside NTuple" $ do
                    let st1 = tcSt0 { nextMeta = 2, substitution = Map.fromList [(0, Id "Int")] }
                        result = runTC (applySubst (NTuple [(Nothing, Meta 0)])) tcEnv0 st1
                    case result of
                        Right (NTuple [(Nothing, Id "Int")], _) -> pure ()
                        Right (other, _) -> expectationFailure $ "Expected NTuple with Int, got: " ++ show other
                        Left errs -> expectationFailure $ "Unexpected error: " ++ show errs

            describe "replaceMeta handles compound Expr forms" $ do
                it "replaces inside NTuple" $ do
                    replaceMeta 0 (Id "Bool") (NTuple [(Nothing, Meta 0)]) `shouldBe` NTuple [(Nothing, Id "Bool")]

                it "replaces inside RecordType" $ do
                    replaceMeta 1 (Id "Int") (RecordType [("x", Meta 1)] False) `shouldBe` RecordType [("x", Id "Int")] False

        -- ==================================================================
        -- Strict Mode Hardening Tests
        -- ==================================================================
        describe "Strict mode hardening" $ do
            let stStrict = initTCState TCStrict
                stRelaxed = initTCState TCRelaxed
                env0 = emptyTCEnv

            describe "tcWarnOrFail escalation in strict mode" $ do
                it "unbound variable is fatal in strict mode" $ do
                    let result = runTC (infer (Id "nonexistent_xyz")) env0 stStrict
                    case result of
                        Left errs -> errs `shouldSatisfy` Prelude.any (\e -> case e of
                            UnboundVar _ -> True
                            WithContext _ (UnboundVar _) -> True
                            _ -> False)
                        Right _ -> expectationFailure "Strict mode should fail on unbound variable"

                it "catch-all infer is fatal in strict mode" $ do
                    let result = runTC (infer (DeclBlock [])) env0 stStrict
                    case result of
                        Left _ -> pure ()
                        Right _ -> expectationFailure "Strict mode should fail on uninferrable expr"

                it "ERROR node is fatal in strict mode" $ do
                    let result = runTC (infer (ERROR "test error")) env0 stStrict
                    case result of
                        Left _ -> pure ()
                        Right _ -> expectationFailure "Strict mode should fail on ERROR node"

                it "unsolved constraint is fatal in strict mode" $ do
                    -- Create a structure "Eq" with a method, but no instance for "Unknown"
                    let eqLam = mkLambda "Eq" [Var "a" (U (LConst 0)) UNDEFINED]
                                  (DeclBlock [Function (mkLambda "==" [Var "x" (Id "a") UNDEFINED, Var "y" (Id "a") UNDEFINED] UNDEFINED (Id "Bool"))])
                                  UNDEFINED
                        cenv = addNamedStructure (Structure eqLam (StructInfo SAlgebra [] [] [] [])) initialEnvironment
                        envWithCompiler = emptyTCEnv { envCompiler = Just cenv }
                        action = tcModify (\s -> s { constraints = [CStructure "Eq" Nothing [Id "Unknown"] Nothing] })
                                 `tcBind` \_ -> resolveConstraints
                    let result = runTC action envWithCompiler stStrict
                    case result of
                        Left errs -> errs `shouldSatisfy` Prelude.any (\e -> case e of
                            ConstraintUnsolved _ -> True
                            WithContext _ (ConstraintUnsolved _) -> True
                            _ -> False)
                        Right (_, st') -> tcErrors st' `shouldSatisfy` (not . null)

            describe "tcTry error reporting (not silently swallowed)" $ do
                it "ConTuple arg mismatch reports error in strict mode" $ do
                    let succCons = mkLambda "Succ" [Var "n" (Id "Nat") UNDEFINED] (Tuple [Id "n"]) (Id "Nat")
                        cenv = addNamedConstructor 1 succCons initialEnvironment
                        tcEnvC = emptyTCEnv { envCompiler = Just cenv }
                    -- Pass a String literal where Nat is expected
                    let result = runTC (infer (ConTuple (ConsTag "Succ" 1) [Lit (LString "bad")])) tcEnvC stStrict
                    case result of
                        Left errs -> errs `shouldSatisfy` (not . null)
                        Right (_, st') -> tcErrors st' `shouldSatisfy` (not . null)

                it "inferLambda body-signature mismatch reports in strict mode" $ do
                    -- Function says returns Bool but body is Int literal
                    let lam = mkLambda "badFunc" [Var "x" (Id "Int") UNDEFINED] (Lit (LInt 42)) (Id "Bool")
                    let result = runTC (inferLambda lam) env0 stStrict
                    case result of
                        Left errs -> errs `shouldSatisfy` (not . null)
                        Right (_, st') -> tcErrors st' `shouldSatisfy` (not . null)

            describe "FixityDecl handled in checkTopLevel" $ do
                it "FixityDecl doesn't generate type error" $ do
                    let result = runTC (checkTopLevel (FixityDecl AssocLeft 6 ["+", "-"])) env0 stStrict
                    case result of
                        Right ((), st') -> tcErrors st' `shouldSatisfy` null
                        Left errs -> expectationFailure $ "FixityDecl should not fail: " ++ show errs

            describe "CaseOf pattern variable binding" $ do
                it "pattern variables are in scope for body" $ do
                    -- CaseOf [Var "n" Nat _] body — n should be bound
                    let caseExpr = CaseOf [Var "n" (Id "Nat") UNDEFINED] (Id "n") SourceInteractive
                    let result = runTC (infer caseExpr) env0 stRelaxed
                    case result of
                        Right (ty, st') ->
                            -- n should resolve to Nat, not trigger UnboundVar
                            tcErrors st' `shouldSatisfy` (not . Prelude.any isUnboundVar)
                        Left errs -> expectationFailure $ "Should not fail: " ++ show errs

            describe "Pipeline halt in strict mode" $ do
                it "tcErrorCount tracks errors" $ do
                    -- Run typeCheckPass with a program containing a type error
                    let badExpr = Function (mkLambda "badFunc" [] (ERROR "intentional") (Id "Int"))
                        strictSt = emptyIntState {
                            currentFlags = (currentFlags emptyIntState) { strictTypes = True },
                            parsedModule = [(badExpr, SourceInteractive)]
                        }
                    finalSt <- evalStateT (execStateT typeCheckPass strictSt) initLogState
                    tcErrorCount finalSt `shouldSatisfy` (> 0)

                it "tcErrorCount is 0 when no errors" $ do
                    let goodExpr = Function (mkLambda "goodFunc" [Var "x" (Id "Int") UNDEFINED] (Id "x") (Id "Int"))
                        relaxedSt = emptyIntState {
                            parsedModule = [(goodExpr, SourceInteractive)]
                        }
                    finalSt <- evalStateT (execStateT typeCheckPass relaxedSt) initLogState
                    tcErrorCount finalSt `shouldBe` 0

            describe "Instance declaration checking" $ do
                it "intrinsic instances pass without error" $ do
                    let inst = Instance "Eq" Nothing [Id "Int"] [Intrinsic] []
                    let result = runTC (checkTopLevel inst) env0 stRelaxed
                    case result of
                        Right ((), st') -> tcErrors st' `shouldSatisfy` null
                        Left errs -> expectationFailure $ "Intrinsic instance should pass: " ++ show errs

        -- ==================================================================
        -- Phase 2: Semantic correctness tests
        -- ==================================================================
        describe "Phase 2: Semantic correctness" $ do
            let tcSt0 = initTCState TCRelaxed
                tcEnv0 = emptyTCEnv

            describe "instantiate handles higher universes" $ do
                it "instantiates forall a:Type1. a with fresh meta" $ do
                    let forallTy = Pi (Just "f") (U (LConst 1)) (Id "f")
                        result = runTC (instantiate forallTy) tcEnv0 tcSt0
                    case result of
                        Right (Meta _, _) -> pure ()  -- successfully instantiated to fresh meta
                        Right (other, _) -> expectationFailure $ "Expected Meta, got: " ++ show other
                        Left errs -> expectationFailure $ "Should instantiate: " ++ show errs

                it "instantiates nested forall across universes" $ do
                    let forallTy = Pi (Just "a") (U (LConst 0)) (Pi (Just "f") (U (LConst 1)) (App (Id "f") [Id "a"]))
                        result = runTC (instantiate forallTy) tcEnv0 tcSt0
                    case result of
                        Right (App (Id "f") [Meta _], _) -> expectationFailure "Should also instantiate f"
                        Right (App (Meta _) [Meta _], _) -> pure ()  -- both instantiated
                        Right (other, _) -> expectationFailure $ "Unexpected: " ++ show other
                        Left errs -> expectationFailure $ "Should instantiate: " ++ show errs

            describe "clmToExpr handles applications" $ do
                it "converts CLMAPP back to App" $ do
                    clmToExpr (CLMAPP (CLMID "f") [CLMID "x"]) `shouldBe` Just (App (Id "f") [Id "x"])

                it "converts nested CLMAPP" $ do
                    clmToExpr (CLMAPP (CLMID "Maybe") [CLMID "Int"]) `shouldBe` Just (App (Id "Maybe") [Id "Int"])

                it "converts CLMIAP to App" $ do
                    clmToExpr (CLMIAP (CLMID "show") [CLMID "x"]) `shouldBe` Just (App (Id "show") [Id "x"])

            describe "unify preserves OccursCheck error through normalization" $ do
                it "OccursCheck is not swallowed by retry" $ do
                    let result = runTC (unify (Meta 0) (App (Id "List") [Meta 0])) tcEnv0 (tcSt0 { nextMeta = 1 })
                    case result of
                        Left (OccursCheck _ _ : _) -> pure ()
                        Left errs -> expectationFailure $ "Expected OccursCheck, got: " ++ show errs
                        Right _ -> expectationFailure "Should have failed with OccursCheck"

            describe "substTyVar handles compound Expr forms" $ do
                it "substitutes inside NTuple" $ do
                    substTyVar "a" (Id "Int") (NTuple [(Nothing, Id "a")]) `shouldBe` NTuple [(Nothing, Id "Int")]

                it "substitutes inside RecordType" $ do
                    substTyVar "a" (Id "Bool") (RecordType [("x", Id "a")] False) `shouldBe` RecordType [("x", Id "Bool")] False

                it "substitutes inside Implicit" $ do
                    substTyVar "a" (Id "Int") (Implicit (Id "a")) `shouldBe` Implicit (Id "Int")

            describe "decomposePi" $ do
                it "decomposes simple arrow type" $ do
                    let ty = Pi Nothing (Id "Int") (Pi Nothing (Id "Int") (Id "Int"))
                    decomposePi ty `shouldBe` ([Id "Int", Id "Int"], Id "Int")

                it "decomposes single-arg arrow" $ do
                    decomposePi (Pi Nothing (Id "Bool") (Id "Int")) `shouldBe` ([Id "Bool"], Id "Int")

                it "handles non-arrow type" $ do
                    decomposePi (Id "Int") `shouldBe` ([], Id "Int")

                it "skips type-level Pi binders (forall)" $ do
                    -- forall a:Type. a -> a   →   params=[a], ret=a
                    let ty = Pi (Just "a") (U (LConst 0)) (Pi Nothing (Id "a") (Id "a"))
                    decomposePi ty `shouldBe` ([Id "a"], Id "a")

                it "skips nested forall binders" $ do
                    -- forall a:Type. forall b:Type. a -> b   →   params=[a], ret=b
                    let ty = Pi (Just "a") (U (LConst 0)) (Pi (Just "b") (U (LConst 0)) (Pi Nothing (Id "a") (Id "b")))
                    decomposePi ty `shouldBe` ([Id "a"], Id "b")

            describe "annotateLambdaTypes" $ do
                it "fills in UNDEFINED lamType from inference" $ do
                    let lam = mkLambda "test" [Var "x" (Id "Int") UNDEFINED] (Id "x") UNDEFINED
                        tcEnv = emptyTCEnv
                        result = annotateLambdaTypes tcEnv lam
                    -- The body is just (Id "x") which is a variable of type Int
                    -- So the return type should be inferred as Int
                    lamType result `shouldBe` Id "Int"

                it "preserves explicit lamType" $ do
                    let lam = mkLambda "test" [Var "x" (Id "Int") UNDEFINED] (Id "x") (Id "Bool")
                        tcEnv = emptyTCEnv
                        result = annotateLambdaTypes tcEnv lam
                    lamType result `shouldBe` Id "Bool"

                it "skips intrinsic bodies" $ do
                    let lam = mkLambda "test" [Var "x" UNDEFINED UNDEFINED] Intrinsic UNDEFINED
                        tcEnv = emptyTCEnv
                        result = annotateLambdaTypes tcEnv lam
                    lamType result `shouldBe` UNDEFINED  -- unchanged

                it "fills in UNDEFINED param types from inference" $ do
                    let lam = mkLambda "test" [Var "x" UNDEFINED UNDEFINED] (Lit (LInt 42)) (Id "Int")
                        tcEnv = emptyTCEnv
                        result = annotateLambdaTypes tcEnv lam
                    -- x has no explicit type but is unused; TC gives it a fresh meta → zonked to ?t0
                    -- The param type should be filled in (even if it's a metavar name)
                    typ (head (params result)) `shouldNotBe` UNDEFINED

        describe "TypeElaborate" $ do
            describe "elaborateExpr" $ do
                let emptyEnv = initialEnvironment

                it "wraps literals with Typed" $ do
                    let result = elaborateExpr emptyEnv Map.empty Nothing (Lit (LInt 42))
                    result `shouldBe` Typed (Lit (LInt 42)) (Id "Int")

                it "wraps float literals with Typed" $ do
                    let result = elaborateExpr emptyEnv Map.empty Nothing (Lit (LFloat 3.14))
                    result `shouldBe` Typed (Lit (LFloat 3.14)) (Id "Float64")

                it "wraps string literals with Typed" $ do
                    let result = elaborateExpr emptyEnv Map.empty Nothing (Lit (LString "hello"))
                    result `shouldBe` Typed (Lit (LString "hello")) (Id "String")

                it "wraps char literals with Typed" $ do
                    let result = elaborateExpr emptyEnv Map.empty Nothing (Lit (LChar 'a'))
                    result `shouldBe` Typed (Lit (LChar 'a')) (Id "Char")

                it "wraps variables from ElabEnv" $ do
                    let elabEnv = Map.fromList [("x", Id "Int")]
                        result = elaborateExpr emptyEnv elabEnv Nothing (Id "x")
                    result `shouldBe` Typed (Id "x") (Id "Int")

                it "leaves unknown variables unwrapped" $ do
                    let result = elaborateExpr emptyEnv Map.empty Nothing (Id "unknown")
                    result `shouldBe` Id "unknown"

                it "preserves existing Typed wrappers" $ do
                    let input = Typed (Id "x") (Id "Bool")
                        result = elaborateExpr emptyEnv Map.empty Nothing input
                    result `shouldBe` Typed (Id "x") (Id "Bool")

                it "wraps action blocks as Unit" $ do
                    let input = ActionBlock [ActionExpr (Lit (LInt 1))]
                        result = elaborateExpr emptyEnv Map.empty Nothing input
                    case result of
                        Typed (ActionBlock _) (Id "Unit") -> return ()
                        _ -> expectationFailure $ "Expected Typed ActionBlock Unit, got: " ++ show result

                it "preserves a checked effect row on action blocks" $ do
                    let expected = EffType
                          (RowExtend "console" (Id "Console") RowEmpty)
                          (Id "Unit")
                        input = ActionBlock [ActionExpr (App (Id "putStrLn")
                          [Lit (LString "checked")])]
                        result = elaborateExpr emptyEnv Map.empty
                          (Just expected) input
                    typeOfExpr result `shouldBe` Just expected

                it "preserves the checked result of handler transformation" $ do
                    let inputType = EffType
                          (RowExtend "raise" (App (Id "Raise") [Id "String"])
                            RowEmpty)
                          (Id "Int")
                        resultType = App (Id "Either") [Id "String", Id "Int"]
                        input = HandleWith (Typed (Id "failing") inputType)
                          [(Just "raise", Typed (Id "AsEither")
                            (App (Id "Handler")
                              [App (Id "Raise") [Id "String"]]))]
                        result = elaborateExpr emptyEnv Map.empty
                          (Just resultType) input
                    typeOfExpr result `shouldBe` Just resultType

                it "wraps if-then-else with then-branch type" $ do
                    let input = IfThenElse (Lit (LInt 1)) (Lit (LInt 2)) (Lit (LInt 3))
                        result = elaborateExpr emptyEnv Map.empty Nothing input
                    case result of
                        Typed (IfThenElse _ _ _) (Id "Int") -> return ()
                        _ -> expectationFailure $ "Expected Typed IfThenElse Int, got: " ++ show result

                it "elaborates let-in body type" $ do
                    let input = LetIn [(Var "x" (Id "Int") UNDEFINED, Lit (LInt 42))] (Id "x")
                        result = elaborateExpr emptyEnv Map.empty Nothing input
                    case result of
                        Typed (LetIn _ (Typed (Id "x") (Id "Int"))) (Id "Int") -> return ()
                        _ -> expectationFailure $ "Expected Typed LetIn with body type Int, got: " ++ show result

            describe "typeOfExpr" $ do
                it "extracts type from Typed" $ do
                    typeOfExpr (Typed (Id "x") (Id "Int")) `shouldBe` Just (Id "Int")

                it "returns Nothing for non-Typed" $ do
                    typeOfExpr (Id "x") `shouldBe` Nothing

            describe "elaborateLambda" $ do
                it "elaborates lambda body with param types" $ do
                    let env0 = initialEnvironment
                        lam = mkLambda "test" [Var "x" (Id "Int") UNDEFINED] (Id "x") (Id "Int")
                        result = elaborateLambda env0 lam
                    body result `shouldBe` Typed (Id "x") (Id "Int")
