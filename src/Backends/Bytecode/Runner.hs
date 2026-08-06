{-# LANGUAGE OverloadedStrings #-}
-- | Bytecode Runner: end-to-end pipeline from tulam functions to bytecode execution.
--
-- Pipeline:
--   1. CompileDriver builds a CompilationPlan (reachability + monomorphization)
--   2. This module converts plan functions to CLM
--   3. Compiles CLM → BytecodeModule
--   4. Runs the BytecodeModule in the VM
--
-- Also provides `evalInteractive` for REPL expression evaluation via bytecode.
module Backends.Bytecode.Runner
    ( runBytecode
    , evalInteractive
    , compileToBytecode
    , compileToBytecodeDiagnostic
    , BytecodeResult(..)
    ) where

import qualified Data.HashMap.Strict as Map
import qualified Data.Text as T
import Data.List (nub)
import Data.IORef (readIORef)

import Surface (Name, Lambda(..), Expr(..), Var(..), hasImplicit, mkLambda)
import State (Environment(..), InterpreterState(..), MonomorphLevel(..), CurrentFlags(..))
import Pipeline (lambdaToCLMLambda)
import CompileDriver (CompilationPlan(..), EvidencePlanIssue(..),
                      evidenceIssueCode, renderEvidencePlanIssue,
                      buildCompilationPlan)
import CLM (CLMLam, findResidualCLMIAP)
import ClassDispatch (ClassDispatchPlan(..), buildClassDispatchPlan, rewriteClassCalls)
import Backends.Bytecode.Compile (compileCLMModule, compileCLMModuleWithDebug)
import Backends.Bytecode.Module (BytecodeModule(..), dumpModule, lookupSourceAtPC)
import Backends.Bytecode.VM (VMState(..), VMError, Frame(..), initVM, runFunctionByName)
import Backends.Bytecode.Value (Val, valToString)
import Logs

-- | Result of bytecode compilation/execution.
data BytecodeResult
    = BCRunOK Val              -- ^ Execution succeeded with result
    | BCCompileError String    -- ^ Compilation failed
    | BCRuntimeError String    -- ^ VM runtime error
    | BCDiagnostic Diagnostic  -- ^ Structured backend/runtime failure
    | BCDisassembly String     -- ^ Disassembly output
    deriving (Show)

-- | Evaluate an interactive REPL expression via bytecode VM.
-- Wraps the expression as a temporary nullary function, compiles, and runs it.
evalInteractive :: Environment -> InterpreterState -> Expr -> IO BytecodeResult
evalInteractive env state expr = do
    let replName = "__repl_eval__"
        -- Wrap expression as a nullary function: function __repl_eval__() = <expr>
        replLam = mkLambda replName [] expr UNDEFINED
        -- Temporarily add to topLambdas
        env' = env { topLambdas = Map.insert replName replLam (topLambdas env) }
    -- Compile and run using the augmented environment
    case compileToBytecodeDiagnostic env' state [replName] of
        Left diagnostic -> return $ BCDiagnostic diagnostic
        Right bm -> do
            vm <- initVM bm
            result <- runFunctionByName vm (T.pack replName) []
            case result of
                Left vmErr -> BCDiagnostic <$> vmDiagnostic vm vmErr
                Right val  -> return $ BCRunOK val

-- | Compile tulam functions to a BytecodeModule.
-- This is the compilation half — shared with disassembly and other tools.
compileToBytecode :: Environment -> InterpreterState -> [Name] -> Either String BytecodeModule
compileToBytecode env state names = case compileToBytecodeDiagnostic env state names of
    Left diagnostic -> Left (diagnosticTitle diagnostic ++ ": " ++ message diagnostic)
    Right bytecode -> Right bytecode

-- | Structured compilation half used by the driver and REPL. Every boundary
-- failure retains the stage that discovered it; the String API above remains
-- only for compatibility with callers that do not yet consume diagnostics.
compileToBytecodeDiagnostic :: Environment -> InterpreterState -> [Name]
                            -> Either Diagnostic BytecodeModule
compileToBytecodeDiagnostic _env state _funcNames
    | Just reason <- compilationBlocked state =
        Left $ bcDiagnostic "TLC-PIPE-0001" stageDriver GeneralDiagnostic
          SourceInteractive "compilation blocked" reason
compileToBytecodeDiagnostic env state funcNames =
    case Map.lookup "native" (targetExterns env) of
        Nothing -> Left $ bcDiagnostic "TLC-TARGET-0001" stageTargetPlanning TargetDiagnostic
            SourceInteractive "bytecode target prerequisites are unavailable"
            "Load lib/Backend/LLVM/Native.tl first."
        Just _allTexterns -> do
            -- Step 1: Build compilation plan (reachability + monomorphization)
            let flags = currentFlags state
                plan = buildCompilationPlan (debugTrace flags) funcNames "native"
                         (monomorphLevel flags) (specLevel flags) env state

            -- Compiled backends consume Stage-R as their semantic boundary.
            case cpStageRIssues plan of
                issues@(_:_) -> Left $ bcDiagnostic "TLC-ELAB-0001" stageElaboration StaticDiagnostic
                    SourceInteractive "typed IR boundary failed"
                    (unlines (map ("  - " ++) issues))
                [] -> case cpEvidenceIssues plan of
                    evidenceIssues@(firstIssue:_) -> Left $ bcDiagnostic
                        (evidenceIssueCode firstIssue) stageElaboration StaticDiagnostic
                        (evidenceIssueSource firstIssue) "implicit evidence resolution failed"
                        (unlines (map (("  - " ++) . renderEvidencePlanIssue) evidenceIssues))
                    [] -> case cpUnresolved plan of
                        xs@(_:_) -> Left $ bcDiagnostic "TLC-MONO-0001" stageMonomorphization StaticDiagnostic
                            SourceInteractive "unresolved semantic dispatch" $
                            show (length xs) ++ " unresolved implicit dispatch call(s):\n"
                            ++ unlines (map ("  - " ++) (nub xs))
                            ++ "Add type annotations or check that instances exist for these functions."
                        [] -> do
                            let compilable = cpFunctions plan
                            let compilableInsts = Map.filter isRuntimeInstance (cpInstances plan)

                            if Map.null compilable
                                then Left $ bcDiagnostic "TLC-TARGET-0002" stageTargetPlanning TargetDiagnostic
                                    SourceInteractive "no compilable functions found"
                                    "Check that the entry function exists and has concrete types."
                                else do
                                    -- Step 2: Convert plan functions to CLM
                                    let classPlan = buildClassDispatchPlan "bytecode" env
                                    let clmFuncs = Map.map (rewriteClassCalls classPlan . lambdaToCLMLambda env) compilable
                                    let clmInsts = Map.map (rewriteClassCalls classPlan . lambdaToCLMLambda env) compilableInsts
                                    let allCLM = Map.unions [clmFuncs, clmInsts, cdpFunctions classPlan]

                                    -- Step 3: Compile CLM → BytecodeModule
                                    -- Build constructor tag map from environment for CLMID → NEWCON resolution
                                    let consTagMap = Map.map snd (constructors env)
                                    case findResidualCLMIAP allCLM of
                                        xs@(_:_) -> Left $ bcDiagnostic "TLC-CLM-0001" stageCLM StaticDiagnostic
                                            SourceInteractive "CLM boundary contains residual dispatch"
                                            (unlines ["  - " ++ n ++ ": " ++ show count | (n, count) <- xs])
                                        [] -> case compileCLMModuleWithDebug "tulam_bytecode" allCLM consTagMap
                                                   (Map.map lamSrcInfo (Map.union compilable compilableInsts)) of
                                            Left err -> Left $ bcFailure SourceInteractive
                                              "bytecode compilation failed" (show err)
                                            Right bm -> Right bm
  where
    isRuntimeInstance lam = body lam /= Intrinsic
        && body lam /= Derive && body lam /= UNDEFINED

-- | Compile and run tulam functions via bytecode VM.
-- Entry point is the last function in the list (or "main" if present).
runBytecode :: Environment -> InterpreterState -> [Name] -> IO BytecodeResult
runBytecode env state funcNames = do
    let entryPoint = if "main" `elem` funcNames then "main" else last funcNames
    case Map.lookup entryPoint (topLambdas env) of
        Just lam | not (null (params lam)) ->
            return $ BCDiagnostic $ bcFailure (lamSrcInfo lam) "invalid bytecode entry" $
                "Expected a nullary function/action, but '" ++ entryPoint ++ "' has arity "
                ++ show (length (params lam)) ++ "."
        _ -> case compileToBytecodeDiagnostic env state funcNames of
            Left diagnostic -> return $ BCDiagnostic diagnostic
            Right bm -> do
                vm <- initVM bm
                result <- runFunctionByName vm (T.pack entryPoint) []
                case result of
                    Left vmErr -> BCDiagnostic <$> vmDiagnostic vm vmErr
                    Right val  -> return $ BCRunOK val

vmDiagnostic :: VMState -> VMError -> IO Diagnostic
vmDiagnostic vm vmError = do
    pc <- readIORef (vmPC vm)
    frames <- readIORef (vmCallStack vm)
    let origin = maybe SourceInteractive id (lookupSourceAtPC (vmModule vm) (max 0 (pc - 1)))
        stackNotes = [ "caller function index " ++ show (frFuncIdx frame)
                     ++ " at bytecode offset " ++ show (frRetPC frame)
                     | frame <- take 12 frames ]
    pure $ (mkDiagnostic "TLC-RUN-0001" stageBytecodeRuntime SeverityError
      RuntimeDiagnostic origin "bytecode execution failed" (show vmError))
      { diagnosticNotes = stackNotes
      , diagnosticTarget = Just "bytecode"
      }

bcFailure :: SourceInfo -> String -> String -> Diagnostic
bcFailure origin title body =
  bcDiagnostic "TLC-BC-0001" stageBytecode TargetDiagnostic origin title body

bcDiagnostic :: String -> StageId -> DiagnosticCategory -> SourceInfo
             -> String -> String -> Diagnostic
bcDiagnostic code stage category origin title body =
  (mkDiagnostic code stage SeverityError category origin title body)
    { diagnosticTarget = Just "bytecode" }
