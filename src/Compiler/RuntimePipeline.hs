-- | Shared, target-independent executable-core pipeline.
--
-- Targets supply only a capability policy and optimization settings.  The
-- ordering is deliberately fixed here so no backend can optimize a different
-- program, skip the closed-core boundary, or let an optimization hide an
-- illegal residual semantic node.
module Compiler.RuntimePipeline
  ( RuntimePipelineCheckpoint(..)
  , RuntimePipelineFailure(..)
  , RuntimePipelineResult(..)
  , runRuntimePipeline
  , runRuntimePipelineRegistered
  ) where

import CLMOptimize (CLMOptPass(..), CLMOptResult, enabledCLMPasses,
                    optimizeCLMPass, optimizeCLMProgram)
import qualified CLMOptimize as Optimization
import Compiler.RuntimeCore
import Compiler.Stage (PassId(..))
import Compiler.Diagnostic (RemarkLevel(..))
import Logs
import State (CurrentFlags(..), IntState, InterpreterState(..), OptFlags,
              emitDiagnosticNow, runRegisteredPass)

import Control.Exception (evaluate)
import Control.Monad (foldM, forM_, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.State.Strict (get)
import qualified Data.HashMap.Strict as Map

data RuntimePipelineCheckpoint
  = BeforeOptimization
  | AfterOptimization
  deriving (Show, Eq)

data RuntimePipelineFailure = RuntimePipelineFailure
  { pipelineFailureCheckpoint :: RuntimePipelineCheckpoint
  , pipelineFailureProblems :: [RuntimeCoreProblem]
  } deriving (Show, Eq)

data RuntimePipelineResult = RuntimePipelineResult
  { pipelineRuntimeCore :: RuntimeCoreProgram
  , pipelineOptimizationResults :: [CLMOptResult]
  } deriving (Show, Eq)

-- | Verify, optimize, and re-verify one immutable runtime-core artifact.
runRuntimePipeline
  :: RuntimeCorePolicy
  -> OptFlags
  -> RuntimeCoreProgram
  -> Either RuntimePipelineFailure RuntimePipelineResult
runRuntimePipeline policy flags input =
  case validateRuntimeCore policy input of
    problems@(_:_) -> Left (RuntimePipelineFailure BeforeOptimization problems)
    [] ->
      let (optimizedFunctions, reports) =
            optimizeCLMProgram flags (runtimeFunctions input)
          optimized = input { runtimeFunctions = optimizedFunctions }
      in case validateRuntimeCore policy optimized of
          problems@(_:_) ->
            Left (RuntimePipelineFailure AfterOptimization problems)
          [] -> Right RuntimePipelineResult
            { pipelineRuntimeCore = optimized
            , pipelineOptimizationResults = reports
            }

-- | The production runner uses the same pure operations while recording the
-- real pass boundaries. Verification intentionally runs on both sides of the
-- optimizer, under the same stable pass identity.
runRuntimePipelineRegistered
  :: RuntimeCorePolicy
  -> OptFlags
  -> RuntimeCoreProgram
  -> IntState (Either RuntimePipelineFailure RuntimePipelineResult)
runRuntimePipelineRegistered policy flags input = do
  initialProblems <- runRegisteredPass (PassId "clm.verify") $ do
    let problems = validateRuntimeCore policy input
    _ <- liftIO $ evaluate (length problems)
    pure problems
  case initialProblems of
    problems@(_ : _) ->
      pure (Left (RuntimePipelineFailure BeforeOptimization problems))
    [] -> do
      (optimizedFunctions, reports) <-
        runRegisteredPass (PassId "clm.optimize") $ foldM runOne
          (runtimeFunctions input, []) (enabledCLMPasses flags)
      let optimized = input { runtimeFunctions = optimizedFunctions }
      finalProblems <- runRegisteredPass (PassId "clm.verify-optimized") $ do
        let problems = validateRuntimeCore policy optimized
        _ <- liftIO $ evaluate (length problems)
        pure problems
      case finalProblems of
        problems@(_ : _) -> pure $
          Left (RuntimePipelineFailure AfterOptimization problems)
        [] -> do
          emitOptimizationRemarks optimized reports
          pure $ Right RuntimePipelineResult
            { pipelineRuntimeCore = optimized
            , pipelineOptimizationResults = reports
            }
  where
    runOne (program, reports) pass = do
      (optimized, report) <-
        runRegisteredPass (PassId ("clm." ++ passName pass)) $ do
          let result@(nextProgram, nextReport) = optimizeCLMPass pass program
              digest = Map.size nextProgram
                + Optimization.optChangedFunctions nextReport
                + Optimization.optNodesBefore nextReport
                + Optimization.optNodesAfter nextReport
          _ <- liftIO $ evaluate digest
          pure result
      pure (optimized, reports ++ [report])

-- | Keep optimization feedback attached to the shared artifact pipeline. The
-- optimizer itself remains pure; this production adapter turns its value
-- reports into stable structured diagnostics only after re-verification.
emitOptimizationRemarks :: RuntimeCoreProgram -> [CLMOptResult] -> IntState ()
emitOptimizationRemarks optimized reports = do
  st <- get
  let remarks = remarkLevel (currentFlags st)
  forM_ reports $ \result -> do
    let changed = Optimization.optChangedFunctions result
        applied = changed > 0 && remarks `elem` [RemarksOptimization, RemarksAll]
        missed = changed == 0 && remarks `elem` [RemarksMissed, RemarksAll]
    if applied
      then emitDiagnosticNow $ (mkDiagnostic "TLC-OPT-0001" stageOptimization
          SeverityRemark OptimizationDiagnostic SourceInteractive
          (Optimization.optPassName result ++ " applied")
          (show changed ++ " function(s) changed; runtime-core nodes "
            ++ show (Optimization.optNodesBefore result) ++ " -> "
            ++ show (Optimization.optNodesAfter result)))
          { diagnosticNotes = [Optimization.optPassDescription result] }
      else when missed $ emitDiagnosticNow $ (mkDiagnostic "TLC-OPT-0002"
          stageOptimization SeverityRemark OptimizationDiagnostic
          SourceInteractive
          (Optimization.optPassName result ++ " made no changes")
          "No eligible expression was found in the closed artifact.")
          { diagnosticHelp = [Optimization.optPassDescription result] }
  when (remarks `elem` [RemarksSummary, RemarksAll]) $
    emitDiagnosticNow $ mkDiagnostic "TLC-OPT-0003" stageOptimization
      SeverityRemark OptimizationDiagnostic SourceInteractive
      "optimization summary"
      (show (Map.size (runtimeFunctions optimized)) ++ " function(s), "
        ++ show (runtimeCoreNodeCount optimized) ++ " runtime-core node(s), "
        ++ show (length reports) ++ " pass(es) executed")
