{-# LANGUAGE OverloadedStrings #-}

module PipelineArchitectureSpec (pipelineArchitectureTests) where

import Test.Hspec

import CLM
import CLMOptimize (CLMOptResult(..), optimizeCLMProgram)
import Compiler.RuntimeCore
import Compiler.RuntimePipeline
import EffectCore
import Logs (SourceInfo(..))
import State (OptFlags(..))
import Surface (ConsTag(..), Expr(..), Literal(..))

import qualified Data.HashMap.Strict as Map
import qualified Data.HashSet as Set

pipelineArchitectureTests :: Spec
pipelineArchitectureTests = describe "canonical compiled pipeline" $ do
  describe "artifact-local runtime-core optimization" $ do
    it "optimizes the exact closed function map without compiler state" $ do
      let functions = Map.singleton "main" $ CLMLam [] $
            CLMAPP (CLMID "+") [CLMLIT (LInt 20), CLMLIT (LInt 22)]
          flags = OptFlags True False True False False False
          (optimized, reports) = optimizeCLMProgram flags functions
      Map.lookup "main" optimized `shouldBe`
        Just (CLMLam [] (CLMLIT (LInt 42)))
      map optPassName reports `shouldBe` ["constant-fold"]

    it "does not duplicate, erase, or reorder effectful call arguments" $ do
      let origin = SourceInfo 3 7 "optimizer.tl" ""
          functions = Map.fromList
            [ ("identity", CLMLam [("x", CLMEMPTY)] (CLMID "x"))
            , ("main", CLMLam [] $
                CLMAPP (CLMID "identity") [CLMERR "observable" origin])
            ]
          flags = OptFlags True False False False False True
          (optimized, _) = optimizeCLMProgram flags functions
      Map.lookup "main" optimized `shouldBe`
        Just (CLMLam [] $
          CLMAPP (CLMID "identity") [CLMERR "observable" origin])

    it "preserves observable failures during dead-code elimination" $ do
      let origin = SourceInfo 4 2 "optimizer.tl" ""
          functions = Map.singleton "main" $ CLMLam [] $
            CLMLAM (CLMLamCases [] [CLMEMPTY, CLMERR "observable" origin])
          flags = OptFlags True False False False True False
          (optimized, _) = optimizeCLMProgram flags functions
      Map.lookup "main" optimized `shouldBe`
        Just (CLMLam [] (CLMLAM (CLMLam [] (CLMERR "observable" origin))))

  describe "runtime-core verification" $ do
    it "verifies before optimization so optimization cannot hide residual semantics" $ do
      let functions = Map.singleton "main" $ CLMLam [] $
            CLMIAP (CLMID "+") [CLMLIT (LInt 20), CLMLIT (LInt 22)]
          signatures = Map.singleton "main" $ RuntimeSignature [] (Id "Int")
          flags = OptFlags True False True False False False
      case runRuntimePipeline closedRuntimeCorePolicy flags
             (runtimeProgram functions signatures) of
        Left failure -> do
          pipelineFailureCheckpoint failure `shouldBe` BeforeOptimization
          map runtimeProblemSummary (pipelineFailureProblems failure)
            `shouldContain` ["residual implicit dispatch"]
        Right _ -> expectationFailure "residual CLMIAP crossed the core boundary"

    it "rejects residual semantic/effect markers and target-width violations" $ do
      let tooWide = replicate 256 (CLMLIT (LInt 0))
          functions = Map.singleton "main" $ CLMLam [] $ CLMPROG
            [ CLMIAP (CLMID "semantic") []
            , CLMEFFECT testEffectRequest []
            , CLMPRIMCALL
            , CLMREF 3
            , CLMMUTARRAY 4
            , CLMTUPLE [(Nothing, value) | value <- tooWide]
            , CLMCON (ConsTag "Wide" 0) tooWide
            , CLMNEW "WideClass" tooWide
            ]
          program = runtimeProgram functions Map.empty
          problems = validateRuntimeCore
            (closedRuntimeCorePolicy { runtimeMaxRetainedFields = Just 255 })
            program
          summaries = map runtimeProblemSummary problems
      summaries `shouldContain`
        [ "missing runtime signature"
        , "residual implicit dispatch"
        , "unlowered effect request"
        , "residual primitive marker"
        , "compile-time reference handle escaped"
        , "compile-time mutable-array handle escaped"
        ]
      length (filter (== "runtime object is too wide") summaries) `shouldBe` 3

    it "requires entry points and signatures to match the executable core" $ do
      let functions = Map.singleton "worker" $
            CLMLam [("x", CLMEMPTY)] (CLMID "x")
          signatures = Map.singleton "worker" $
            RuntimeSignature [] (Id "Int")
          program = (runtimeProgram functions signatures)
            { runtimeEntryPoints = ["main"] }
          summaries = map runtimeProblemSummary $
            validateRuntimeCore closedRuntimeCorePolicy program
      summaries `shouldContain`
        ["missing entry point", "runtime signature arity mismatch"]

    it "computes final provider references from the optimized artifact" $ do
      let functions = Map.fromList
            [ ("main", CLMLam [] $
                CLMPROG
                  [ CLMBIND "local" (CLMID "provider")
                  , CLMAPP (CLMID "worker") [CLMID "local"]
                  ])
            , ("worker", CLMLam [("value", CLMEMPTY)] (CLMID "value"))
            ]
          references = runtimeCoreReferences (runtimeProgram functions Map.empty)
      references `shouldBe` Set.fromList ["provider", "worker"]

runtimeProgram :: Map.HashMap String CLMLam
               -> Map.HashMap String RuntimeSignature
               -> RuntimeCoreProgram
runtimeProgram functions signatures = RuntimeCoreProgram
  { runtimeEntryPoints = ["main"]
  , runtimeFunctions = functions
  , runtimeSignatures = signatures
  , runtimeOrigins = Map.empty
  }

testEffectRequest :: EffectRequest
testEffectRequest = EffectRequest
  { requestOperation = EffectOperationId "Console" "print"
  , requestRowLabel = "console"
  , requestEffectType = Id "Console"
  , requestResultType = Id "Unit"
  , requestResumption = ResumptionAbort
  }
