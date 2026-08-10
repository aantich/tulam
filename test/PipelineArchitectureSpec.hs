{-# LANGUAGE OverloadedStrings #-}

module PipelineArchitectureSpec (pipelineArchitectureTests) where

import Test.Hspec

import CLM
import CLMOptimize (CLMOptResult(..), freeVarsCLM, optimizeCLMProgram)
import Compiler.RuntimeCore
import Compiler.RuntimePipeline
import EffectCore
import Logs (SourceInfo(..))
import State (OptFlags(..))
import Surface (ConsTag(..), Expr(..), Literal(..))

import qualified Data.HashMap.Strict as Map
import qualified Data.HashSet as Set
import qualified Data.Set as OrderedSet

pipelineArchitectureTests :: Spec
pipelineArchitectureTests = describe "canonical compiled pipeline" $ do
  describe "artifact-local runtime-core optimization" $ do
    describe "capture-avoiding CLM substitution" $ do
      it "freshens a lambda binder that occurs free in the replacement" $ do
        let lambda = CLMLam [("x", CLMID "Int")] $
              CLMLAM (CLMLam [("y", CLMID "Int")] (CLMID "x"))
        case applyCLMLam lambda [CLMID "y"] of
          CLMLAM (CLMLam [(binder, _)] body) -> do
            binder `shouldNotBe` "y"
            body `shouldBe` CLMID "y"
            freeVariablesCLM body `shouldBe` OrderedSet.singleton "y"
          other -> expectationFailure $ "unexpected reduced lambda: " ++ show other

      it "respects sequential CLMBIND scope without capturing a replacement" $ do
        let expression = CLMPROG
              [ CLMBIND "y" (CLMLIT (LInt 1))
              , CLMID "x"
              ]
            reduced = betaReduceCLM ("x", CLMID "y") expression
        case reduced of
          CLMPROG [CLMBIND binder _, CLMID result] -> do
            binder `shouldNotBe` "y"
            result `shouldBe` "y"
            freeVariablesCLM reduced `shouldBe` OrderedSet.singleton "y"
          other -> expectationFailure $ "unexpected sequential substitution: " ++ show other

      it "keeps a sequential binder shadowing the substitution domain" $ do
        let expression = CLMPROG
              [ CLMBIND "x" (CLMLIT (LInt 1))
              , CLMID "x"
              ]
            reduced = betaReduceCLM ("x", CLMLIT (LInt 99)) expression
        reduced `shouldBe` expression
        freeVariablesCLM reduced `shouldBe` OrderedSet.empty

      it "substitutes dependent binder types left-to-right" $ do
        let expression = CLMLAM (CLMLam
              [ ("a", CLMID "x")
              , ("y", CLMID "a")
              ] (CLMID "x"))
            reduced = betaReduceCLM ("x", CLMID "y") expression
        case reduced of
          CLMLAM (CLMLam [("a", firstType), (second, secondType)] body) -> do
            firstType `shouldBe` CLMID "y"
            second `shouldNotBe` "y"
            secondType `shouldBe` CLMID "a"
            body `shouldBe` CLMID "y"
          other -> expectationFailure $ "unexpected telescope substitution: " ++ show other

      it "treats handler lets and return binders as lexical scopes" $ do
        let operation = EffectOperationId "State" "get"
            handler = CLMHandler
              { clmHandlerName = "Scoped"
              , clmHandlerSlot = EffectSlotId "state" "State"
              , clmHandlerEffect = Id "State"
              , clmHandlerMode = ResumptionAbort
              , clmHandlerLets = [("state", CLMLIT (LInt 1))]
              , clmHandlerOperations = [(operation, CLMID "x")]
              , clmHandlerReturn = Just ("result", CLMID "x")
              , clmHandlerFinally = Just (CLMID "x")
              }
            reduced = betaReduceCLM ("x", CLMID "state")
              (CLMHANDLE CLMEMPTY handler)
        case reduced of
          CLMHANDLE _ handler' -> do
            let [(letBinder, _)] = clmHandlerLets handler'
                [(_, operationBody)] = clmHandlerOperations handler'
            letBinder `shouldNotBe` "state"
            operationBody `shouldBe` CLMID "state"
            clmHandlerReturn handler' `shouldBe` Just ("result", CLMID "state")
            clmHandlerFinally handler' `shouldBe` Just (CLMID "state")
          other -> expectationFailure $ "unexpected handler substitution: " ++ show other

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

    it "inlines checked values while preserving one evaluation of effectful bodies" $ do
      let checkedY = CLMTYPED (CLMID "y") (CLMID "Int")
          functions = Map.fromList
            [ ("observeThenReturn", CLMLam [("x", CLMID "Int")] $
                CLMPROG
                  [ CLMAPP (CLMID "observe") [CLMID "x"]
                  , CLMID "x"
                  ])
            , ("main", CLMLam [] $
                CLMAPP (CLMID "observeThenReturn") [checkedY])
            ]
          flags = OptFlags True False False False False True
          (optimized, _) = optimizeCLMProgram flags functions
      Map.lookup "main" optimized `shouldBe`
        Just (CLMLam [] $
          CLMPROG
            [ CLMAPP (CLMID "observe") [checkedY]
            , checkedY
            ])

    it "freshens nested binders so inlining cannot capture caller variables" $ do
      let functions = Map.fromList
            [ ("nested", CLMLam [("x", CLMID "Int")] $
                CLMAPP (CLMLAM (CLMLam [("y", CLMID "Int")] (CLMID "x")))
                  [CLMLIT (LInt 0)])
            , ("main", CLMLam [] $
                CLMAPP (CLMID "nested")
                  [CLMTYPED (CLMID "y") (CLMID "Int")])
            ]
          flags = OptFlags True False False False False True
          (optimized, _) = optimizeCLMProgram flags functions
      case Map.lookup "main" optimized of
        Just (CLMLam [] body) ->
          OrderedSet.member "y" (freeVarsCLM body) `shouldBe` True
        other -> expectationFailure $ "unexpected optimized main: " ++ show other

    it "uses sequential CLMPROG scope for closure capture analysis" $ do
      let body = CLMPROG
            [ CLMBIND "local" (CLMID "outside")
            , CLMAPP (CLMID "observe") [CLMID "local"]
            ]
      freeVarsCLM body `shouldBe`
        OrderedSet.fromList ["observe", "outside"]

    it "does not unroll mutually recursive helpers while inlining" $ do
      let functions = Map.fromList
            [ ("left", CLMLam [("x", CLMID "Int")] $
                CLMAPP (CLMID "right") [CLMID "x"])
            , ("right", CLMLam [("x", CLMID "Int")] $
                CLMAPP (CLMID "left") [CLMID "x"])
            , ("main", CLMLam [] $
                CLMAPP (CLMID "left") [CLMLIT (LInt 1)])
            ]
          flags = OptFlags True False False False False True
          (optimized, _) = optimizeCLMProgram flags functions
      Map.lookup "main" optimized `shouldBe`
        Just (CLMLam [] (CLMAPP (CLMID "left") [CLMLIT (LInt 1)]))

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
          problems = validateRuntimeCore closedRuntimeCorePolicy program
          summaries = map runtimeProblemSummary problems
      summaries `shouldContain`
        ["missing entry point", "runtime signature arity mismatch"]
      map runtimeProblemKind problems `shouldContain`
        [RuntimeMissingEntryPoint, RuntimeCoreInvariant]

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
  , requestSlot = EffectSlotId "console" "Console"
  , requestRowLabel = "console"
  , requestEffectType = Id "Console"
  , requestResultType = Id "Unit"
  , requestResumption = ResumptionAbort
  }
