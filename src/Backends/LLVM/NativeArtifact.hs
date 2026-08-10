-- | Construction of the canonical executable artifact for the native target.
--
-- This module is the only native adapter allowed to see the checked compiler
-- environment.  Its result contains a closed 'RuntimeCoreProgram' plus target
-- capabilities; the LIR provider never reaches back into Surface declarations
-- or mutable compiler state.
module Backends.LLVM.NativeArtifact
  ( NativeArtifact(..)
  , buildNativeArtifact
  , computeNullaryAsNull
  , computeProvenAcyclicNames
  ) where

import qualified Data.HashMap.Strict as Map
import qualified Data.HashSet as Set
import qualified Data.Set as NameSet
import Control.Exception (evaluate)
import Control.Monad.IO.Class (liftIO)
import Data.List (foldl', intercalate, nub)
import Data.Maybe (fromMaybe)

import Backends.LLVM.LIR (LType)
import Backends.LLVM.ProviderPlan
import ClassDispatch
import CLM (CLMExpr(..), CLMLam(..))
import CLMOptimize (CLMOptResult, clmSize)
import CompileDriver
import Compiler.RuntimeCore
import Compiler.RuntimePipeline
import Compiler.SemanticType
  ( SemanticConstructor(..)
  , SemanticField(..)
  , SemanticTypeDescriptor(..)
  , TypeCategory(..)
  , TypeCode(..)
  )
import Compiler.TargetProvider (TargetProviderPlan(..))
import EffectCore
  ( EffectOperationId(..)
  , EffectSlotId
  , effectSlotId
  , effectTypeHead
  )
import EffectLowering
import ElabCore (ElabBinder(..), ElabLambda(..))
import ElabMetadata
  ( ElabOrigin(..)
  , Relevance(..)
  , SemanticId(..)
  , binderRelevance
  , rootOrigin
  )
import ElabToCLM
import Logs
import Monomorphize (buildHandlerOpsMap)
import State
import Surface
import TypeCheck (toStageRLambda)

data NativeArtifact = NativeArtifact
  { nativeArtifactCore :: RuntimeCoreProgram
  , nativeArtifactProviderPlan :: LLVMProviderPlan
  , nativeArtifactTypeStorage :: Map.HashMap Name LType
  , nativeArtifactAcyclicNames :: Set.HashSet Name
  , nativeArtifactNullaryConstructors :: Set.HashSet Name
  , nativeArtifactClassLayouts :: Map.HashMap Name (Int, Int)
  , nativeArtifactOptimizationResults :: [CLMOptResult]
  , nativeArtifactCoreBeforeEffects :: Map.HashMap Name CLMLam
  }

buildNativeArtifact
  :: Environment
  -> InterpreterState
  -> [Name]
  -> IntState (Either Diagnostic NativeArtifact)
buildNativeArtifact env compilerState requestedEntries = do
  planned <- runRegisteredPass (PassId "target.plan") $ do
    let result = planNativeArtifact env compilerState requestedEntries
    digest <- liftIO $ evaluate (nativePlanDigest result)
    let planFields = case result of
          Right (_, plan, _, _) ->
            [ ("functions", show (Map.keys (cpFunctions plan)))
            , ("instances", show (Map.keys (cpInstances plan)))
            ]
          Left _ -> []
    emitCompilerEvent Trace stageTargetPlanning EventSummary "native-artifact-plan"
      "forced native artifact plan" Nothing
      (("digest", show digest) : planFields)
    pure result
  case planned of
    Left diagnostic -> pure (Left diagnostic)
    Right (classPlan, plan, allTargetExterns, targetInstanceMap) ->
      buildClosedArtifact env compilerState classPlan plan
        allTargetExterns targetInstanceMap

planNativeArtifact
  :: Environment
  -> InterpreterState
  -> [Name]
  -> Either Diagnostic
       ( ClassDispatchPlan
       , CompilationPlan
       , Map.HashMap Name ([Var], Expr, Maybe (Name, String))
       , Map.HashMap Name Lambda
       )
planNativeArtifact env compilerState requestedEntries = do
  allTargetExterns <- case Map.lookup nativeTarget (targetExterns env) of
    Nothing -> Left $ artifactDiagnostic "TLC-TARGET-0001" stageTargetPlanning
      TargetDiagnostic "native target is unavailable"
      "Load lib/Backend/LLVM/Native.tl first."
    Just externs -> Right externs

  let flags = currentFlags compilerState
      classPlan = buildClassDispatchPlan nativeTarget env
      classRoots = Map.keys (cdpOwners classPlan)
      providerRoots = collectTargetProviderRoots nativeTarget env
      plan = buildCompilationPlanWithRoots (debugTrace flags)
        requestedEntries (classRoots ++ providerRoots) nativeTarget
        (monomorphLevel flags) (specLevel flags) env compilerState
      targetInstanceMap = fromMaybe Map.empty
        (Map.lookup nativeTarget (targetInstances env))
      missingProviderDetails = missingIntrinsicProviders env allTargetExterns
        targetInstanceMap requestedEntries plan
      missingProviders = map fst missingProviderDetails

  if not (null missingProviders)
    then Left $ artifactDiagnostic "TLC-TARGET-0003" stageTargetPlanning
      TargetDiagnostic "intrinsic provider is unavailable"
      ("The native target has no provider for:\n"
        ++ unlines
          [ "  - " ++ requirement ++ providerOriginSuffix origins
          | (requirement, origins) <- missingProviderDetails
          ])
    else if not (null (cpStageRIssues plan))
      then Left $ artifactDiagnostic "TLC-ELAB-0001" stageElaboration
        StaticDiagnostic "typed IR boundary failed"
        (unlines (map ("  - " ++) (cpStageRIssues plan)))
    else if not (null (cpEvidenceIssues plan))
      then Left (evidenceDiagnostic (cpEvidenceIssues plan))
    else if not (null (cpUnresolved plan))
      then Left $ artifactDiagnostic "TLC-MONO-0001" stageMonomorphization
        StaticDiagnostic "unresolved semantic dispatch"
        (unlines (map ("  - " ++) (cpUnresolved plan)))
    else Right (classPlan, plan, allTargetExterns, targetInstanceMap)

buildClosedArtifact
  :: Environment
  -> InterpreterState
  -> ClassDispatchPlan
  -> CompilationPlan
  -> Map.HashMap Name ([Var], Expr, Maybe (Name, String))
  -> Map.HashMap Name Lambda
  -> IntState (Either Diagnostic NativeArtifact)
buildClosedArtifact env compilerState classPlan plan allTargetExterns
    targetInstanceMap =
  let compilableInstances = Map.filter isRuntimeInstance (cpInstances plan)
      compilable = Map.union (cpFunctions plan) compilableInstances
      compiledStageR = Map.union (cpFunctionsR plan) (cpInstancesR plan)
  in if Map.null compilable
    then pure $ Left $ artifactDiagnostic "TLC-TARGET-0002" stageTargetPlanning
      TargetDiagnostic "no compilable functions found"
      "Check that the entry function exists and has concrete types."
    else do
      let loweringEnv = env
            { topLambdas = Map.union compilable (topLambdas env) }
          handlerOperations = buildHandlerOpsMap nativeTarget env
          selectedProviders = LoweringProviders
            { loweringProviderInstances = targetInstanceMap
            , loweringProviderHandlers = handlerOperations
            , loweringProviderExterns = NameSet.fromList (Map.keys allTargetExterns)
            , loweringCanonicalStageR = compiledStageR
            }
          lowerPlanned name signature = case Map.lookup name compiledStageR of
            Nothing -> (CLMLam [] (CLMERR
              ("missing Stage-R for planned declaration " ++ name)
              (lamSrcInfo signature)), [], [])
            Just stageRLambda ->
              let lower
                    | name `elem` cpEntryPoints plan =
                        lowerElabLambdaWithHandlers loweringEnv selectedProviders
                          (deploymentDefaults loweringEnv signature)
                    | otherwise = lowerElabLambda loweringEnv selectedProviders
                  result = lower stageRLambda
              in ( elabCLMLambda result
                 , elabCLMProblems result
                 , elabCLMProviderDecisions result
                 )
      (coreBeforeEffects, closedEffectProviders, loweringProblems) <-
        runRegisteredPass (PassId "clm.lower") $ do
          plannedEntries <- mapM
            (\(name, signature) -> forceNamedLowering "planned" name $
              let (lowered, loweringProblemsForName, providerDecisions) =
                    lowerPlanned name signature
                  rewritten = if Map.member name (cdpOwners classPlan)
                    then rewriteClassImplementation loweringEnv classPlan name lowered
                    else rewriteClassCalls classPlan lowered
              in (rewritten, loweringProblemsForName, providerDecisions))
            (Map.toList compilable)
          classEntries <- mapM
            (\(name, stageRLambda) -> forceNamedLowering "class" name $
              let result = lowerElabLambda loweringEnv selectedProviders stageRLambda
              in ( rewriteClassImplementation loweringEnv classPlan name
                     (elabCLMLambda result)
                 , elabCLMProblems result
                 , elabCLMProviderDecisions result
                 ))
            (Map.toList (cdpStageR classPlan))
          let plannedLowerings = Map.fromList plannedEntries
              classLowerings = Map.fromList classEntries
              plannedCore = Map.map first3 plannedLowerings
              classCore = Map.union (Map.map first3 classLowerings)
                (cdpFunctions classPlan)
              providerResult@(effectProviders, effectProviderProblems) =
                targetEffectProviders loweringEnv
          providerDigest <- liftIO $ evaluate (providerLoweringDigest providerResult)
          emitCompilerEvent Trace stageCLM EventSummary "effect-providers"
            "forced native effect providers" Nothing
            [("digest", show providerDigest), ("providers", show (Map.size effectProviders))]
          let problems = nub $
                concatMap second3 (Map.elems plannedLowerings)
                  ++ concatMap second3 (Map.elems classLowerings)
                  ++ effectProviderProblems
              result =
                ( Map.union plannedCore classCore
                , effectProviders
                , problems
                )
          digest <- liftIO $ evaluate (closedLoweringDigest result)
          emitCompilerEvent Trace stageCLM EventSummary "runtime-core-lowering"
            "forced Stage-R lowering result" Nothing [("digest", show digest)]
          pure result

      loweredEffects <- runRegisteredPass (PassId "effects.elaborate") $ do
        emitCompilerEvent Trace stageEffects EventSummary "effect-lowering-input"
          "captured artifact-local runtime core before effect lowering" Nothing
          [ ("roots", show (cpEntryPoints plan))
          , ("functionCount", show (Map.size coreBeforeEffects))
          ]
        let result = lowerEffectProgramFrom (cpEntryPoints plan)
              RejectUnhandledEffects closedEffectProviders coreBeforeEffects
        digest <- liftIO $ evaluate (effectLoweringDigest result)
        emitCompilerEvent Trace stageEffects EventSummary "effect-lowering"
          "forced effect-lowered runtime core" Nothing
          ([ ("digest", show digest) ] ++ case result of
            Left _ -> [("status", "failed")]
            Right functions ->
              [ ("status", "lowered")
              , ("functionCount", show (Map.size functions))
              ])
        pure result
      case loweredEffects of
        Left problem -> pure $ Left $ artifactDiagnostic "TLC-EFFECT-0006" stageEffects
          StaticDiagnostic "effect lowering failed"
          (renderEffectLoweringError problem)
        Right effectFunctions -> do

          let
            allSignatures = Map.union compilable (cdpSignatures classPlan)
            allStageRSignatures = Map.union compiledStageR (cdpStageR classPlan)
            signatureMap = Map.fromList
              [ (name, runtimeSignatureFor allStageRSignatures name signature)
              | (name, signature) <- Map.toList allSignatures
              ]
            originMap = Map.fromList
              [ (name, maybe (rootOrigin (lamSrcInfo signature)) elabLamOrigin
                    (Map.lookup name allStageRSignatures))
              | (name, signature) <- Map.toList allSignatures
              ]
            unoptimizedCore = RuntimeCoreProgram
              { runtimeEntryPoints = cpEntryPoints plan
              , runtimeFunctions = effectFunctions
              , runtimeSignatures = signatureMap
              , runtimeOrigins = originMap
              }
            stageRProblems =
              [ RuntimeCoreProblem RuntimeCoreInvariant name "missing Stage-R declaration"
                  "Artifact planning selected a Surface declaration without a closed Stage-R body."
              | name <- Map.keys compilable
              , not (Map.member name compiledStageR)
              ]
              ++
              [ RuntimeCoreProblem RuntimeCoreInvariant name "missing class Stage-R declaration"
                  "A class implementation was not closed over Stage-R."
              | name <- Map.keys (cdpOwners classPlan)
              , not (Map.member name (cdpStageR classPlan))
              ]
              ++
              [ RuntimeCoreProblem RuntimeCoreInvariant
                  (stageRProblemName loweringProblem)
                  "provider did not close over Stage-R"
                  (stageRProblemDetail loweringProblem ++ " ("
                    ++ show (stageRProblemSource loweringProblem) ++ ")")
              | loweringProblem <- loweringProblems
              ]

          if not (null stageRProblems)
            then pure $ Left (runtimeProblemsDiagnostic
              "Stage-R artifact boundary failed" Nothing originMap stageRProblems)
            else do
              let nativePolicy = closedRuntimeCorePolicy
                    { runtimeMaxRetainedFields = Just 255 }
              pipelineResult <- runRuntimePipelineRegistered nativePolicy
                (optSettings (currentFlags compilerState)) unoptimizedCore
              case pipelineResult of
                Left failure -> pure $ Left $ runtimeProblemsDiagnostic
                  "runtime-core verification failed"
                  (Just (pipelineFailureCheckpoint failure))
                  originMap
                  (pipelineFailureProblems failure)
                Right pipeline -> do
                  let closedCore = pipelineRuntimeCore pipeline
                      finalReferences = runtimeCoreReferences closedCore
                      classLayouts = Map.fromList
                        [ (className,
                            (cmTag metadata, length (cmAllFields metadata)))
                        | (className, metadata) <- Map.toList (classDecls env)
                        ]
                      freezeResult = restrictLLVMProviderPlan finalReferences <$>
                        buildLLVMProviderPlan nativeTarget
                          (instanceLambdas env) targetInstanceMap allTargetExterns
                  providerResult <- runRegisteredPass (PassId "provider.freeze") $ do
                    digest <- liftIO $ evaluate (providerPlanDigest freezeResult)
                    emitCompilerEvent Trace stageProvider EventSummary "provider-plan"
                      "froze native declarative provider plan" Nothing
                      (providerPlanEventFields freezeResult ++ [("digest", show digest)])
                    pure freezeResult
                  case providerResult of
                    Left providerProblems -> pure $ Left $ artifactDiagnostic
                      "TLC-TARGET-0004" stageProvider TargetDiagnostic
                      "invalid native provider contract"
                      (unlines
                        [ "  - " ++ llvmProviderProblemSummary problem ++ ": "
                            ++ llvmProviderProblemDetail problem
                        | problem <- providerProblems
                        ])
                    Right providerPlan -> do
                      let nullaryConstructors = computeNullaryAsNull env
                          typeStorage = Map.union
                            (Map.fromList
                              [ (typeName, llvmValueType providerPlan (Id typeName))
                              | typeName <- Map.keys (types env)
                              ])
                            (llvmCLMValueTypes providerPlan)
                          acyclicNames = computeProvenAcyclicNames
                            (semanticTypes env)
                      emitCompilerEvent Trace stageTargetPlanning EventSummary
                        "constructor-layout" "froze native constructor layout"
                        Nothing
                        [ ("nullaryAsNull", show (Set.toList nullaryConstructors))
                        , ("nullaryAsNullCount", show (Set.size nullaryConstructors))
                        ]
                      pure $ Right $ NativeArtifact
                        { nativeArtifactCore = closedCore
                      , nativeArtifactProviderPlan = providerPlan
                      , nativeArtifactTypeStorage = typeStorage
                      , nativeArtifactAcyclicNames = acyclicNames
                      , nativeArtifactNullaryConstructors = nullaryConstructors
                      , nativeArtifactClassLayouts = classLayouts
                      , nativeArtifactOptimizationResults =
                          pipelineOptimizationResults pipeline
                      , nativeArtifactCoreBeforeEffects = coreBeforeEffects
                      }
  where
    isRuntimeInstance signature = body signature /= Intrinsic
      && body signature /= Derive && body signature /= UNDEFINED

    forceNamedLowering kind name value = do
      emitCompilerEvent Trace stageCLM EventProgress "runtime-function"
        ("lowering " ++ kind ++ " function " ++ name) Nothing
        [("function", name), ("kind", kind)]
      digest <- liftIO $ evaluate (loweringDigest value)
      let decisions = third3 value
      emitCompilerEvent Trace stageCLM EventProgress "runtime-function"
        ("lowered " ++ kind ++ " function " ++ name) Nothing
        [ ("function", name)
        , ("kind", kind)
        , ("digest", show digest)
        , ("providerDecisions", providerDecisionSummary decisions)
        ]
      pure (name, value)

    first3 (value, _, _) = value
    second3 (_, value, _) = value
    third3 (_, _, value) = value

nativePlanDigest
  :: Either Diagnostic
       ( ClassDispatchPlan
       , CompilationPlan
       , Map.HashMap Name ([Var], Expr, Maybe (Name, String))
       , Map.HashMap Name Lambda
       )
  -> Int
nativePlanDigest (Left _) = 0
nativePlanDigest (Right (classPlan, plan, externs, targetInstancesForPlan)) = sum
  [ Map.size (cdpOwners classPlan)
  , Map.size (cpFunctions plan)
  , Map.size (cpInstances plan)
  , Map.size (cpFunctionsR plan)
  , Map.size (cpInstancesR plan)
  , Set.size (cpExternRefs plan)
  , length (cpUnresolved plan)
  , length (cpStageRIssues plan)
  , length (cpEvidenceIssues plan)
  , Map.size externs
  , Map.size targetInstancesForPlan
  ]

loweringDigest
  :: (CLMLam, [StageRLoweringProblem], [ProviderDecision])
  -> Int
loweringDigest (lambda, problems, decisions) =
  clmLambdaSize lambda + length problems + length decisions

providerPlanDigest :: Either [LLVMProviderProblem] LLVMProviderPlan -> Int
providerPlanDigest (Left problems) = length problems
providerPlanDigest (Right providerPlan) =
  Map.size (providerTypeRepresentations providerPlan)
    + Map.size (providerOperations providerPlan)

providerPlanEventFields
  :: Either [LLVMProviderProblem] LLVMProviderPlan
  -> [(String, String)]
providerPlanEventFields (Left problems) =
  [("status", "invalid"), ("problems", show (length problems))]
providerPlanEventFields (Right providerPlan) =
  [ ("status", "valid")
  , ("representations", show (Map.size
      (providerTypeRepresentations providerPlan)))
  , ("operations", show (Map.size (providerOperations providerPlan)))
  ]

providerDecisionSummary :: [ProviderDecision] -> String
providerDecisionSummary [] = "none"
providerDecisionSummary decisions = intercalate "," $ take 16 $ nub
  [ clean (providerDecisionCaller decision)
      ++ "->" ++ clean (providerDecisionCanonical decision)
      ++ "=" ++ providerDecisionOutcome decision
      ++ ":" ++ clean (providerDecisionTarget decision)
  | decision <- decisions
  ]
  where
    clean = concatMap (\character -> if character == '\0' then "<0>" else [character])

providerLoweringDigest
  :: (Map.HashMap EffectOperationId CLMLam, [StageRLoweringProblem])
  -> Int
providerLoweringDigest (providers, problems) =
  sum (map clmLambdaSize (Map.elems providers)) + length problems

closedLoweringDigest
  :: ( Map.HashMap Name CLMLam
     , Map.HashMap EffectOperationId CLMLam
     , [StageRLoweringProblem]
     )
  -> Int
closedLoweringDigest (functions, providers, problems) =
  sum (map clmLambdaSize (Map.elems functions))
    + sum (map clmLambdaSize (Map.elems providers))
    + length problems

effectLoweringDigest :: Either EffectLoweringError (Map.HashMap Name CLMLam) -> Int
effectLoweringDigest (Left problem) = length (renderEffectLoweringError problem)
effectLoweringDigest (Right functions) =
  sum (map clmLambdaSize (Map.elems functions))

clmLambdaSize :: CLMLam -> Int
clmLambdaSize (CLMLam _ expression) = clmSize expression
clmLambdaSize (CLMLamCases _ expressions) = sum (map clmSize expressions)

runtimeSignatureFor
  :: Map.HashMap Name ElabLambda
  -> Name
  -> Lambda
  -> RuntimeSignature
runtimeSignatureFor stageRSignatures name checkedSignature =
  case Map.lookup name stageRSignatures of
    Just stageRLambda -> RuntimeSignature
      [ elabBinderType binder
      | binder <- elabLamBinders stageRLambda
      , binderRelevance (elabBinderInfo binder) == Runtime
      ]
      (elabLamType stageRLambda)
    -- Dispatchers are compiler-generated runtime-core functions. Their
    -- signatures originate from the checked representative class method;
    -- source declarations themselves are required to have Stage-R above.
    Nothing -> RuntimeSignature
      (map typ (filter isRuntimeVar (params checkedSignature)))
      (lamType checkedSignature)

deploymentDefaults :: Environment -> Lambda -> [(EffectSlotId, Expr, Name)]
deploymentDefaults env signature =
  [ (slot, effectTy, handlerName)
  | (label, effectTy) <- entryEffectEntries (lamType signature)
  , Just effectName <- [effectTypeHead effectTy]
  , effectName `notElem` targetProvidedEffects env
  , Just handlerName <- [Map.lookup effectName (defaultHandlers env)]
  , Just slot <- [effectSlotId label effectTy]
  , maybe False (null . handlerParameters)
      (Map.lookup handlerName (effectHandlers env))
  ]

entryEffectEntries :: Expr -> [(Name, Expr)]
entryEffectEntries expression = goComputation expression
  where
    goComputation (EffType row _) = goRow row
    goComputation (Typed _ valueType) = goComputation valueType
    goComputation (LevelConstrained _ valueType) = goComputation valueType
    goComputation _ = []
    goRow (RowExtend label effectType rest) =
      (label, effectType) : goRow rest
    goRow _ = []

targetProvidedEffects :: Environment -> [Name]
targetProvidedEffects env =
  [ effectName
  | (_handlerName, (effectName, _parameters, _members)) <-
      maybe [] Map.toList (Map.lookup nativeTarget (targetHandlers env))
  ]

targetEffectProviders
  :: Environment
  -> (Map.HashMap EffectOperationId CLMLam, [StageRLoweringProblem])
targetEffectProviders env =
  ( Map.fromList [(operationId, elabCLMLambda result)
      | (operationId, result) <- lowered]
  , concatMap (elabCLMProblems . snd) lowered
  )
  where
    lowered =
      [ ( EffectOperationId effectName (lamName operation)
        , lowerElabLambda env selectedProviders stageRLambda
        )
      | (_handlerName, (effectName, _handlerParams, members)) <-
          maybe [] Map.toList (Map.lookup nativeTarget (targetHandlers env))
      , Function operation <- members
      , Just (_, stageRLambda) <- [toStageRLambda env Map.empty
          (lamName operation, operation)]
      ]
    targetInstanceMap = fromMaybe Map.empty
      (Map.lookup nativeTarget (targetInstances env))
    handlerOperationMap = buildHandlerOpsMap nativeTarget env
    selectedProviders = LoweringProviders
      { loweringProviderInstances = targetInstanceMap
      , loweringProviderHandlers = handlerOperationMap
      , loweringProviderExterns = NameSet.fromList $ maybe [] Map.keys
          (Map.lookup nativeTarget (targetExterns env))
      , loweringCanonicalStageR = Map.union
          (instanceLambdasR env) (topLambdasR env)
      }

missingIntrinsicProviders
  :: Environment
  -> Map.HashMap Name ([Var], Expr, Maybe (Name, String))
  -> Map.HashMap Name Lambda
  -> [Name]
  -> CompilationPlan
  -> [(Name, [String])]
missingIntrinsicProviders env targetExts targetInsts roots plan =
  [ (requirement, requirementOrigins requirement)
  | requirement <- nub
      [ candidate
      | candidate <- requirements
      , hasIntrinsicDeclaration candidate
      , not (hasTargetProvider candidate)
      ]
  ]
  where
    plannedEntries = Map.toList (cpFunctions plan) ++ Map.toList (cpInstances plan)
    planned = map snd plannedEntries
    requirements = roots ++ Map.keys (cpInstances plan)
      ++ concatMap (collectLambdaRefs env) planned
    requirementOrigins requirement = nub $
      [ "entry root" | requirement `elem` roots ]
      ++ [ "planned instance" | Map.member requirement (cpInstances plan) ]
      ++
      [ "referenced by " ++ owner
      | (owner, declaration) <- plannedEntries
      , requirement `elem` collectLambdaRefs env declaration
      ]
      ++
      [ "selected by checked Stage-R in " ++ owner
      | (owner, declaration) <-
          Map.toList (cpFunctionsR plan) ++ Map.toList (cpInstancesR plan)
      , requirement `elem` collectStageRInstanceRefs nativeTarget env declaration
      ]
      ++
      [ "selected by reachable Stage-R in " ++ owner
      | owner <- fromMaybe [] (Map.lookup requirement (cpInstanceRootOrigins plan))
      ]
      ++
      [ "selected by source Stage-R in " ++ owner
      | owner <- Map.keys (cpFunctions plan)
      , Just declaration <- [Map.lookup owner (topLambdasR env)]
      , requirement `elem` collectStageRInstanceRefs nativeTarget env declaration
      ]
    hasIntrinsicDeclaration requirement =
      maybe False isIntrinsicWrapper (lookupLambda requirement env)
        || any isMatchingIntrinsicInstance (Map.toList (instanceLambdas env))
      where
        isMatchingIntrinsicInstance (providerKey, provider) =
          providerMatches requirement providerKey && body provider == Intrinsic
    hasTargetProvider requirement = Map.member requirement targetExts
      || any (providerMatches requirement) (Map.keys targetInsts)
      || providerBase requirement `elem` targetHandlerProviders
    targetHandlerProviders =
      [ lamName operation
      | (_handlerName, (_effectName, _parameters, members)) <-
          maybe [] Map.toList (Map.lookup nativeTarget (targetHandlers env))
      , Function operation <- members
      ]
    providerBase = takeWhile (/= '\0')
    providerMatches requirement providerKey = providerKey == requirement
      || ('\0' `notElem` requirement
        && (requirement ++ "\0") `isPrefixOf` providerKey)
    isIntrinsicWrapper wrapper = case body wrapper of
      PatternMatches [CaseOf [] (Function provider) _] -> body provider == Intrinsic
      _ -> False
    isPrefixOf prefix value = take (length prefix) value == prefix

providerOriginSuffix :: [String] -> String
providerOriginSuffix [] = ""
providerOriginSuffix origins = " (" ++ intercalate ", " origins ++ ")"

computeNullaryAsNull :: Environment -> Set.HashSet Name
computeNullaryAsNull env = Set.fromList $ concatMap findNullConstructor $
  Map.elems groupedByType
  where
    constructorInfo =
      [ (typeName (lamType signature), constructorName,
          null (filter isRuntimeVar (params signature)))
      | (constructorName, (signature, _tag)) <- Map.toList (constructors env)
      ]
    groupedByType = foldl'
      (\groups (owner, constructorName, isNullary) ->
        Map.insertWith (++) owner [(constructorName, isNullary)] groups)
      Map.empty constructorInfo
    typeName (Id name) = name
    typeName (App (Id name) _) = name
    typeName (App value _) = typeName value
    typeName other = show other
    findNullConstructor constructorsForType =
      case [name | (name, True) <- constructorsForType] of
        [singleNullary] -> [singleNullary]
        _ -> []

-- | Prove which closed nominal object graphs cannot reach mutable storage.
-- The greatest fixed point deliberately admits recursive immutable data such
-- as @Disk = None | Cons Int Disk@. Generic, opaque, class, higher-order, and
-- unknown representations remain outside the proof and therefore retain the
-- cycle-capable runtime layout.
computeProvenAcyclicNames
  :: Map.HashMap Name SemanticTypeDescriptor
  -> Set.HashSet Name
computeProvenAcyclicNames descriptors = Set.union provenTypes provenConstructors
  where
    candidates = Map.filter eligible descriptors
    initial = Set.fromList (Map.keys candidates)
    provenTypes = settle initial
    settle current =
      let next = Set.filter
            (maybe False (descriptorIsAcyclic current) . (`Map.lookup` candidates))
            current
      in if next == current then current else settle next
    provenConstructors = Set.fromList
      [ semanticConstructorName constructor
      | typeName <- Set.toList provenTypes
      , Just descriptor <- [Map.lookup typeName candidates]
      , constructor <- semanticTypeConstructors descriptor
      ]

    eligible descriptor
      | not (null (semanticTypeParameters descriptor)) = False
      | otherwise = case semanticTypeCategory descriptor of
          PrimitiveType -> True
          DataType -> True
          OpaqueType -> False
          ClassType _ -> False

    descriptorIsAcyclic proven descriptor = case semanticTypeCategory descriptor of
      PrimitiveType -> True
      DataType -> all (constructorIsAcyclic proven)
        (semanticTypeConstructors descriptor)
      _ -> False

    constructorIsAcyclic proven = all
      (fieldIsAcyclic proven)
      . semanticConstructorFields

    fieldIsAcyclic proven field = not (semanticFieldRuntimeRelevant field)
      || codeIsAcyclic proven (semanticFieldType field)

    codeIsAcyclic proven code = case code of
      TCUniverse _ -> True
      TCBound _ -> False
      TCFree name -> Set.member name proven
      TCNominal _ name arguments -> Set.member name proven
        && all (codeIsAcyclic proven) arguments
      TCPi _ _ _ -> False
      TCTelescope fields -> all (codeIsAcyclic proven . snd) fields
      TCEffect _ _ -> False
      TCRowEmpty -> True
      TCRowExtend _ fieldType tailRow -> codeIsAcyclic proven fieldType
        && codeIsAcyclic proven tailRow

artifactDiagnostic
  :: String -> StageId -> DiagnosticCategory -> String -> String -> Diagnostic
artifactDiagnostic code stage category title detail =
  (mkDiagnostic code stage SeverityError category SourceInteractive title detail)
    { diagnosticTarget = Just nativeTarget }

runtimeProblemsDiagnostic
  :: String
  -> Maybe RuntimePipelineCheckpoint
  -> Map.HashMap Name ElabOrigin
  -> [RuntimeCoreProblem]
  -> Diagnostic
runtimeProblemsDiagnostic title checkpoint origins problems =
  let firstOwner = case problems of
        firstProblem:_ -> runtimeProblemOwner firstProblem
        [] -> ""
      primaryOrigin = Map.lookupDefault (rootOrigin SourceInteractive)
        firstOwner origins
      details = maybe "" (\value -> "checkpoint: " ++ show value ++ "\n") checkpoint
        ++ unlines
          [ "  - " ++ runtimeProblemOwner problem ++ ": "
              ++ runtimeProblemSummary problem ++ " ("
              ++ runtimeProblemDetail problem ++ ")"
          | problem <- problems
          ]
      (code, stage, category) =
        if any ((== RuntimeMissingEntryPoint) . runtimeProblemKind) problems
        then ("TLC-TARGET-0002", stageTargetPlanning, TargetDiagnostic)
        else ("TLC-CLM-0001", stageCLM, StaticDiagnostic)
      diagnostic = mkDiagnostic code stage SeverityError category
        (originSource primaryOrigin) title details
  in diagnostic
      { diagnosticTarget = Just nativeTarget
      , diagnosticNotes = originTraceNotes primaryOrigin
      }

originTraceNotes :: ElabOrigin -> [String]
originTraceNotes origin = case originChain origin of
  [] -> []
  chain -> ["Stage-R origin chain: " ++ intercalate " -> "
    (map semanticIdText chain)]

evidenceDiagnostic :: [EvidencePlanIssue] -> Diagnostic
evidenceDiagnostic [] = artifactDiagnostic "TLC-INTERNAL-0001" stageInternal
  InternalDiagnostic "evidence preflight failed" "No evidence issue was provided."
evidenceDiagnostic issues@(firstIssue:_) =
  (mkDiagnostic (evidenceIssueCode firstIssue) stageElaboration SeverityError
    StaticDiagnostic (evidenceIssueSource firstIssue)
    "implicit evidence resolution failed"
    (unlines (map (("  - " ++) . renderEvidencePlanIssue) issues)))
    { diagnosticTarget = Just nativeTarget }

nativeTarget :: Name
nativeTarget = "native"
