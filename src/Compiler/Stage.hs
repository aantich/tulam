module Compiler.Stage
  ( StageId(..)
  , StageStatus(..)
  , StageDescriptor(..)
  , PassId(..)
  , PassKind(..)
  , PassDescriptor(..)
  , allStages
  , allCompilerPasses
  , lookupStage
  , lookupPass
  , validateStageRegistry
  , stageDriver, stageProject, stageModule, stageLexer, stageParser, stageDesugar
  , stageEnvironment, stageSafety, stageTypeCheck, stageElaboration
  , stageMonomorphization, stageSpecialization, stageCLM, stageEffects, stageOptimization
  , stageTargetPlanning, stageProvider, stageNativeCore, stageOwnership
  , stageLIR, stageLLVM, stageToolchain, stageNativeRuntime, stageInternal
  ) where

import Data.Char (isAlphaNum, isLower)
import Data.List (group, sort)

newtype StageId = StageId { unStageId :: String }
  deriving (Show, Eq, Ord)

data StageStatus = StageImplemented | StageFoundation | StagePlanned
  deriving (Show, Eq, Ord)

data StageDescriptor = StageDescriptor
  { stageId :: StageId
  , stageLabel :: String
  , stageOrder :: Int
  , stageOwner :: String
  , stageStatus :: StageStatus
  } deriving (Show, Eq)

newtype PassId = PassId { unPassId :: String }
  deriving (Show, Eq, Ord)

data PassKind
  = ParsePass | AnalysisPass | TransformPass | OptimizationPass
  | LoweringPass | CodegenPass | RuntimePass | ProviderPass
  deriving (Show, Eq, Ord)

data PassDescriptor = PassDescriptor
  { passId :: PassId
  , passLabel :: String
  , passStage :: StageId
  , passKind :: PassKind
  , passStatus :: StageStatus
  , passOwner :: String
  } deriving (Show, Eq)

stageDriver, stageProject, stageModule, stageLexer, stageParser, stageDesugar :: StageId
stageEnvironment, stageSafety, stageTypeCheck, stageElaboration :: StageId
stageMonomorphization, stageSpecialization, stageCLM, stageEffects, stageOptimization :: StageId
stageTargetPlanning, stageProvider, stageNativeCore, stageOwnership :: StageId
stageLIR, stageLLVM, stageToolchain, stageNativeRuntime, stageInternal :: StageId
stageDriver = StageId "driver"
stageProject = StageId "project"
stageModule = StageId "module"
stageLexer = StageId "lexer"
stageParser = StageId "parser"
stageDesugar = StageId "desugar"
stageEnvironment = StageId "environment"
stageSafety = StageId "safety"
stageTypeCheck = StageId "type-check"
stageElaboration = StageId "elaboration"
stageMonomorphization = StageId "monomorphization"
stageSpecialization = StageId "specialization"
stageCLM = StageId "clm"
stageEffects = StageId "effects"
stageOptimization = StageId "optimization"
stageTargetPlanning = StageId "target-planning"
stageProvider = StageId "provider"
stageNativeCore = StageId "native-core"
stageOwnership = StageId "ownership"
stageLIR = StageId "lir"
stageLLVM = StageId "llvm"
stageToolchain = StageId "toolchain"
stageNativeRuntime = StageId "native-runtime"
stageInternal = StageId "internal"

allStages :: [StageDescriptor]
allStages =
  [ s stageDriver "driver" 0 "app/Main.hs" StageImplemented
  , s stageProject "project discovery and planning" 5 "Project" StageImplemented
  , s stageModule "module discovery and loading" 10 "ModuleSystem" StageImplemented
  , s stageLexer "lexing" 20 "Lexer" StageImplemented
  , s stageParser "parsing" 30 "Parser" StageImplemented
  , s stageDesugar "surface desugaring" 40 "Pipeline" StageImplemented
  , s stageEnvironment "environment construction" 50 "Pipeline" StageImplemented
  , s stageSafety "structural safety" 60 "CaseOptimization" StageImplemented
  , s stageTypeCheck "type checking" 70 "TypeCheck" StageImplemented
  , s stageElaboration "typed elaboration" 80 "TypeElaborate/ElabCore" StageImplemented
  , s stageMonomorphization "monomorphization" 90 "Monomorphize" StageImplemented
  , s stageSpecialization "specialization" 100 "Specialize" StageImplemented
  , s stageTargetPlanning "target and artifact planning" 105 "CompileDriver" StageFoundation
  , s stageCLM "Stage-R to runtime-core conversion" 110 "ElabToCLM/CLM" StageImplemented
  , s stageEffects "effect elaboration" 115 "EffectLowering" StageImplemented
  , s stageOptimization "artifact-local runtime-core optimization" 120 "CLMOptimize" StageImplemented
  , s stageProvider "target provider contract freezing" 150 "Compiler.TargetProvider" StageImplemented
  , s stageNativeCore "typed native-core lowering" 152 "Backends.LLVM.NativeCore" StageImplemented
  , s stageOwnership "ownership, lifetime, and reuse" 155 "Backends.LLVM.NativeCore" StageImplemented
  , s stageLIR "low-level IR lowering" 160 "Backends.LLVM.CLMToLIR" StageImplemented
  , s stageLLVM "LLVM emission" 170 "Backends.LLVM.LIRToLLVM" StageImplemented
  , s stageToolchain "external toolchain and linking" 180 "Backends.LLVM.NativeCompile" StageImplemented
  , s stageNativeRuntime "native runtime" 190 "runtime/LLVM" StageFoundation
  , s (StageId "laziness") "laziness and demand analysis" 210 "future Laziness provider" StagePlanned
  , s (StageId "concurrency") "concurrency lowering" 220 "future Concurrency provider" StagePlanned
  , s (StageId "interop") "foreign metadata and interop" 230 "MetadataResolver" StageFoundation
  , s stageInternal "compiler invariant handling" 1000 "compiler" StageImplemented
  ]
  where s = StageDescriptor

allCompilerPasses :: [PassDescriptor]
allCompilerPasses =
  [ p "project.discover" "discover project root" stageProject AnalysisPass StageImplemented "Project"
  , p "project.manifest" "parse, normalize, and check project manifest" stageProject AnalysisPass StageImplemented "Project"
  , p "project.resolve" "resolve pinned project dependencies" stageProject AnalysisPass StageImplemented "Project"
  , p "project.graph" "validate project module graph" stageProject AnalysisPass StageImplemented "Project"
  , p "project.lock" "verify or write project lockfile" stageProject AnalysisPass StageImplemented "Project"
  , p "project.plan" "construct deterministic project build plan" stageProject AnalysisPass StageImplemented "Project"
  , p "parse" "parse source module" stageParser ParsePass StageImplemented "Parser"
  , p "desugar.surface" "surface desugaring" stageDesugar TransformPass StageImplemented "Pipeline"
  , p "desugar.strings" "string literal desugaring" stageDesugar TransformPass StageImplemented "Pipeline"
  , p "desugar.actions" "action desugaring" stageDesugar TransformPass StageImplemented "Pipeline"
  , p "environment.build" "environment construction" stageEnvironment AnalysisPass StageImplemented "Pipeline"
  , p "desugar.records" "record desugaring" stageDesugar TransformPass StageImplemented "Pipeline"
  , p "cases.optimize" "case expansion" stageSafety TransformPass StageImplemented "CaseOptimization"
  , p "safety.positivity" "positivity checking" stageSafety AnalysisPass StageImplemented "CaseOptimization"
  , p "safety.termination" "termination checking" stageSafety AnalysisPass StageImplemented "CaseOptimization"
  , p "safety.coverage" "coverage checking" stageSafety AnalysisPass StageImplemented "CaseOptimization"
  , p "safety.sealed" "sealed-class exhaustiveness" stageSafety AnalysisPass StageImplemented "CaseOptimization"
  , p "types.annotate" "surface type annotation" stageTypeCheck AnalysisPass StageImplemented "TypeCheck"
  , p "types.check" "bidirectional type checking" stageTypeCheck AnalysisPass StageImplemented "TypeCheck"
  , p "types.elaborate" "typed expression elaboration" stageElaboration TransformPass StageImplemented "TypeElaborate"
  , p "stage-r.close" "closed Stage-R construction" stageElaboration TransformPass StageImplemented "ElabCore"
  , p "dispatch.monomorphize" "semantic dispatch resolution" stageMonomorphization TransformPass StageImplemented "Monomorphize"
  , p "dispatch.specialize" "generic specialization" stageSpecialization TransformPass StageImplemented "Specialize"
  , p "clm.lower" "Stage-R to runtime-core lowering" stageCLM LoweringPass StageImplemented "ElabToCLM"
  , p "clm.verify" "closed runtime-core verification" stageCLM AnalysisPass StageImplemented "Compiler.RuntimeCore"
  , p "clm.optimize" "artifact-local runtime-core optimization" stageOptimization OptimizationPass StageImplemented "CLMOptimize"
  , p "clm.eta-reduce" "eta reduction" stageOptimization OptimizationPass StageImplemented "CLMOptimize"
  , p "clm.constant-fold" "constant folding" stageOptimization OptimizationPass StageImplemented "CLMOptimize"
  , p "clm.known-constructor" "known constructor reduction" stageOptimization OptimizationPass StageImplemented "CLMOptimize"
  , p "clm.dead-code-elim" "dead code elimination" stageOptimization OptimizationPass StageImplemented "CLMOptimize"
  , p "clm.inline-small" "small-function inlining" stageOptimization OptimizationPass StageImplemented "CLMOptimize"
  , p "target.plan" "artifact-local target and provider planning" stageTargetPlanning AnalysisPass StageImplemented "Backends.LLVM.NativeArtifact"
  , p "provider.freeze" "validate and freeze target provider contract" stageProvider ProviderPass StageImplemented "Backends.LLVM.ProviderPlan"
  , p "native.core.lower" "verified runtime core to typed native core" stageNativeCore LoweringPass StageImplemented "Backends.LLVM.NativeCore"
  , p "ownership.escape" "stack and region escape analysis" stageOwnership AnalysisPass StageImplemented "Backends.LLVM.NativeCore"
  , p "ownership.borrow" "interprocedural borrow inference" stageOwnership AnalysisPass StageImplemented "Backends.LLVM.NativeCore"
  , p "ownership.insert" "linear ownership operation insertion" stageOwnership TransformPass StageImplemented "Backends.LLVM.NativeCore"
  , p "ownership.verify" "native ownership verification" stageOwnership AnalysisPass StageImplemented "Backends.LLVM.NativeCore"
  , p "ownership.reuse" "drop-guided frame-limited reuse planning" stageOwnership OptimizationPass StageImplemented "Backends.LLVM.NativeCore"
  , p "ownership.optimize-lir" "optimize physical LIR ownership transfers" stageOwnership OptimizationPass StageImplemented "Backends.LLVM.LIROwnership"
  , p "ownership.materialize" "materialize verified ownership in native LIR" stageOwnership LoweringPass StageImplemented "Backends.LLVM.LIROwnership"
  , p "lir.lower" "verified runtime core to native LIR" stageLIR LoweringPass StageImplemented "Backends.LLVM.NativeProvider"
  , p "llvm.emit" "LIR to LLVM emission" stageLLVM CodegenPass StageImplemented "Backends.LLVM.LIRToLLVM"
  , p "jit.module" "write namespaced LLVM JIT module" stageLLVM CodegenPass StageImplemented "Backends.LLVM.NativeCompile"
  , p "toolchain.clang" "clang compilation and linking" stageToolchain CodegenPass StageImplemented "Backends.LLVM.NativeCompile"
  , p "jit.worker.start" "start isolated LLVM ORC worker" stageNativeRuntime RuntimePass StageImplemented "Compiler.JITWorker"
  , p "jit.execute" "load and execute LLVM module in ORC worker" stageNativeRuntime RuntimePass StageImplemented "Compiler.JITWorker"
  , p "debug.llvm-map" "LLVM debug metadata emission" stageLLVM CodegenPass StagePlanned "Backends.LLVM"
  , p "effects.elaborate" "request and deep-handler elaboration" stageEffects LoweringPass StageImplemented "EffectLowering"
  , p "laziness.demand" "demand and thunk lowering" (StageId "laziness") TransformPass StagePlanned "future provider"
  , p "concurrency.lower" "structured concurrency lowering" (StageId "concurrency") LoweringPass StagePlanned "future provider"
  , p "interop.resolve" "foreign metadata resolution" (StageId "interop") ProviderPass StageFoundation "MetadataResolver"
  ]
  where
    p ident label st kind status owner =
      PassDescriptor (PassId ident) label st kind status owner

lookupStage :: StageId -> Maybe StageDescriptor
lookupStage ident = findBy ((== ident) . stageId) allStages

lookupPass :: PassId -> Maybe PassDescriptor
lookupPass ident = findBy ((== ident) . passId) allCompilerPasses

validateStageRegistry :: [String]
validateStageRegistry =
  duplicates "stage" (map (unStageId . stageId) allStages)
    ++ duplicates "pass" (map (unPassId . passId) allCompilerPasses)
    ++ duplicates "stage order" (map (show . stageOrder) allStages)
    ++ [ "pass " ++ unPassId (passId p) ++ " references unknown stage "
           ++ unStageId (passStage p)
       | p <- allCompilerPasses, lookupStage (passStage p) == Nothing ]
    ++ [ "invalid stage id: " ++ unStageId (stageId descriptor)
       | descriptor <- allStages, not (validIdentifier (unStageId (stageId descriptor))) ]
    ++ [ "invalid pass id: " ++ unPassId (passId descriptor)
       | descriptor <- allCompilerPasses, not (validIdentifier (unPassId (passId descriptor))) ]
    ++ [ "stage metadata is incomplete: " ++ unStageId (stageId descriptor)
       | descriptor <- allStages
       , null (stageLabel descriptor) || null (stageOwner descriptor) ]
    ++ [ "pass metadata is incomplete: " ++ unPassId (passId descriptor)
       | descriptor <- allCompilerPasses
       , null (passLabel descriptor) || null (passOwner descriptor) ]
    ++ [ "implemented pass belongs to a planned stage: " ++ unPassId (passId descriptor)
       | descriptor <- allCompilerPasses, passStatus descriptor == StageImplemented
       , Just ownerStage <- [lookupStage (passStage descriptor)]
       , stageStatus ownerStage == StagePlanned ]
  where
    duplicates kind xs =
      [ "duplicate " ++ kind ++ " id: " ++ head g
      | g <- group (sort xs), length g > 1 ]
    validIdentifier [] = False
    validIdentifier value = isLower (head value)
      && all (\c -> isAlphaNum c || c == '-' || c == '.') value

findBy :: (a -> Bool) -> [a] -> Maybe a
findBy _ [] = Nothing
findBy f (x:xs) | f x = Just x
                | otherwise = findBy f xs
