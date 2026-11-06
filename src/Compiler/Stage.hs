module Compiler.Stage
  ( StageId(..)
  , StageStatus(..)
  , StageDescriptor(..)
  , PassId(..)
  , OperationKind(..)
  , ContractId(..)
  , ContractKind(..)
  , ContractDescriptor(..)
  , PassDescriptor(..)
  , allStages
  , allCompilerContracts
  , allCompilerPasses
  , lookupStage
  , lookupContract
  , lookupPass
  , validateCompilerRegistry
  , validateStageRegistry
  , stageDriver, stageInput, stageProject, stageModule, stageLexer, stageParser, stageDesugar
  , stageEnvironment, stageSafety, stageTypeCheck, stageElaboration
  , stageMonomorphization, stageSpecialization, stageCLM, stageEffects, stageOptimization
  , stageTargetPlanning, stageProvider, stageNativeCore, stageOwnership
  , stageLIR, stageLLVM, stageToolchain, stageNativeRuntime, stageInternal
  ) where

import Data.Char (isAlphaNum, isLower)
import Data.List (group, nub, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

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

data OperationKind
  = StageTransitionOperation
  | TransformOperation
  | AnalysisOperation
  | VerificationGateOperation
  | CompilerQueryOperation
  | ProviderOperation
  deriving (Show, Eq, Ord)

newtype ContractId = ContractId { unContractId :: String }
  deriving (Show, Eq, Ord)

data ContractKind
  = ExternalContract
  | RepresentationContract
  | FactContract
  | CapabilityContract
  | QueryResultContract
  | ArtifactContract
  deriving (Show, Eq, Ord)

data ContractDescriptor = ContractDescriptor
  { contractId :: ContractId
  , contractLabel :: String
  , contractKind :: ContractKind
  , contractOwner :: String
  , contractStage :: StageId
  } deriving (Show, Eq)

data PassDescriptor = PassDescriptor
  { passId :: PassId
  , passLabel :: String
  , passStage :: StageId
  , operationKind :: OperationKind
  , operationInputs :: [ContractId]
  , operationOutputs :: [ContractId]
  , operationPredecessors :: [PassId]
  , passStatus :: StageStatus
  , passOwner :: String
  } deriving (Show, Eq)

stageDriver, stageInput, stageProject, stageModule, stageLexer, stageParser, stageDesugar :: StageId
stageEnvironment, stageSafety, stageTypeCheck, stageElaboration :: StageId
stageMonomorphization, stageSpecialization, stageCLM, stageEffects, stageOptimization :: StageId
stageTargetPlanning, stageProvider, stageNativeCore, stageOwnership :: StageId
stageLIR, stageLLVM, stageToolchain, stageNativeRuntime, stageInternal :: StageId
stageDriver = StageId "driver"
stageInput = StageId "input"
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
  , s stageInput "project inputs and immutable document snapshots" 2 "Compiler.Input" StageImplemented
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
  map attachContracts
  [ p "input.normalize" "normalize compilation and project inputs" stageInput StageTransitionOperation StageImplemented "Compiler.Input"
  , p "input.acquire" "acquire immutable document bytes" stageInput StageTransitionOperation StageImplemented "Compiler.Input"
  , p "input.publish" "publish immutable compilation inputs" stageInput VerificationGateOperation StageImplemented "Compiler.Input"
  , p "input.verify" "verify published input invariants" stageInput VerificationGateOperation StageImplemented "Compiler.Input"
  , p "syntax.lex" "lossless snapshot lexing" stageLexer StageTransitionOperation StageFoundation "Compiler.Syntax.Lex"
  , p "syntax.parse" "source-shaped lossless grammar" stageParser StageTransitionOperation StageFoundation "Compiler.Syntax.Parse"
  , p "syntax.verify" "verify syntax structure and grant strict syntax" stageParser VerificationGateOperation StageFoundation "Compiler.Syntax.Verify"
  , p "project.discover" "discover project root" stageProject CompilerQueryOperation StageImplemented "Project"
  , p "project.manifest" "parse, normalize, and check project manifest" stageProject StageTransitionOperation StageImplemented "Project"
  , p "project.graph" "validate project module graph" stageProject AnalysisOperation StageImplemented "Project"
  , p "project.lock" "verify or write project lockfile" stageProject VerificationGateOperation StageImplemented "Project"
  , p "project.plan" "construct deterministic project build plan" stageProject StageTransitionOperation StageImplemented "Project"
  , p "project.show" "query normalized project summary" stageProject CompilerQueryOperation StageImplemented "Project"
  , p "project.query-graph" "query project dependency graph" stageProject CompilerQueryOperation StageImplemented "Project"
  , p "parse" "parse source module" stageParser StageTransitionOperation StageImplemented "Parser"
  , p "desugar.surface" "surface desugaring" stageDesugar TransformOperation StageImplemented "Pipeline"
  , p "desugar.strings" "string literal desugaring" stageDesugar TransformOperation StageImplemented "Pipeline"
  , p "desugar.actions" "action desugaring" stageDesugar TransformOperation StageImplemented "Pipeline"
  , p "environment.build" "environment construction" stageEnvironment AnalysisOperation StageImplemented "Pipeline"
  , p "desugar.records" "record desugaring" stageEnvironment TransformOperation StageImplemented "Pipeline"
  , p "cases.optimize" "case expansion" stageSafety TransformOperation StageImplemented "CaseOptimization"
  , p "safety.positivity" "positivity checking" stageSafety AnalysisOperation StageImplemented "CaseOptimization"
  , p "safety.termination" "termination checking" stageSafety AnalysisOperation StageImplemented "CaseOptimization"
  , p "safety.coverage" "coverage checking" stageSafety AnalysisOperation StageImplemented "CaseOptimization"
  , p "safety.sealed" "sealed-class exhaustiveness" stageSafety AnalysisOperation StageImplemented "CaseOptimization"
  , p "types.annotate" "surface type annotation" stageTypeCheck AnalysisOperation StageImplemented "TypeCheck"
  , p "types.check" "bidirectional type checking" stageTypeCheck VerificationGateOperation StageImplemented "TypeCheck"
  , p "types.elaborate" "typed expression elaboration" stageElaboration StageTransitionOperation StageImplemented "TypeElaborate"
  , p "stage-r.close" "closed Stage-R construction" stageElaboration VerificationGateOperation StageFoundation "ElabCore"
  , p "dispatch.monomorphize" "semantic dispatch resolution" stageMonomorphization StageTransitionOperation StageFoundation "Monomorphize"
  , p "dispatch.specialize" "generic specialization" stageSpecialization StageTransitionOperation StageFoundation "Specialize"
  , p "target.plan" "artifact-local target and provider planning" stageTargetPlanning StageTransitionOperation StageImplemented "Backends.LLVM.NativeArtifact"
  , p "clm.lower" "Stage-R to runtime-core lowering" stageCLM StageTransitionOperation StageImplemented "ElabToCLM"
  , p "clm.verify" "closed runtime-core verification" stageCLM VerificationGateOperation StageImplemented "Compiler.RuntimeCore"
  , p "effects.elaborate" "request and deep-handler elaboration" stageEffects TransformOperation StageImplemented "EffectLowering"
  , p "clm.optimize" "artifact-local runtime-core optimization" stageOptimization TransformOperation StageImplemented "CLMOptimize"
  , p "clm.eta-reduce" "eta reduction" stageOptimization TransformOperation StageImplemented "CLMOptimize"
  , p "clm.inline-small" "small-function inlining" stageOptimization TransformOperation StageImplemented "CLMOptimize"
  , p "clm.constant-fold" "constant folding" stageOptimization TransformOperation StageImplemented "CLMOptimize"
  , p "clm.known-constructor" "known constructor reduction" stageOptimization TransformOperation StageImplemented "CLMOptimize"
  , p "clm.dead-code-elim" "dead code elimination" stageOptimization TransformOperation StageImplemented "CLMOptimize"
  , p "clm.verify-optimized" "verify optimized runtime core" stageOptimization VerificationGateOperation StageImplemented "Compiler.RuntimeCore"
  , p "provider.freeze" "validate and freeze target provider contract" stageProvider ProviderOperation StageImplemented "Backends.LLVM.ProviderPlan"
  , p "native.core.lower" "verified runtime core to typed native core" stageNativeCore StageTransitionOperation StageImplemented "Backends.LLVM.NativeCore"
  , p "ownership.escape" "stack and region escape analysis" stageOwnership AnalysisOperation StageImplemented "Backends.LLVM.NativeCore"
  , p "ownership.borrow" "interprocedural borrow inference" stageOwnership AnalysisOperation StageImplemented "Backends.LLVM.NativeCore"
  , p "ownership.insert" "linear ownership operation insertion" stageOwnership TransformOperation StageImplemented "Backends.LLVM.NativeCore"
  , p "ownership.verify" "native ownership verification" stageOwnership VerificationGateOperation StageImplemented "Backends.LLVM.NativeCore"
  , p "ownership.reuse" "drop-guided frame-limited reuse planning" stageOwnership TransformOperation StageImplemented "Backends.LLVM.NativeCore"
  , p "ownership.verify-reuse" "verify ownership after reuse" stageOwnership VerificationGateOperation StageImplemented "Backends.LLVM.NativeCore"
  , p "lir.lower" "verified runtime core to native LIR" stageLIR StageTransitionOperation StageImplemented "Backends.LLVM.NativeProvider"
  , p "ownership.optimize-lir" "optimize physical LIR ownership transfers" stageLIR TransformOperation StageImplemented "Backends.LLVM.LIROwnership"
  , p "ownership.materialize" "materialize verified ownership in native LIR" stageLIR StageTransitionOperation StageImplemented "Backends.LLVM.LIROwnership"
  , p "llvm.emit" "LIR to LLVM emission" stageLLVM StageTransitionOperation StageImplemented "Backends.LLVM.LIRToLLVM"
  , p "jit.module" "write namespaced LLVM JIT module" stageLLVM StageTransitionOperation StageImplemented "Backends.LLVM.NativeCompile"
  , p "debug.llvm-map" "LLVM debug metadata emission" stageLLVM TransformOperation StagePlanned "Backends.LLVM"
  , p "toolchain.clang" "clang compilation and linking" stageToolchain StageTransitionOperation StageImplemented "Backends.LLVM.NativeCompile"
  , p "jit.worker.start" "start isolated LLVM ORC worker" stageNativeRuntime StageTransitionOperation StageImplemented "Compiler.JITWorker"
  , p "jit.execute" "load and execute LLVM module in ORC worker" stageNativeRuntime CompilerQueryOperation StageImplemented "Compiler.JITWorker"
  , p "laziness.demand" "demand and thunk lowering" (StageId "laziness") TransformOperation StagePlanned "future provider"
  , p "concurrency.lower" "structured concurrency lowering" (StageId "concurrency") StageTransitionOperation StagePlanned "future provider"
  , p "interop.resolve" "foreign metadata resolution" (StageId "interop") ProviderOperation StageFoundation "MetadataResolver"
  ]
  where
    p ident label st kind status owner =
      PassDescriptor (PassId ident) label st kind [] [] [] status owner

-- Contract ownership is explicit. Display-stage order is not a dependency:
-- effects/optimization revisit RuntimeCore, and LIR has its own ownership pass.
allCompilerContracts :: [ContractDescriptor]
allCompilerContracts =
  [ ContractDescriptor (ContractId "representation.document-snapshot") "representation.document-snapshot" RepresentationContract "Compiler.Source.Snapshot" stageInput
  , ContractDescriptor (ContractId "representation.input-normalized") "representation.input-normalized" RepresentationContract "Compiler.Input" stageInput
  , ContractDescriptor (ContractId "representation.input-acquired") "representation.input-acquired" RepresentationContract "Compiler.Input" stageInput
  , ContractDescriptor (ContractId "representation.syntax-tokens") "representation.syntax-tokens" RepresentationContract "Compiler.Syntax.Lex" stageLexer
  , ContractDescriptor (ContractId "representation.syntax-tree") "representation.syntax-tree" RepresentationContract "Compiler.Syntax.Parse" stageParser
  , ContractDescriptor (ContractId "representation.project-manifest") "representation.project-manifest" RepresentationContract "Project" stageProject
  , ContractDescriptor (ContractId "representation.project-plan") "representation.project-plan" RepresentationContract "Project" stageProject
  , ContractDescriptor (ContractId "representation.legacy-surface") "representation.legacy-surface" RepresentationContract "Surface" stageParser
  , ContractDescriptor (ContractId "representation.legacy-environment") "representation.legacy-environment" RepresentationContract "State" stageEnvironment
  , ContractDescriptor (ContractId "representation.annotated-environment") "representation.annotated-environment" RepresentationContract "TypeCheck" stageTypeCheck
  , ContractDescriptor (ContractId "representation.checked-environment") "representation.checked-environment" RepresentationContract "TypeCheck" stageTypeCheck
  , ContractDescriptor (ContractId "representation.legacy-stage-r") "representation.legacy-stage-r" RepresentationContract "ElabCore" stageElaboration
  , ContractDescriptor (ContractId "representation.monomorphic-stage-r") "representation.monomorphic-stage-r" RepresentationContract "Monomorphize" stageMonomorphization
  , ContractDescriptor (ContractId "representation.specialized-stage-r") "representation.specialized-stage-r" RepresentationContract "Specialize" stageSpecialization
  , ContractDescriptor (ContractId "representation.artifact-plan") "representation.artifact-plan" RepresentationContract "Backends.LLVM.NativeArtifact" stageTargetPlanning
  , ContractDescriptor (ContractId "representation.runtime-core") "representation.runtime-core" RepresentationContract "Compiler.RuntimeCore" stageCLM
  , ContractDescriptor (ContractId "representation.provider-plan") "representation.provider-plan" RepresentationContract "Compiler.TargetProvider" stageProvider
  , ContractDescriptor (ContractId "representation.native-core") "representation.native-core" RepresentationContract "Backends.LLVM.NativeCore" stageNativeCore
  , ContractDescriptor (ContractId "representation.native-core-owned") "representation.native-core-owned" RepresentationContract "Backends.LLVM.NativeCore" stageOwnership
  , ContractDescriptor (ContractId "representation.lir") "representation.lir" RepresentationContract "Backends.LLVM.LIR" stageLIR
  , ContractDescriptor (ContractId "representation.physical-lir") "representation.physical-lir" RepresentationContract "Backends.LLVM.LIROwnership" stageLIR
  , ContractDescriptor (ContractId "representation.llvm") "representation.llvm" RepresentationContract "Backends.LLVM.LIRToLLVM" stageLLVM
  , ContractDescriptor (ContractId "capability.input-published") "capability.input-published" CapabilityContract "Compiler.Input" stageInput
  , ContractDescriptor (ContractId "capability.input-verified") "capability.input-verified" CapabilityContract "Compiler.Input" stageInput
  , ContractDescriptor (ContractId "capability.strict-syntax") "capability.strict-syntax" CapabilityContract "Compiler.Syntax.Verify" stageParser
  , ContractDescriptor (ContractId "capability.project-lock") "capability.project-lock" CapabilityContract "Project" stageProject
  , ContractDescriptor (ContractId "capability.types-checked") "capability.types-checked" CapabilityContract "TypeCheck" stageTypeCheck
  , ContractDescriptor (ContractId "capability.stage-r-closed") "capability.stage-r-closed" CapabilityContract "ElabCore" stageElaboration
  , ContractDescriptor (ContractId "capability.runtime-verified") "capability.runtime-verified" CapabilityContract "Compiler.RuntimeCore" stageCLM
  , ContractDescriptor (ContractId "capability.runtime-optimized-verified") "capability.runtime-optimized-verified" CapabilityContract "Compiler.RuntimeCore" stageCLM
  , ContractDescriptor (ContractId "capability.provider-frozen") "capability.provider-frozen" CapabilityContract "Compiler.TargetProvider" stageProvider
  , ContractDescriptor (ContractId "capability.ownership-verified") "capability.ownership-verified" CapabilityContract "Backends.LLVM.NativeCore" stageOwnership
  , ContractDescriptor (ContractId "capability.reuse-verified") "capability.reuse-verified" CapabilityContract "Backends.LLVM.NativeCore" stageOwnership
  , ContractDescriptor (ContractId "capability.worker") "capability.worker" CapabilityContract "Compiler.JITWorker" stageNativeRuntime
  , ContractDescriptor (ContractId "capability.interop") "capability.interop" CapabilityContract "MetadataResolver" (StageId "interop")
  , ContractDescriptor (ContractId "fact.project-graph") "fact.project-graph" FactContract "Project" stageProject
  , ContractDescriptor (ContractId "fact.sealed") "fact.sealed" FactContract "CaseOptimization" stageSafety
  , ContractDescriptor (ContractId "fact.positivity") "fact.positivity" FactContract "CaseOptimization" stageSafety
  , ContractDescriptor (ContractId "fact.coverage") "fact.coverage" FactContract "CaseOptimization" stageSafety
  , ContractDescriptor (ContractId "fact.termination") "fact.termination" FactContract "CaseOptimization" stageSafety
  , ContractDescriptor (ContractId "fact.native-escape") "fact.native-escape" FactContract "Backends.LLVM.NativeCore" stageNativeCore
  , ContractDescriptor (ContractId "fact.native-borrow") "fact.native-borrow" FactContract "Backends.LLVM.NativeCore" stageNativeCore
  , ContractDescriptor (ContractId "fact.optimization") "fact.optimization" FactContract "CLMOptimize" stageCLM
  , ContractDescriptor (ContractId "query.project-location") "query.project-location" QueryResultContract "Project" stageProject
  , ContractDescriptor (ContractId "query.project-summary") "query.project-summary" QueryResultContract "Project" stageProject
  , ContractDescriptor (ContractId "query.project-graph") "query.project-graph" QueryResultContract "Project" stageProject
  , ContractDescriptor (ContractId "query.execution") "query.execution" QueryResultContract "Compiler.JITWorker" stageNativeRuntime
  , ContractDescriptor (ContractId "artifact.binary") "artifact.binary" ArtifactContract "Backends.LLVM.NativeCompile" stageToolchain
  , ContractDescriptor (ContractId "artifact.jit-module") "artifact.jit-module" ArtifactContract "Backends.LLVM.NativeCompile" stageLLVM
  , ContractDescriptor (ContractId "external.host-request") "external.host-request" ExternalContract "app/Main.hs" stageDriver
  , ContractDescriptor (ContractId "external.foreign-metadata") "external.foreign-metadata" ExternalContract "MetadataResolver" stageDriver
  , ContractDescriptor (ContractId "representation.lazy-runtime-core") "representation.lazy-runtime-core" RepresentationContract "future provider" (StageId "laziness")
  , ContractDescriptor (ContractId "representation.concurrent-runtime-core") "representation.concurrent-runtime-core" RepresentationContract "future provider" (StageId "concurrency")
  ]

-- Missing entries remain empty and fail registry validation. No fallback
-- infers an input, output, or predecessor from this list's neighbors.
attachContracts :: PassDescriptor -> PassDescriptor
attachContracts descriptor =
  let (inputs,outputs,predecessors) = operationContracts (passId descriptor)
  in descriptor { operationInputs=map ContractId inputs, operationOutputs=map ContractId outputs
                , operationPredecessors=map PassId predecessors }

operationContracts :: PassId -> ([String],[String],[String])
operationContracts ident = case unPassId ident of
  "input.normalize" -> (["external.host-request"], ["representation.input-normalized"], [])
  "input.acquire" -> (["representation.input-normalized"], ["representation.input-acquired", "representation.document-snapshot"], ["input.normalize"])
  "input.publish" -> (["representation.input-acquired"], ["representation.input-acquired", "capability.input-published"], ["input.acquire"])
  "input.verify" -> (["capability.input-published"], ["capability.input-verified"], ["input.publish"])
  "syntax.lex" -> (["capability.input-published"], ["representation.syntax-tokens"], ["input.publish"])
  "syntax.parse" -> (["representation.syntax-tokens"], ["representation.syntax-tree"], ["syntax.lex"])
  "syntax.verify" -> (["representation.syntax-tree"], ["representation.syntax-tree", "capability.strict-syntax"], ["syntax.parse"])
  "project.discover" -> (["external.host-request"], ["query.project-location"], [])
  "project.manifest" -> (["query.project-location"], ["representation.project-manifest"], ["project.discover"])
  "project.graph" -> (["representation.project-manifest", "capability.input-verified"], ["fact.project-graph"], ["project.manifest", "input.verify"])
  "project.lock" -> (["fact.project-graph"], ["capability.project-lock"], ["project.graph"])
  "project.plan" -> (["fact.project-graph"], ["representation.project-plan"], ["project.graph"])
  "project.show" -> (["representation.project-plan"], ["query.project-summary"], ["project.plan"])
  "project.query-graph" -> (["representation.project-plan"], ["query.project-graph"], ["project.plan"])
  "parse" -> (["representation.document-snapshot"], ["representation.legacy-surface"], ["input.acquire"])
  "desugar.surface" -> (["representation.legacy-surface"], ["representation.legacy-surface"], ["parse"])
  "desugar.strings" -> (["representation.legacy-surface"], ["representation.legacy-surface"], ["desugar.surface"])
  "desugar.actions" -> (["representation.legacy-surface"], ["representation.legacy-surface"], ["desugar.strings"])
  "environment.build" -> (["representation.legacy-surface"], ["representation.legacy-surface", "representation.legacy-environment"], ["desugar.actions"])
  "desugar.records" -> (["representation.legacy-surface", "representation.legacy-environment"], ["representation.legacy-surface", "representation.legacy-environment"], ["environment.build"])
  "cases.optimize" -> (["representation.legacy-surface", "representation.legacy-environment"], ["representation.legacy-surface", "representation.legacy-environment"], ["desugar.records"])
  "safety.sealed" -> (["representation.legacy-surface", "representation.legacy-environment"], ["representation.legacy-surface", "representation.legacy-environment", "fact.sealed"], ["cases.optimize"])
  "safety.positivity" -> (["representation.legacy-surface", "representation.legacy-environment"], ["representation.legacy-surface", "representation.legacy-environment", "fact.positivity"], ["safety.sealed"])
  "safety.coverage" -> (["representation.legacy-surface", "representation.legacy-environment"], ["representation.legacy-surface", "representation.legacy-environment", "fact.coverage"], ["safety.positivity"])
  "safety.termination" -> (["representation.legacy-surface", "representation.legacy-environment"], ["representation.legacy-surface", "representation.legacy-environment", "fact.termination"], ["safety.coverage"])
  "types.annotate" -> (["representation.legacy-surface", "representation.legacy-environment", "fact.termination"], ["representation.annotated-environment"], ["safety.termination"])
  "types.check" -> (["representation.annotated-environment"], ["representation.checked-environment", "capability.types-checked"], ["types.annotate"])
  "types.elaborate" -> (["representation.checked-environment", "capability.types-checked"], ["representation.legacy-stage-r"], ["types.check"])
  "stage-r.close" -> (["representation.legacy-stage-r"], ["representation.legacy-stage-r", "capability.stage-r-closed"], ["types.elaborate"])
  "dispatch.monomorphize" -> (["representation.legacy-stage-r", "capability.stage-r-closed"], ["representation.monomorphic-stage-r"], ["stage-r.close"])
  "dispatch.specialize" -> (["representation.monomorphic-stage-r"], ["representation.specialized-stage-r"], ["dispatch.monomorphize"])
  "target.plan" -> (["representation.legacy-stage-r"], ["representation.artifact-plan"], ["types.elaborate"])
  "clm.lower" -> (["representation.artifact-plan"], ["representation.runtime-core"], ["target.plan"])
  "effects.elaborate" -> (["representation.runtime-core"], ["representation.runtime-core"], ["clm.lower"])
  "clm.verify" -> (["representation.runtime-core"], ["representation.runtime-core", "capability.runtime-verified"], ["effects.elaborate"])
  "clm.optimize" -> (["representation.runtime-core", "capability.runtime-verified"], ["representation.runtime-core", "fact.optimization"], ["clm.verify"])
  "clm.eta-reduce" -> (["representation.runtime-core", "capability.runtime-verified"], ["representation.runtime-core"], ["clm.verify"])
  "clm.inline-small" -> (["representation.runtime-core", "capability.runtime-verified"], ["representation.runtime-core"], ["clm.verify"])
  "clm.constant-fold" -> (["representation.runtime-core", "capability.runtime-verified"], ["representation.runtime-core"], ["clm.verify"])
  "clm.known-constructor" -> (["representation.runtime-core", "capability.runtime-verified"], ["representation.runtime-core"], ["clm.verify"])
  "clm.dead-code-elim" -> (["representation.runtime-core", "capability.runtime-verified"], ["representation.runtime-core"], ["clm.verify"])
  "clm.verify-optimized" -> (["representation.runtime-core", "fact.optimization"], ["representation.runtime-core", "capability.runtime-optimized-verified"], ["clm.optimize"])
  "provider.freeze" -> (["representation.runtime-core", "capability.runtime-optimized-verified", "representation.legacy-stage-r"], ["representation.provider-plan", "capability.provider-frozen"], ["clm.verify-optimized", "types.elaborate"])
  "native.core.lower" -> (["representation.runtime-core", "representation.provider-plan", "capability.provider-frozen"], ["representation.native-core"], ["clm.verify-optimized", "provider.freeze"])
  "ownership.escape" -> (["representation.native-core"], ["representation.native-core", "fact.native-escape"], ["native.core.lower"])
  "ownership.borrow" -> (["representation.native-core", "fact.native-escape"], ["representation.native-core", "fact.native-borrow"], ["ownership.escape"])
  "ownership.insert" -> (["representation.native-core", "fact.native-borrow"], ["representation.native-core-owned"], ["ownership.borrow"])
  "ownership.verify" -> (["representation.native-core-owned"], ["representation.native-core-owned", "capability.ownership-verified"], ["ownership.insert"])
  "ownership.reuse" -> (["representation.native-core-owned", "capability.ownership-verified"], ["representation.native-core-owned"], ["ownership.verify"])
  "ownership.verify-reuse" -> (["representation.native-core-owned"], ["representation.native-core-owned", "capability.reuse-verified"], ["ownership.reuse"])
  "lir.lower" -> (["representation.native-core-owned", "capability.reuse-verified", "representation.provider-plan"], ["representation.lir"], ["ownership.verify-reuse", "provider.freeze"])
  "ownership.optimize-lir" -> (["representation.lir"], ["representation.lir"], ["lir.lower"])
  "ownership.materialize" -> (["representation.lir"], ["representation.physical-lir"], ["ownership.optimize-lir"])
  "llvm.emit" -> (["representation.physical-lir"], ["representation.llvm"], ["ownership.materialize"])
  "jit.module" -> (["representation.llvm"], ["artifact.jit-module"], ["llvm.emit"])
  "debug.llvm-map" -> (["representation.llvm"], ["representation.llvm"], ["llvm.emit"])
  "toolchain.clang" -> (["representation.llvm"], ["artifact.binary"], ["llvm.emit"])
  "jit.worker.start" -> (["external.host-request"], ["capability.worker"], [])
  "jit.execute" -> (["artifact.jit-module", "capability.worker"], ["query.execution"], ["jit.module", "jit.worker.start"])
  "laziness.demand" -> (["representation.runtime-core"], ["representation.lazy-runtime-core"], ["clm.verify-optimized"])
  "concurrency.lower" -> (["representation.lazy-runtime-core"], ["representation.concurrent-runtime-core"], ["laziness.demand"])
  "interop.resolve" -> (["external.foreign-metadata"], ["capability.interop"], [])
  _ -> ([],[],[])

lookupStage :: StageId -> Maybe StageDescriptor
lookupStage ident = findBy ((== ident) . stageId) allStages

lookupContract :: ContractId -> Maybe ContractDescriptor
lookupContract ident = findBy ((== ident) . contractId) allCompilerContracts

lookupPass :: PassId -> Maybe PassDescriptor
lookupPass ident = findBy ((== ident) . passId) allCompilerPasses

validateStageRegistry :: [String]
validateStageRegistry = validateCompilerRegistry allStages allCompilerContracts allCompilerPasses

validateCompilerRegistry
  :: [StageDescriptor]
  -> [ContractDescriptor]
  -> [PassDescriptor]
  -> [String]
validateCompilerRegistry stages contracts operations =
  duplicates "stage" (map (unStageId . stageId) stages)
    ++ duplicates "contract" (map (unContractId . contractId) contracts)
    ++ duplicates "pass" (map (unPassId . passId) operations)
    ++ duplicates "stage order" (map (show . stageOrder) stages)
    ++ [ "pass " ++ unPassId (passId p) ++ " references unknown stage "
           ++ unStageId (passStage p)
       | p <- operations, Map.notMember (passStage p) stageMap ]
    ++ [ "operation " ++ unPassId (passId operation)
           ++ " references unknown contract " ++ unContractId contract
       | operation <- operations
       , contract <- operationInputs operation ++ operationOutputs operation
       , Map.notMember contract contractMap ]
    ++ [ "operation " ++ unPassId (passId operation)
           ++ " references unknown predecessor " ++ unPassId predecessor
       | operation <- operations
       , predecessor <- operationPredecessors operation
       , Map.notMember predecessor operationMap ]
    ++ [ "operation moves backward across representation contracts: " ++ unPassId (passId operation)
       | operation <- operations
       , contractDepth (operationOutputs operation) < contractDepth (operationInputs operation)
          || any (\output -> output `notElem` operationInputs operation
                && contractDepth [output] < contractDepth (operationInputs operation))
              (operationOutputs operation) ]
    ++ [ "contract references an unknown owning stage: " ++ unContractId (contractId contract)
       | contract <- contracts, Map.notMember (contractStage contract) stageMap ]
    ++ [ "operation contract mismatch between " ++ unPassId predecessor
           ++ " and " ++ unPassId (passId operation)
       | operation <- operations
       , predecessor <- operationPredecessors operation
       , Just prior <- [Map.lookup predecessor operationMap]
       , null (operationOutputs prior `intersectContracts` operationInputs operation) ]
    ++ [ "operation input has no declared producer: " ++ unPassId (passId operation) ++ " / " ++ unContractId input
       | operation <- operations, input <- operationInputs operation
       , Just contract <- [Map.lookup input contractMap], contractKind contract/=ExternalContract
       , not (any (\prior -> input `elem` operationOutputs prior)
           [prior | predecessor <- operationPredecessors operation, Just prior <- [Map.lookup predecessor operationMap]]) ]
    ++ [ "operation dependency cycle includes " ++ unPassId ident
       | ident <- cycleMembers operationMap ]
    ++ [ "invalid stage id: " ++ unStageId (stageId descriptor)
       | descriptor <- stages, not (validIdentifier (unStageId (stageId descriptor))) ]
    ++ [ "invalid contract id: " ++ unContractId (contractId descriptor)
       | descriptor <- contracts
       , not (validIdentifier (unContractId (contractId descriptor))) ]
    ++ [ "invalid pass id: " ++ unPassId (passId descriptor)
       | descriptor <- operations, not (validIdentifier (unPassId (passId descriptor))) ]
    ++ [ "stage metadata is incomplete: " ++ unStageId (stageId descriptor)
       | descriptor <- stages
       , null (stageLabel descriptor) || null (stageOwner descriptor) ]
    ++ [ "contract metadata is incomplete: " ++ unContractId (contractId descriptor)
       | descriptor <- contracts
       , null (contractLabel descriptor) || null (contractOwner descriptor) ]
    ++ [ "pass metadata is incomplete: " ++ unPassId (passId descriptor)
       | descriptor <- operations
       , null (passLabel descriptor) || null (passOwner descriptor)
          || null (operationInputs descriptor) || null (operationOutputs descriptor) ]
    ++ [ "gate does not produce an opaque capability: " ++ unPassId (passId operation)
       | operation <- operations, operationKind operation == VerificationGateOperation
       , not (any ((== CapabilityContract) . contractKindOf) (operationOutputs operation)) ]
    ++ [ "query does not produce a query result: " ++ unPassId (passId operation)
       | operation <- operations, operationKind operation == CompilerQueryOperation
       , not (any ((== QueryResultContract) . contractKindOf) (operationOutputs operation)) ]
    ++ [ "implemented pass belongs to a planned stage: " ++ unPassId (passId descriptor)
       | descriptor <- operations, passStatus descriptor == StageImplemented
       , Just ownerStage <- [Map.lookup (passStage descriptor) stageMap]
       , stageStatus ownerStage == StagePlanned ]
  where
    stageMap = Map.fromList [(stageId stage, stage) | stage <- stages]
    contractMap = Map.fromList [(contractId contract, contract) | contract <- contracts]
    operationMap = Map.fromList [(passId operation, operation) | operation <- operations]
    contractDepth identifiers = maximum (0 :
      [ stageOrder stage | ident <- identifiers
      , Just contract <- [Map.lookup ident contractMap]
      , Just stage <- [Map.lookup (contractStage contract) stageMap] ])
    contractKindOf ident = maybe ExternalContract contractKind (Map.lookup ident contractMap)
    duplicates kind xs =
      [ "duplicate " ++ kind ++ " id: " ++ head g
      | g <- group (sort xs), length g > 1 ]
    validIdentifier [] = False
    validIdentifier value = isLower (head value)
      && all (\c -> isAlphaNum c || c == '-' || c == '.') value

intersectContracts :: [ContractId] -> [ContractId] -> [ContractId]
intersectContracts left right = [value | value <- left, value `elem` right]

cycleMembers :: Map.Map PassId PassDescriptor -> [PassId]
cycleMembers operations =
  [ ident
  | ident <- Map.keys operations
  , reachesCycle ident ident Set.empty
  ]
  where
    reachesCycle start current visited
      | Set.member current visited = current == start
      | otherwise = case Map.lookup current operations of
          Nothing -> False
          Just operation -> any
            (\predecessor -> predecessor == start
              || reachesCycle start predecessor (Set.insert current visited))
            (operationPredecessors operation)

findBy :: (a -> Bool) -> [a] -> Maybe a
findBy _ [] = Nothing
findBy f (x:xs) | f x = Just x
                | otherwise = findBy f xs
