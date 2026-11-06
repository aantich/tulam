{-# LANGUAGE RankNTypes, TypeSynonymInstances, FlexibleInstances, OverloadedStrings, DeriveGeneric #-}

-- State / IO monad where we are doing all our transformations etc
-- So, our parser needs to work in this monad as well

module State where

import qualified Data.HashTable.IO as H
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.State.Strict
import Control.Monad.Trans.Class (lift)

import Data.Text as L

import Data.Sequence as S
import qualified Data.Foldable as Foldable

import Surface
import qualified ElabMetadata as EM
import ElabMetadata (BinderInfo, BinderInfo(..), isSemanticRole)
import ElabCore (ElabLambda)
import EffectCore
import Data.HashMap.Strict as Map
import qualified Data.Set as Set
import qualified Data.List
-- import Core.Environment

import Util.IOLogger as Log
import Util.PrettyPrinting
import Logs as Logs
import Control.Monad (when, forM_)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.IO (hPutStrLn, stderr)
import GHC.Generics (Generic)
import Data.Hashable (Hashable)
import Data.Binary (Binary)
import qualified Data.Binary as Bin
import qualified Data.Text.Encoding as TE
import qualified Data.ByteString as BS
import Compiler.JITWorker (JITWorker)
import Compiler.Toolchain (ToolchainBundle)
import Compiler.SemanticType (SemanticTypeDescriptor, publicTypeDescriptor)
import Compiler.TargetProvider (MemoryProfile(..))
import Compiler.Source.Snapshot (ContentHash)
import Compiler.Source.Provider (SourceSession, newSourceSession)

type NameMap = HashMap Name
type LTProgram = [(Expr, SourceInfo)]

-- | Validation is deliberately separate from declaration. A checked law or
-- representation invariant starts unchecked; only later tooling may promote
-- it, and optimizers may consult only the statuses allowed by language policy.
data ValidationStatus
    = ValidationUnchecked
    | ValidationTested
    | ValidationTrusted
    | ValidationProved
    | ValidationCompilerFact
    deriving (Show, Eq, Ord, Generic)

instance Binary ValidationStatus

-- | Trusted laws are usable only when artifact/build policy opts in. Tested
-- laws remain valuable validation evidence, but never authorize rewrites.
data OptimizerLawPolicy
    = OptimizerSoundOnly
    | OptimizerAllowTrusted
    deriving (Show, Eq, Ord, Generic)

instance Binary OptimizerLawPolicy

data EvidenceOrigin
    = CanonicalEvidence
    | DerivedEvidence
    | TargetEvidence Name
    deriving (Show, Eq, Ord, Generic)

instance Binary EvidenceOrigin

-- | One structure instance as a first-class semantic declaration. Method
-- lambdas remain in the compatibility maps for now, but coherence is decided
-- from this declaration inventory rather than map insertion order.
data EvidenceDecl = EvidenceDecl
    { evidenceDeclId :: EM.SemanticId
    , evidenceStructure :: Name
    , evidenceTag :: Maybe Name
    , evidenceTypeArgs :: [Expr]
    , evidenceMethods :: [Name]
    , evidenceRequires :: [Expr]
    , evidenceOrigin :: EvidenceOrigin
    , evidenceSource :: SourceInfo
    } deriving (Show, Eq, Generic)

instance Binary EvidenceDecl

-- | Validation belongs to a law/evidence pair: one lawful instance does not
-- establish the same law for every other instance of the structure.
data LawValidation = LawValidation
    { lawValidationEvidenceId :: EM.SemanticId
    , lawValidationStatus :: ValidationStatus
    , lawValidationSource :: SourceInfo
    } deriving (Show, Eq, Generic)

instance Binary LawValidation

data LawDecl = LawDecl
    { lawDeclId :: EM.SemanticId
    , lawOwner :: Name
    , lawLambda :: Lambda
    , lawProposition :: Expr
    , lawStatus :: ValidationStatus
    , lawValidations :: [LawValidation]
    , lawSource :: SourceInfo
    } deriving (Show, Eq, Generic)

instance Binary LawDecl

data ReprEvidence = ReprEvidence
    { reprEvidenceId :: EM.SemanticId
    , reprUserType :: Name
    , reprStorageType :: Name
    , reprIsDefault :: Bool
    , reprToStorage :: Lambda
    , reprFromStorage :: Lambda
    , reprInvariant :: Maybe Expr
    , reprInvariantStatus :: ValidationStatus
    , reprSource :: SourceInfo
    } deriving (Show, Eq, Generic)

instance Binary ReprEvidence

data ReprDirection = ReprToStorage | ReprFromStorage
    deriving (Show, Eq, Ord)

-- Module environment: tracks module-level information
data ModuleEnv = ModuleEnv {
    moduleName     :: ModulePath,                         -- current module's path
    publicNames    :: Set.Set Name,                       -- public (default) names
    privateNames   :: Set.Set Name,                       -- private names
    moduleImports  :: [(ModulePath, ImportSpec, Maybe Name)], -- imports
    moduleExports  :: [(ModulePath, Maybe [Name])],       -- re-exports
    loadedModules  :: HashMap String ModuleEnv            -- loaded sub-modules
} deriving Show

instance Binary ModuleEnv where
    put menv = do
        Bin.put (moduleName menv)
        Bin.put (publicNames menv)
        Bin.put (privateNames menv)
        Bin.put (moduleImports menv)
        Bin.put (moduleExports menv)
        Bin.put (Map.toList (loadedModules menv))
    get = ModuleEnv <$> Bin.get <*> Bin.get <*> Bin.get <*> Bin.get <*> Bin.get
                    <*> (Map.fromList <$> Bin.get)

emptyModuleEnv :: ModuleEnv
emptyModuleEnv = ModuleEnv {
    moduleName    = [],
    publicNames   = Set.empty,
    privateNames  = Set.empty,
    moduleImports = [],
    moduleExports = [],
    loadedModules = Map.empty
}

-- | Get all names currently defined in the environment
allEnvNames :: Environment -> Set.Set Name
allEnvNames env = Set.unions
    [ Set.fromList (Map.keys (types env))
    , Set.fromList (Map.keys (semanticTypes env))
    , Set.fromList (Map.keys (constructors env))
    , Set.fromList (Map.keys (topLambdas env))
    , Set.fromList (Map.keys (topBindings env))
    , Set.fromList (Map.keys (instanceLambdas env))
    , Set.fromList (Map.keys (effectDecls env))
    , Set.fromList (Map.keys (effectHandlers env))
    , Set.fromList (Map.keys (effectOps env))
    , Set.fromList (Map.keys (classDecls env))
    ]

-- | Remove names from the environment (for visibility enforcement)
removeNames :: Set.Set Name -> Environment -> Environment
removeNames names env = env
    { types = Map.filterWithKey (\k _ -> not (Set.member k names)) (types env)
    , semanticTypes = Map.filterWithKey (\k _ -> not (Set.member k names))
        (semanticTypes env)
    , constructors = Map.filterWithKey (\k _ -> not (Set.member k names)) (constructors env)
    , topLambdas = Map.filterWithKey (\k _ -> not (Set.member k names)) (topLambdas env)
    , topBindings = Map.filterWithKey (\k _ -> not (Set.member k names)) (topBindings env)
    , topLambdaSchemeBinders = Map.filterWithKey
        (\k _ -> not (Set.member k names)) (topLambdaSchemeBinders env)
    , instanceLambdaSchemeBinders = Map.filterWithKey
        (\k _ -> not (instanceKeyMatches k names))
        (instanceLambdaSchemeBinders env)
    , constructorSchemeBinders = Map.filterWithKey
        (\k _ -> not (Set.member k names)) (constructorSchemeBinders env)
    , handlerSchemeBinders = Map.filterWithKey
        (\k _ -> not (Set.member k names)) (handlerSchemeBinders env)
    , conversionTransparent = Map.filterWithKey
        (\k _ -> not (Set.member k names) && not (instanceKeyMatches k names))
        (conversionTransparent env)
    , evidenceDecls = Map.filterWithKey
        (\k _ -> not (instanceKeyMatches k names)) (evidenceDecls env)
    , lawDecls = Map.filterWithKey (\k _ -> not (Set.member k names)) (lawDecls env)
    , effectDecls = Map.filterWithKey (\k _ -> not (Set.member k names)) (effectDecls env)
    , effectHandlers = Map.filterWithKey (\k _ -> not (Set.member k names)) (effectHandlers env)
    , effectOps = Map.filterWithKey (\k _ -> not (Set.member k names)) (effectOps env)
    , defaultHandlers = Map.filterWithKey
        (\effectName handlerName -> not (Set.member effectName names)
          && not (Set.member handlerName names))
        (defaultHandlers env)
    , classDecls = Map.filterWithKey (\k _ -> not (Set.member k names)) (classDecls env)
    }

-- | Slice environment to keep only the given names (inverse of removeNames).
-- Used for extracting a module's public environment for caching.
sliceEnvironment :: Set.Set Name -> Environment -> Environment
sliceEnvironment keepNames env = env
    { types = Map.filterWithKey (\k _ -> Set.member k keepNames) (types env)
    , semanticTypes = Map.mapMaybeWithKey
        (\k descriptor -> if Set.member k keepNames
          then publicTypeDescriptor descriptor else Nothing)
        (semanticTypes env)
    , constructors = Map.filterWithKey (\k _ -> Set.member k keepNames) (constructors env)
    , topLambdas = Map.filterWithKey (\k _ -> Set.member k keepNames) (topLambdas env)
    , topBindings = Map.filterWithKey (\k _ -> Set.member k keepNames) (topBindings env)
    -- Instance keys are "funcName\0type1\0..." — keep if function name part matches
    , instanceLambdas = Map.filterWithKey (\k _ -> instanceKeyMatches k keepNames) (instanceLambdas env)
    , topLambdasElab = Map.filterWithKey
        (\k _ -> Set.member k keepNames) (topLambdasElab env)
    , instanceLambdasElab = Map.filterWithKey
        (\k _ -> instanceKeyMatches k keepNames) (instanceLambdasElab env)
    , topLambdasR = Map.filterWithKey
        (\k _ -> Set.member k keepNames) (topLambdasR env)
    , instanceLambdasR = Map.filterWithKey
        (\k _ -> instanceKeyMatches k keepNames) (instanceLambdasR env)
    , topLambdaBinderInfo = Map.filterWithKey
        (\k _ -> Set.member k keepNames) (topLambdaBinderInfo env)
    , instanceLambdaBinderInfo = Map.filterWithKey
        (\k _ -> instanceKeyMatches k keepNames) (instanceLambdaBinderInfo env)
    , topLambdaSchemeBinders = Map.filterWithKey
        (\k _ -> Set.member k keepNames) (topLambdaSchemeBinders env)
    , instanceLambdaSchemeBinders = Map.filterWithKey
        (\k _ -> instanceKeyMatches k keepNames) (instanceLambdaSchemeBinders env)
    , constructorSchemeBinders = Map.filterWithKey
        (\k _ -> Set.member k keepNames) (constructorSchemeBinders env)
    , handlerSchemeBinders = Map.filterWithKey
        (\k _ -> Set.member k keepNames) (handlerSchemeBinders env)
    , conversionTransparent = Map.filterWithKey
        (\k _ -> Set.member k keepNames || instanceKeyMatches k keepNames)
        (conversionTransparent env)
    , evidenceDecls = Map.filterWithKey (\k _ -> instanceKeyMatches k keepNames) (evidenceDecls env)
    , lawDecls = Map.filterWithKey (\k _ -> Set.member k keepNames) (lawDecls env)
    -- These are keyed by type/class/effect name
    , structInheritance = Map.filterWithKey (\k _ -> Set.member k keepNames) (structInheritance env)
    , reprMap = Map.filterWithKey (\k _ -> Set.member k keepNames) (reprMap env)
    , effectDecls = Map.filterWithKey (\k _ -> Set.member k keepNames) (effectDecls env)
    , effectHandlers = Map.filterWithKey (\k _ -> Set.member k keepNames) (effectHandlers env)
    , effectOps = Map.filterWithKey (\k _ -> Set.member k keepNames) (effectOps env)
    , defaultHandlers = Map.filterWithKey (\k _ -> Set.member k keepNames) (defaultHandlers env)
    , classDecls = Map.filterWithKey (\k _ -> Set.member k keepNames) (classDecls env)
    , fixityTable = Map.filterWithKey
        (\k _ -> Set.member k keepNames) (fixityTable env)
    -- Target maps and imports need declaration-aware ownership metadata, so
    -- the module-cache caller replaces these fields after this generic slice.
    -- classTagCounter is a global monotonic value and remains intact.
    }

-- | Check if an instance key (e.g. "funcName\0TypeName") matches the keep set.
-- An instance is kept if the function name or any type in the key is in the set.
instanceKeyMatches :: Name -> Set.Set Name -> Bool
instanceKeyMatches key keepNames =
    let parts = splitOn0 key
    in Set.member key keepNames || Prelude.any (`Set.member` keepNames) parts
  where
    splitOn0 [] = [""]
    splitOn0 s  = let (w, rest) = Prelude.break (== '\0') s
                  in w : case rest of
                           [] -> []
                           (_:rs) -> splitOn0 rs

-- | Merge one environment into another (restore hidden names)
mergeEnvironment :: Environment -> Environment -> Environment
mergeEnvironment base overlay = Environment
    { types = Map.union (types overlay) (types base)
    , semanticTypes = Map.union (semanticTypes overlay) (semanticTypes base)
    , constructors = Map.union (constructors overlay) (constructors base)
    , topLambdas = Map.union (topLambdas overlay) (topLambdas base)
    , topBindings = Map.union (topBindings overlay) (topBindings base)
    , instanceLambdas = Map.union (instanceLambdas overlay) (instanceLambdas base)
    , topLambdasElab = Map.union (topLambdasElab overlay) (topLambdasElab base)
    , instanceLambdasElab = Map.union (instanceLambdasElab overlay) (instanceLambdasElab base)
    , topLambdasR = Map.union (topLambdasR overlay) (topLambdasR base)
    , instanceLambdasR = Map.union (instanceLambdasR overlay) (instanceLambdasR base)
    , topLambdaBinderInfo = Map.union (topLambdaBinderInfo overlay) (topLambdaBinderInfo base)
    , instanceLambdaBinderInfo = Map.union (instanceLambdaBinderInfo overlay) (instanceLambdaBinderInfo base)
    , topLambdaSchemeBinders = Map.union (topLambdaSchemeBinders overlay) (topLambdaSchemeBinders base)
    , instanceLambdaSchemeBinders = Map.union (instanceLambdaSchemeBinders overlay) (instanceLambdaSchemeBinders base)
    , constructorSchemeBinders = Map.union (constructorSchemeBinders overlay) (constructorSchemeBinders base)
    , handlerSchemeBinders = Map.union (handlerSchemeBinders overlay) (handlerSchemeBinders base)
    , conversionTransparent = Map.union (conversionTransparent overlay) (conversionTransparent base)
    , evidenceDecls = Map.unionWith (uniqueOn evidenceDeclId) (evidenceDecls overlay) (evidenceDecls base)
    , lawDecls = Map.unionWith (uniqueOn lawDeclId) (lawDecls overlay) (lawDecls base)
    , structInheritance = Map.union (structInheritance overlay) (structInheritance base)
    , reprMap = Map.unionWith (uniqueOn reprEvidenceId) (reprMap overlay) (reprMap base)
    , effectDecls = Map.union (effectDecls overlay) (effectDecls base)
    , effectHandlers = Map.union (effectHandlers overlay) (effectHandlers base)
    , effectOps = Map.unionWith (\left right -> Data.List.nub (left ++ right))
        (effectOps overlay) (effectOps base)
    , defaultHandlers = Map.union (defaultHandlers overlay) (defaultHandlers base)
    , classDecls = Map.union (classDecls overlay) (classDecls base)
    , classTagCounter = max (classTagCounter overlay) (classTagCounter base)
    , targetImports = targetImports overlay ++ targetImports base
    , fixityTable = Map.union (fixityTable overlay) (fixityTable base)
    , targetInstances = Map.unionWith Map.union (targetInstances overlay) (targetInstances base)
    , targetHandlers = Map.unionWith Map.union (targetHandlers overlay) (targetHandlers base)
    , targetExterns = Map.unionWith Map.union (targetExterns overlay) (targetExterns base)
    }

-- Class metadata for OOP class declarations
data ClassMeta = ClassMeta {
    cmParent        :: Maybe Name,             -- parent class name
    cmAllFields     :: [Var],                  -- ALL fields: inherited then own
    cmOwnFields     :: [Var],                  -- this class's new fields only
    cmMethods       :: NameMap Lambda,          -- ALL methods (inherited + overridden + new)
    cmStaticMethods :: NameMap Lambda,          -- static methods
    cmFieldIndices  :: NameMap Int,             -- field name -> positional index
    cmModifier      :: ClassModifier,           -- Normal | Abstract | Sealed
    cmChildren      :: [Name],                  -- direct subclass names (for sealed checking)
    cmImplements    :: [Name],                  -- algebra names
    cmSuperArgs     :: [Expr],                  -- super constructor argument expressions
    cmExtern        :: Maybe Name,              -- target name if extern, Nothing if tulam-native
    cmTag           :: Int,                      -- unique class tag for ConsTag
    cmSourceFile    :: String                    -- file where class was declared
} deriving (Show, Eq, Generic)

-- structure keeping our current environment
data EffectDeclInfo = EffectDeclInfo
  { effectParameters :: [Var]
  , effectRequirements :: [Expr]
  , effectOperations :: [Lambda]
  , effectResumptionMode :: ResumptionMode
  } deriving (Show, Generic)

instance Binary EffectDeclInfo

data HandlerDeclInfo = HandlerDeclInfo
  { handlerEffectType :: Expr
  , handlerIsDefault :: Bool
  , handlerParameters :: [Var]
  , handlerMembers :: [Expr]
  } deriving (Show, Generic)

instance Binary HandlerDeclInfo

-- | One declaration-owned binder in a checked type scheme. Tulam's
-- unified Expr representation contains both terms and types, so use-site
-- instantiation must be driven by these checked binders rather than by an
-- identifier spelling heuristic.
data SchemeBinderOrigin = SchemeExplicit | SchemeInferred
  deriving (Show, Eq, Generic)

instance Binary SchemeBinderOrigin

data SchemeBinder = SchemeBinder
  { schemeBinderName :: Name
  , schemeBinderDomain :: Expr
  , schemeBinderOrigin :: SchemeBinderOrigin
  } deriving (Show, Eq, Generic)

instance Binary SchemeBinder

data Environment = Environment {
    -- Canonical source declarations keyed by their public/compiler name.
    types        :: NameMap Expr,
    -- Checked target-neutral descriptors shared by derivation, reflection,
    -- interfaces, and runtime-metadata planning.
    semanticTypes :: NameMap SemanticTypeDescriptor,
    constructors :: NameMap (Lambda, Int),
    -- constructors are stored with their number inside the sum type
    topLambdas   :: NameMap Lambda,
    topBindings  :: NameMap Var,
    -- instance-specialized functions: key is "funcName\0typeName"
    instanceLambdas :: NameMap Lambda,
    -- Elaborated views of topLambdas/instanceLambdas.
    -- Invariant: same logical lambdas as raw maps, but body/params/ret may contain
    -- Typed wrappers from TC elaboration and type elaboration passes.
    -- Consumers that want type evidence (Monomorphize, Specialize) use these;
    -- syntax-preserving front-end work and private type normalization use raw maps.
    topLambdasElab      :: NameMap Lambda,
    instanceLambdasElab :: NameMap Lambda,
    -- Stage-R elaborated semantic lambdas (uniform across universes; transitional alongside Surface elaboration)
    topLambdasR         :: NameMap ElabLambda,
    instanceLambdasR    :: NameMap ElabLambda,
    -- Binder-level metadata for authoritative elaborated lambdas.
    -- Produced by TypeCheck and preserved by compatibility elaboration.
    topLambdaBinderInfo      :: NameMap [BinderInfo],
    instanceLambdaBinderInfo :: NameMap [BinderInfo],
    -- Quantifiers owned by declaration type schemes.  Bodies remain the
    -- authoritative Lambda/handler signatures, avoiding a second stale copy
    -- of each type while making the forall boundary explicit.
    topLambdaSchemeBinders      :: NameMap [SchemeBinder],
    instanceLambdaSchemeBinders :: NameMap [SchemeBinder],
    constructorSchemeBinders    :: NameMap [SchemeBinder],
    handlerSchemeBinders        :: NameMap [SchemeBinder],
    -- Declarations admitted for unfolding by definitional conversion.
    -- Keys are ordinary lambda names or canonical instance keys.
    conversionTransparent :: NameMap Bool,
    -- Canonical evidence declarations, keyed by structure/type/tag head.
    -- Lists preserve conflicts so coherence diagnostics never depend on map
    -- overwrite order.
    evidenceDecls :: NameMap [EvidenceDecl],
    -- Laws are declarations with validation status, not fabricated proofs.
    lawDecls :: NameMap [LawDecl],
    -- structure inheritance: maps child structure name to list of (parent name, optional tag)
    structInheritance :: NameMap [(Name, Maybe Name)],
    -- representation evidence by semantic user type
    reprMap :: NameMap [ReprEvidence],
    -- Canonical effect declarations and handler contracts.
    effectDecls :: NameMap EffectDeclInfo,
    effectHandlers :: NameMap HandlerDeclInfo,
    -- Reverse map retains every owner. Same-name operations never overwrite
    -- one another; source resolution must choose one stable identity.
    effectOps :: NameMap [EffectOperationId],
    -- Default handler for each effect: effect name -> handler name
    defaultHandlers :: NameMap Name,
    -- Class hierarchy
    classDecls :: NameMap ClassMeta,
    classTagCounter :: !Int,
    -- Target imports for extern class metadata resolution (codegen-time)
    targetImports :: [(ModulePath, Name)],
    -- Operator fixity table: op name -> (assoc, precedence)
    fixityTable :: NameMap OperatorFixity,
    -- Target-qualified instance lambdas: target name -> (instance key -> Lambda)
    -- Instance keys use same "funcName\0typeName" format as instanceLambdas
    targetInstances :: HashMap Name (NameMap Lambda),
    -- Target-qualified effect handlers: target name -> (handler name -> (effectName, params, impls))
    targetHandlers :: HashMap Name (NameMap (Name, [Var], [Expr])),
    -- Target-qualified extern function declarations: target name -> (func name -> (params, retType, spec))
    -- spec: Nothing = C runtime call, Just ("inline", "add") = inline instruction, Just ("llvm", "llvm.sqrt.f64") = LLVM intrinsic
    targetExterns :: HashMap Name (NameMap ([Var], Expr, Maybe (Name, String)))
} deriving (Show, Generic)

-- Binary helpers for HashMap (not provided by binary package)
putHashMap :: (Binary k, Binary v) => HashMap k v -> Bin.Put
putHashMap m = Bin.put (Map.toList m)

getHashMap :: (Binary k, Binary v, Eq k, Hashable k) => Bin.Get (HashMap k v)
getHashMap = Map.fromList <$> Bin.get

-- Nested HashMap serialization: HashMap k (HashMap k2 v)
putNestedHashMap :: (Binary k, Binary k2, Binary v) => HashMap k (HashMap k2 v) -> Bin.Put
putNestedHashMap m = Bin.put [(k, Map.toList inner) | (k, inner) <- Map.toList m]

getNestedHashMap :: (Binary k, Binary k2, Binary v, Eq k, Hashable k, Eq k2, Hashable k2) => Bin.Get (HashMap k (HashMap k2 v))
getNestedHashMap = Map.fromList . Prelude.map (\(k, kvs) -> (k, Map.fromList kvs)) <$> Bin.get

-- We need Hashable for HashMap keys (String/Name) — already available via unordered-containers

instance Binary ClassMeta where
    put cm = do
        Bin.put (cmParent cm)
        Bin.put (cmAllFields cm)
        Bin.put (cmOwnFields cm)
        putHashMap (cmMethods cm)
        putHashMap (cmStaticMethods cm)
        putHashMap (cmFieldIndices cm)
        Bin.put (cmModifier cm)
        Bin.put (cmChildren cm)
        Bin.put (cmImplements cm)
        Bin.put (cmSuperArgs cm)
        Bin.put (cmExtern cm)
        Bin.put (cmTag cm)
        Bin.put (cmSourceFile cm)
    get = ClassMeta <$> Bin.get <*> Bin.get <*> Bin.get
                    <*> getHashMap <*> getHashMap <*> getHashMap
                    <*> Bin.get <*> Bin.get <*> Bin.get
                    <*> Bin.get <*> Bin.get <*> Bin.get <*> Bin.get

instance Binary Environment where
    put env = do
        putHashMap (types env)
        putHashMap (semanticTypes env)
        putHashMap (constructors env)
        putHashMap (topLambdas env)
        putHashMap (topBindings env)
        putHashMap (instanceLambdas env)
        putHashMap (topLambdasElab env)
        putHashMap (instanceLambdasElab env)
        putHashMap (topLambdasR env)
        putHashMap (instanceLambdasR env)
        putHashMap (topLambdaBinderInfo env)
        putHashMap (instanceLambdaBinderInfo env)
        putHashMap (topLambdaSchemeBinders env)
        putHashMap (instanceLambdaSchemeBinders env)
        putHashMap (constructorSchemeBinders env)
        putHashMap (handlerSchemeBinders env)
        putHashMap (conversionTransparent env)
        putHashMap (evidenceDecls env)
        putHashMap (lawDecls env)
        putHashMap (structInheritance env)
        putHashMap (reprMap env)
        putHashMap (effectDecls env)
        putHashMap (effectHandlers env)
        putHashMap (effectOps env)
        putHashMap (defaultHandlers env)
        putHashMap (classDecls env)
        Bin.put (classTagCounter env)
        Bin.put (targetImports env)
        putHashMap (fixityTable env)
        putNestedHashMap (targetInstances env)
        putNestedHashMap (targetHandlers env)
        putNestedHashMap (targetExterns env)
    get = Environment <$> getHashMap <*> getHashMap <*> getHashMap <*> getHashMap <*> getHashMap
                      <*> getHashMap <*> getHashMap <*> getHashMap <*> getHashMap <*> getHashMap
                      <*> getHashMap <*> getHashMap
                      <*> getHashMap <*> getHashMap <*> getHashMap <*> getHashMap
                      <*> getHashMap <*> getHashMap
                      <*> getHashMap <*> getHashMap <*> getHashMap <*> getHashMap
                      <*> getHashMap <*> getHashMap <*> getHashMap <*> getHashMap
                      <*> Bin.get <*> Bin.get <*> getHashMap
                      <*> getNestedHashMap <*> getNestedHashMap <*> getNestedHashMap

initialEnvironment = Environment {
    types       = Map.empty,
    semanticTypes = Map.empty,
    constructors = Map.empty,
    topLambdas  = Map.empty,
    topBindings = Map.empty,
    instanceLambdas = Map.empty,
    topLambdasElab = Map.empty,
    instanceLambdasElab = Map.empty,
    topLambdasR = Map.empty,
    instanceLambdasR = Map.empty,
    topLambdaBinderInfo = Map.empty,
    instanceLambdaBinderInfo = Map.empty,
    topLambdaSchemeBinders = Map.empty,
    instanceLambdaSchemeBinders = Map.empty,
    constructorSchemeBinders = Map.empty,
    handlerSchemeBinders = Map.empty,
    conversionTransparent = Map.empty,
    evidenceDecls = Map.empty,
    lawDecls = Map.empty,
    structInheritance = Map.empty,
    reprMap = Map.empty,
    effectDecls = Map.empty,
    effectHandlers = Map.empty,
    effectOps = Map.empty,
    defaultHandlers = Map.empty,
    classDecls = Map.empty,
    classTagCounter = 1000,
    targetImports = [],
    fixityTable = defaultFixities,
    targetInstances = Map.empty,
    targetHandlers = Map.empty,
    targetExterns = Map.empty
}


-- Default operator fixities (matching standard math/logic conventions)
defaultFixities :: HashMap Name OperatorFixity
defaultFixities = Map.fromList
    [ ("*",  OperatorFixity AssocLeft  7), ("/",  OperatorFixity AssocLeft  7)
    , ("*#", OperatorFixity AssocLeft  7), ("/#", OperatorFixity AssocLeft  7)
    , ("+",  OperatorFixity AssocLeft  6), ("-",  OperatorFixity AssocLeft  6)
    , ("+#", OperatorFixity AssocLeft  6), ("-#", OperatorFixity AssocLeft  6)
    , ("++", OperatorFixity AssocRight 5)
    , ("==", OperatorFixity AssocNone  4), ("!=", OperatorFixity AssocNone  4)
    , ("<",  OperatorFixity AssocNone  4), (">",  OperatorFixity AssocNone  4)
    , ("<=", OperatorFixity AssocNone  4), (">=", OperatorFixity AssocNone  4)
    , (".&.", OperatorFixity AssocRight 3), ("/\\", OperatorFixity AssocRight 3)
    , (".|.", OperatorFixity AssocRight 2), ("\\/", OperatorFixity AssocRight 2)
    ]

-- Look up fixity for an operator. Unknown operators default to infixl 9.
lookupFixity :: Name -> Environment -> OperatorFixity
lookupFixity op env = case Map.lookup op (fixityTable env) of
    Just fix -> fix
    Nothing  -> OperatorFixity AssocLeft 9

-- Add/update fixity for an operator
addFixity :: Name -> OperatorFixity -> Environment -> Environment
addFixity op fix env = env { fixityTable = Map.insert op fix (fixityTable env) }

-- scary, building a stack - stacking IO inside logger monad
-- type IntState = StateT InterpreterState IO
type IntState = StateT InterpreterState LambdaLoggerMonad

-- function to run IntState monad on top of Logger state monad
runIntState act s = fmap fst (runIntStateResult act s)

-- | Run a compiler/shell action and retain its final state. Batch
-- drivers use this to derive a process exit status independently of rendering.
runIntStateResult act s = evalStateT (runStateT act s) initLogState
--type HashTable k v = H.BasicHashTable k v
--type ExpressionTable = HashTable Name Expr

data InterpreterState = InterpreterState {
    currentFlags :: CurrentFlags,
    -- this is being filled by the parser as we go, so last line in the file will be first here!
    parsedModule :: LTProgram,
    currentSource :: Text,
    currentSourceFile :: FilePath,
    currentEnvironment :: Environment,
    currentModuleEnv :: ModuleEnv,
    libSearchPaths :: [FilePath],
    -- | Source text per loaded file, for error display
    loadedSources :: HashMap FilePath Text,
    -- | Source hashes per module, for dependency hash tracking in cache
    moduleSourceHashes :: HashMap String ContentHash,
    -- Type checker error count (per-module, reset before each typecheck pass)
    tcErrorCount   :: !Int,
    -- Two-phase compilation: per-module saved state after Phase 1
    -- Keyed by module file path. Stores (parsedExprs, moduleNames,
    -- prevLoadedMods) for Phase 2 retrieval. moduleNames is captured directly
    -- after that module's Phase 1 so later modules cannot leak into its cache.
    moduleParsedExprs :: HashMap String ([(Expr, SourceInfo)], Set.Set Name, HashMap String ModuleEnv),
    -- Modules whose type checking was deferred because imports weren't loaded yet.
    -- Each entry: (filePath, parsedExprs, list of required module keys not yet loaded)
    deferredTCModules :: [(String, [(Expr, SourceInfo)], [String])],
    -- Set after any strict front-end failure. Backends must refuse to compile
    -- because phase 1 may already have populated declarations from that module.
    compilationBlocked :: Maybe String
    , diagnosticBuffer :: [Diagnostic] -- batch SARIF aggregation, in emission order
    , replWorker :: Maybe JITWorker
    , inputSourceSession :: Maybe SourceSession
    , replToolchainBundle :: Maybe ToolchainBundle
    , replSubmissionCount :: !Int
    , replArtifactDirectory :: Maybe FilePath
    , replLoadedFiles :: [FilePath]
    , replCompilerRoot :: Maybe FilePath
    , replNoStdlib :: Bool
    , replProjectModules :: [(String, FilePath)]
    , replProjectSourceRoots :: [FilePath]
    , replProjectLabel :: Maybe String
}

instance Show InterpreterState where
    show st = "InterpreterState { currentFlags = " ++ show (currentFlags st)
        ++ ", parsedModule = " ++ show (Prelude.length (parsedModule st)) ++ " items"
        ++ " }"

emptyIntState = InterpreterState {
    currentFlags = defaultFlags,
    parsedModule = [],
    currentSource = "",
    currentSourceFile = "",
    currentEnvironment = initialEnvironment,
    currentModuleEnv = emptyModuleEnv,
    libSearchPaths = ["lib/"],
    loadedSources = Map.empty,
    moduleSourceHashes = Map.empty,
    tcErrorCount = 0,
    moduleParsedExprs = Map.empty,
    deferredTCModules = [],
    compilationBlocked = Nothing,
    diagnosticBuffer = [],
    replWorker = Nothing,
    inputSourceSession = Nothing,
    replToolchainBundle = Nothing,
    replSubmissionCount = 0,
    replArtifactDirectory = Nothing,
    replLoadedFiles = [],
    replCompilerRoot = Nothing,
    replNoStdlib = False,
    replProjectModules = [],
    replProjectSourceRoots = [],
    replProjectLabel = Nothing
}

-- | Per-pass optimization flags
data OptFlags = OptFlags {
    optimizeEnabled   :: Bool  -- master toggle
  , optEtaReduce      :: Bool
  , optConstantFold   :: Bool
  , optKnownConstructor :: Bool
  , optDeadCodeElim   :: Bool
  , optInlineSmall    :: Bool  -- Phase 2
} deriving Show

defaultOptFlags :: OptFlags
defaultOptFlags = OptFlags True True True True True True

-- | Whether a backend may contract a floating multiply followed by an add.
-- This is intentionally narrower than a general fast-math switch: neither
-- mode permits reassociation or relaxed NaN/infinity behavior.
data FPContractMode
    = FPContractOff
    | FPContractFast
    deriving (Show, Eq)

fpContractModeName :: FPContractMode -> String
fpContractModeName FPContractOff = "off"
fpContractModeName FPContractFast = "fast"

parseFPContractMode :: String -> Maybe FPContractMode
parseFPContractMode "off" = Just FPContractOff
parseFPContractMode "fast" = Just FPContractFast
parseFPContractMode _ = Nothing

defaultFlags :: CurrentFlags
defaultFlags = CurrentFlags
    { strict = False
    , pretty = True
    , tracing = False
    , strictTypes = True
    , verbosity = Normal
    , showErrors = True
    , showWarnings = True
    , optSettings = defaultOptFlags
    , safePositivity = PolicyError     -- T1.2: structural safety errors halt by default
    , safeTermination = PolicyWarn     -- T1.2: termination checker is a Nat-descent heuristic, not strong enough to be fatal yet
    , safeCoverage = PolicyError       -- T1.2: non-exhaustive patterns halt by default
    , safePurity = PolicyWarn          -- effect purity stays a warning until inference is tighter
    , safeOrphan = PolicyOff           -- T2.10: orphan-instance check opt-in; enable via :s safety orphan warn
    , failOnResidualDispatch = True    -- T1.4: unresolved monomorphization is fatal by default
    -- T1.3: unresolved type metas at TC exit are fatal by default.
    -- Top-level Hindley-Milner generalization (in generalizeEnvironmentMetas)
    -- renames free metas to rigid type variables, so legitimate polymorphic
    -- functions pass cleanly. A residual "?tN" here now indicates a real
    -- inference bug. Escape hatch: `:s allow-unresolved-metas on`.
    , allowUnresolvedMetas = False
    , monomorphLevel = MonoFull  -- full monomorphization by default (all instance dispatch resolved)
    , specLevel = SpecFull      -- full specialization by default for compiled targets
    , debugTrace = False
    , diagnosticDetail = DetailNormal
    , messageFormat = FormatHuman
    , colorMode = ColorAuto
    , diagnosticColorEnabled = True
    , remarkLevel = RemarksOff
    , maxErrors = 100
    , aggregateSARIF = False
    , fpContractMode = FPContractOff
    , memoryProfileMode = MemoryBalanced
    }

-- | Compiler output verbosity levels (ordered: Silent < Errors < ... < Verbose)
data Verbosity = Silent    -- ^ No output (for tests)
               | Errors    -- ^ Only errors
               | Warnings  -- ^ Errors + warnings
               | Normal    -- ^ Errors + warnings + progress (default)
               | Verbose   -- ^ All above + per-pass timing
               | Trace     -- ^ Structured pass/event trace (bounded compiler telemetry)
               deriving (Show, Eq, Ord)

-- | How a safety-pass failure (positivity, termination, coverage, purity) is
-- reported. Default for the structural passes is 'PolicyError' so unsound
-- programs don't compile silently.
data SafetyPolicy
    = PolicyError  -- ^ failure halts compilation
    | PolicyWarn   -- ^ failure logged as warning, compilation proceeds
    | PolicyOff    -- ^ check skipped entirely
    deriving (Show, Eq)

-- | How aggressively to monomorphize instance dispatch.
data MonomorphLevel
    = MonoNone        -- ^ Reserved for a future dynamic-dispatch provider
    | MonoTargetOnly  -- ^ Only resolve target instances (e.g. target "native" externs)
    | MonoFull        -- ^ Also resolve instanceLambdas (required by native)
    deriving (Show, Eq)

-- | How aggressively to specialize generic instance functions.
-- Runs after monomorphization. Controls whether generic instance bodies
-- (e.g., show\0List with inner show(head) where head:a) get cloned and
-- specialized for concrete type arguments at each call site.
data SpecLevel
    = SpecNone        -- ^ No specialization (dynamic dispatch for generic instances)
    | SpecFull        -- ^ Full specialization: recursive fixed-point cloning
    -- Future: SpecSmart — selective specialization based on call frequency/code size
    deriving (Show, Eq)

data CurrentFlags = CurrentFlags {
    strict    :: Bool -- true if strict, false if lazy
  , pretty    :: Bool -- pretty print or raw output
  , tracing   :: Bool -- whether to trace execution steps
  , strictTypes :: Bool -- true if type errors are fatal, false for warnings
  , verbosity :: Verbosity -- compiler output verbosity level
  , showErrors   :: Bool -- independently toggle error display
  , showWarnings :: Bool -- independently toggle warning display
  , optSettings :: OptFlags -- optimization pass settings
  , safePositivity    :: SafetyPolicy -- severity of positivity failures (replaces old checkPositivity Bool)
  , safeTermination   :: SafetyPolicy -- severity of termination failures
  , safeCoverage      :: SafetyPolicy -- severity of coverage failures
  , safePurity        :: SafetyPolicy -- severity of purity failures
  , safeOrphan        :: SafetyPolicy -- T2.10: orphan instance check (module must declare structure or head type)
  , failOnResidualDispatch :: Bool -- fail pipeline if monomorphization leaves unresolved dispatch
  , allowUnresolvedMetas   :: Bool -- allow Meta n to escape type checker (default False)
  , monomorphLevel :: MonomorphLevel -- how aggressively to monomorphize
  , specLevel :: SpecLevel -- how aggressively to specialize generic instances
  , debugTrace :: Bool -- emit debug trace output (monomorphizer, instance resolution, etc.)
  , diagnosticDetail :: DiagnosticDetail -- independent diagnostic expansion
  , messageFormat :: MessageFormat -- human, short, JSON Lines, or SARIF result stream
  , colorMode :: ColorMode -- requested terminal color policy
  , diagnosticColorEnabled :: Bool -- resolved color policy for this session
  , remarkLevel :: RemarkLevel -- optimization and missed-optimization feedback
  , maxErrors :: Int -- maximum errors rendered per flush (0 means unlimited)
  , aggregateSARIF :: Bool -- defer SARIF records for one valid batch document
  , fpContractMode :: FPContractMode -- implicit floating multiply-add contraction policy
  , memoryProfileMode :: MemoryProfile -- target-neutral reclamation policy
} deriving Show

-- Safety limits for evaluation
maxEvalIterations :: Int
maxEvalIterations = 10000

maxEvalDepth :: Int
maxEvalDepth = 1000

initializeInterpreter :: IO InterpreterState
initializeInterpreter = do
  session <- newSourceSession
  return $ InterpreterState {
    currentFlags = defaultFlags,
    parsedModule = [],
    currentSource = "",
    currentSourceFile = "",
    currentEnvironment = initialEnvironment,
    currentModuleEnv = emptyModuleEnv,
    libSearchPaths = ["lib/"],
    loadedSources = Map.empty,
    moduleSourceHashes = Map.empty,
    tcErrorCount = 0,
    moduleParsedExprs = Map.empty,
    deferredTCModules = [],
    compilationBlocked = Nothing,
    diagnosticBuffer = [],
    replWorker = Nothing,
    inputSourceSession = Just session,
    replToolchainBundle = Nothing,
    replSubmissionCount = 0,
    replArtifactDirectory = Nothing,
    replLoadedFiles = [],
    replCompilerRoot = Nothing,
    replNoStdlib = False,
    replProjectModules = [],
    replProjectSourceRoots = [],
    replProjectLabel = Nothing
}

-- | Apply a pure lambda transformation to both topLambdas and instanceLambdas.
transformLambdaMaps :: (Lambda -> Lambda) -> Environment -> Environment
transformLambdaMaps f env = env
    { topLambdas = Map.map f (topLambdas env)
    , instanceLambdas = Map.map f (instanceLambdas env)
    }

-- | Preferred helper for raw-lambda rewrites. In incremental compiler clients,
-- most declarations have already crossed the checked Stage-R boundary. Keep
-- those representations when the rewrite is idempotent and invalidate only
-- keys whose raw declaration actually changed.
transformRawLambdaMaps :: (Lambda -> Lambda) -> Environment -> Environment
transformRawLambdaMaps f env = env
    { topLambdas = topLambdas'
    , instanceLambdas = instanceLambdas'
    , topLambdasElab = keepUnchanged changedTop (topLambdasElab env)
    , instanceLambdasElab = keepUnchanged changedInstances
        (instanceLambdasElab env)
    , topLambdasR = keepUnchanged changedTop (topLambdasR env)
    , instanceLambdasR = keepUnchanged changedInstances
        (instanceLambdasR env)
    , topLambdaBinderInfo = keepUnchanged changedTop
        (topLambdaBinderInfo env)
    , instanceLambdaBinderInfo = keepUnchanged changedInstances
        (instanceLambdaBinderInfo env)
    }
  where
    topLambdas' = Map.map f (topLambdas env)
    instanceLambdas' = Map.map f (instanceLambdas env)
    changedTop = changedKeys (topLambdas env) topLambdas'
    changedInstances = changedKeys (instanceLambdas env) instanceLambdas'
    changedKeys old new = Set.fromList
      [ key
      | (key, lambda) <- Map.toList new
      , Map.lookup key old /= Just lambda
      ]
    keepUnchanged changed = Map.filterWithKey
      (\key _ -> not (Set.member key changed))

-- | Lambda representation tag: raw Surface vs elaborated (with Typed wrappers).
data LambdaRep = RawLambdaRep | ElabLambdaRep
    deriving (Eq, Show)

-- | Lookup a top-level lambda by representation.
-- ElabLambdaRep falls back to raw if no elaborated version exists.
lookupLambdaRep :: LambdaRep -> Name -> Environment -> Maybe Lambda
lookupLambdaRep RawLambdaRep n env = Map.lookup n (topLambdas env)
lookupLambdaRep ElabLambdaRep n env =
    case Map.lookup n (topLambdasElab env) of
        Just lam -> Just lam
        Nothing  -> Map.lookup n (topLambdas env)

-- | Lookup an instance lambda by representation.
-- ElabLambdaRep falls back to raw if no elaborated version exists.
lookupInstanceLambdaByKeyRep :: LambdaRep -> Name -> Environment -> Maybe Lambda
lookupInstanceLambdaByKeyRep RawLambdaRep key env = Map.lookup key (instanceLambdas env)
lookupInstanceLambdaByKeyRep ElabLambdaRep key env =
    case Map.lookup key (instanceLambdasElab env) of
        Just lam -> Just lam
        Nothing  -> Map.lookup key (instanceLambdas env)

-- | Get all top-level lambdas for a given representation.
-- ElabLambdaRep returns elaborated where available, raw as fallback.
topLambdasByRep :: LambdaRep -> Environment -> NameMap Lambda
topLambdasByRep RawLambdaRep env = topLambdas env
topLambdasByRep ElabLambdaRep env =
    Map.union (topLambdasElab env) (topLambdas env)

-- | Get all instance lambdas for a given representation.
-- ElabLambdaRep returns elaborated where available, raw as fallback.
instanceLambdasByRep :: LambdaRep -> Environment -> NameMap Lambda
instanceLambdasByRep RawLambdaRep env = instanceLambdas env
instanceLambdasByRep ElabLambdaRep env =
    Map.union (instanceLambdasElab env) (instanceLambdas env)

-- | Clear all elaborated lambda caches.
-- Use after raw-mutating passes to prevent stale elaboration data.
clearElaboratedLambdas :: Environment -> Environment
clearElaboratedLambdas env = env
    { topLambdasElab = Map.empty
    , instanceLambdasElab = Map.empty
    , topLambdasR = Map.empty
    , instanceLambdasR = Map.empty
    , topLambdaBinderInfo = Map.empty
    , instanceLambdaBinderInfo = Map.empty
    }

-- | Store an elaborated lambda, routing to the correct elab map based on
-- whether the name exists in topLambdas or instanceLambdas.
storeElaboratedLambda :: Name -> Lambda -> Environment -> Environment
storeElaboratedLambda n lam env
    | Map.member n (topLambdas env) =
        env { topLambdasElab = Map.insert n lam (topLambdasElab env) }
    | Map.member n (instanceLambdas env) =
        env { instanceLambdasElab = Map.insert n lam (instanceLambdasElab env) }
    | otherwise = env

storeElaboratedBinderInfo :: Name -> [BinderInfo] -> Environment -> Environment
storeElaboratedBinderInfo n infos env
    | Map.member n (topLambdas env) =
        env { topLambdaBinderInfo = Map.insert n infos (topLambdaBinderInfo env) }
    | Map.member n (instanceLambdas env) =
        env { instanceLambdaBinderInfo = Map.insert n infos (instanceLambdaBinderInfo env) }
    | otherwise = env

storeTopLambdaSchemeBinders :: Name -> [SchemeBinder] -> Environment -> Environment
storeTopLambdaSchemeBinders n binders env = env
    { topLambdaSchemeBinders = Map.insert n binders
        (topLambdaSchemeBinders env) }

storeInstanceLambdaSchemeBinders :: Name -> [SchemeBinder] -> Environment -> Environment
storeInstanceLambdaSchemeBinders n binders env = env
    { instanceLambdaSchemeBinders = Map.insert n binders
        (instanceLambdaSchemeBinders env) }

storeConstructorSchemeBinders :: Name -> [SchemeBinder] -> Environment -> Environment
storeConstructorSchemeBinders n binders env = env
    { constructorSchemeBinders = Map.insert n binders
        (constructorSchemeBinders env) }

storeHandlerSchemeBinders :: Name -> [SchemeBinder] -> Environment -> Environment
storeHandlerSchemeBinders n binders env = env
    { handlerSchemeBinders = Map.insert n binders
        (handlerSchemeBinders env) }

-- | Replace compiler-inferred quantifiers while retaining declaration-owned
-- explicit binders.  The namespace follows the same routing as elaborated
-- lambdas, so top-level and instance schemes cannot overwrite one another.
storeInferredSchemeBinders :: Name -> [SchemeBinder] -> Environment -> Environment
storeInferredSchemeBinders n inferred env
    | Map.member n (topLambdas env) =
        let explicit = Prelude.filter
                ((== SchemeExplicit) . schemeBinderOrigin)
                (lookupTopLambdaSchemeBinders n env)
        in storeTopLambdaSchemeBinders n (explicit ++ inferred) env
    | Map.member n (instanceLambdas env) =
        let existing = maybe [] id
                (Map.lookup n (instanceLambdaSchemeBinders env))
            explicit = Prelude.filter
                ((== SchemeExplicit) . schemeBinderOrigin) existing
        in storeInstanceLambdaSchemeBinders n (explicit ++ inferred) env
    | otherwise = env

lookupTopLambdaSchemeBinders :: Name -> Environment -> [SchemeBinder]
lookupTopLambdaSchemeBinders n env =
    maybe [] id (Map.lookup n (topLambdaSchemeBinders env))

lookupConstructorSchemeBinders :: Name -> Environment -> [SchemeBinder]
lookupConstructorSchemeBinders n env =
    maybe [] id (Map.lookup n (constructorSchemeBinders env))

lookupHandlerSchemeBinders :: Name -> Environment -> [SchemeBinder]
lookupHandlerSchemeBinders n env =
    maybe [] id (Map.lookup n (handlerSchemeBinders env))

storeElaboratedLambdaR :: Name -> ElabLambda -> Environment -> Environment
storeElaboratedLambdaR n lam env
    | Map.member n (topLambdas env) =
        env { topLambdasR = Map.insert n lam (topLambdasR env) }
    | Map.member n (instanceLambdas env) =
        env { instanceLambdasR = Map.insert n lam (instanceLambdasR env) }
    | otherwise = env

lookupLambdaBinderInfo :: Name -> Environment -> [BinderInfo]
lookupLambdaBinderInfo n env =
    case Map.lookup n (topLambdaBinderInfo env) of
        Just infos -> infos
        Nothing -> Prelude.map defaultBinderInfoFromVar (maybe [] params (lookupLambdaRep ElabLambdaRep n env))

lookupInstanceLambdaBinderInfo :: Name -> Environment -> [BinderInfo]
lookupInstanceLambdaBinderInfo n env =
    case Map.lookup n (instanceLambdaBinderInfo env) of
        Just infos -> infos
        Nothing -> Prelude.map defaultBinderInfoFromVar (maybe [] params (lookupInstanceLambdaByKeyRep ElabLambdaRep n env))

lookupAnyLambdaBinderInfo :: Name -> Environment -> [BinderInfo]
lookupAnyLambdaBinderInfo n env =
    case lookupLambdaBinderInfo n env of
        [] -> lookupInstanceLambdaBinderInfo n env
        infos -> infos

lambdaHasSemanticImplicit :: Lambda -> [BinderInfo] -> Bool
lambdaHasSemanticImplicit lam infos =
    let relevantInfos = Prelude.take (Prelude.length (params lam)) (infos ++ Prelude.repeat (BinderInfo EM.Explicit EM.Runtime EM.Unrestricted EM.OrdinaryRole))
    in Prelude.any (\bi -> binderVisibility bi == EM.Implicit && isSemanticRole (binderRole bi)) relevantInfos

defaultBinderInfoFromVar :: Var -> BinderInfo
defaultBinderInfoFromVar (Var _ (Implicit _) _) = BinderInfo EM.Implicit EM.Erased EM.Zero EM.OrdinaryRole
defaultBinderInfoFromVar _ = BinderInfo EM.Explicit EM.Runtime EM.Unrestricted EM.OrdinaryRole

-- | Deep-erase all Typed wrappers from an expression.
-- Use at boundaries where raw Surface syntax is required (e.g. normalizeTy).
stripAllTypedExpr :: Expr -> Expr
stripAllTypedExpr expr = case expr of
    Typed e _               -> stripAllTypedExpr e
    App f args              -> App (stripAllTypedExpr f) (Prelude.map stripAllTypedExpr args)
    Function lam            -> Function (stripAllTypedLambda lam)
    PatternMatches exs      -> PatternMatches (Prelude.map stripAllTypedExpr exs)
    ExpandedCase pcs e si   -> ExpandedCase (Prelude.map stripAllTypedExpr pcs) (stripAllTypedExpr e) si
    CaseOf vars e si        -> CaseOf (Prelude.map stripVar vars) (stripAllTypedExpr e) si
    IfThenElse c t e        -> IfThenElse (stripAllTypedExpr c) (stripAllTypedExpr t) (stripAllTypedExpr e)
    LetIn binds bd          -> LetIn [ (v { typ = stripAllTypedExpr (typ v), val = stripAllTypedExpr (val v) }, stripAllTypedExpr e) | (v, e) <- binds ] (stripAllTypedExpr bd)
    Binding v               -> Binding (stripVar v)
    Value v e               -> Value (stripVar v) (stripAllTypedExpr e)
    ConTuple ct es          -> ConTuple ct (Prelude.map stripAllTypedExpr es)
    NTuple fields           -> NTuple [ (mn, stripAllTypedExpr e) | (mn, e) <- fields ]
    RowExtend n t r         -> RowExtend n (stripAllTypedExpr t) (stripAllTypedExpr r)
    Telescope fields        -> Telescope [ (mn, stripAllTypedExpr e) | (mn, e) <- fields ]
    EffType row t           -> EffType (stripAllTypedExpr row) (stripAllTypedExpr t)
    Pi mn a b               -> Pi mn (stripAllTypedExpr a) (stripAllTypedExpr b)
    Sigma mn a b            -> Sigma mn (stripAllTypedExpr a) (stripAllTypedExpr b)
    Implicit e              -> Implicit (stripAllTypedExpr e)
    RecFieldAccess ac e     -> RecFieldAccess ac (stripAllTypedExpr e)
    ReprCast e t            -> ReprCast (stripAllTypedExpr e) (stripAllTypedExpr t)
    SubtypeCoerce e fromTy toTy -> SubtypeCoerce
        (stripAllTypedExpr e) (stripAllTypedExpr fromTy) (stripAllTypedExpr toTy)
    LevelConstrained cs e   -> LevelConstrained cs (stripAllTypedExpr e)
    HandleWith a handlers   -> HandleWith (stripAllTypedExpr a)
      [(label, stripAllTypedExpr handler) | (label, handler) <- handlers]
    OverrideApp f ovs args  -> OverrideApp (stripAllTypedExpr f)
                                           [ (n, stripAllTypedExpr e) | (n, e) <- ovs ]
                                           (Prelude.map stripAllTypedExpr args)
    ArrayLit es             -> ArrayLit (Prelude.map stripAllTypedExpr es)
    ActionBlock stmts       -> ActionBlock (Prelude.map stripActionStmt stmts)
    Statements es           -> Statements (Prelude.map stripAllTypedExpr es)
    PatternGuard p e        -> PatternGuard p (stripAllTypedExpr e)
    RecordConstruct n fs    -> RecordConstruct n [ (f, stripAllTypedExpr e) | (f,e) <- fs ]
    RecordUpdate e fs       -> RecordUpdate (stripAllTypedExpr e) [ (f, stripAllTypedExpr v) | (f,v) <- fs ]
    RecordPattern n fs      -> RecordPattern n [ (f, stripAllTypedExpr e) | (f,e) <- fs ]
    _                       -> expr
  where
    stripVar v = v { typ = stripAllTypedExpr (typ v), val = stripAllTypedExpr (val v) }
    stripActionStmt (ActionExpr e) = ActionExpr (stripAllTypedExpr e)
    stripActionStmt (ActionBind n e) = ActionBind n (stripAllTypedExpr e)
    stripActionStmt (ActionLet n e) = ActionLet n (stripAllTypedExpr e)

-- | Deep-erase all Typed wrappers from a Lambda.
stripAllTypedLambda :: Lambda -> Lambda
stripAllTypedLambda lam = lam
    { params  = Prelude.map stripVar (params lam)
    , body    = stripAllTypedExpr (body lam)
    , lamType = stripAllTypedExpr (lamType lam)
    }
  where
    stripVar v = v { typ = stripAllTypedExpr (typ v), val = stripAllTypedExpr (val v) }

------------------ Monadic traversal of the Expr tree ---------------------
-- needed for optimizations, error checking etc

{-
data Expr =
  | Binding Var -- Var contains both the name and the expression to be bound to, used inside Actions etc
  | Function Lambda -- defining a function by abstracting a bunch of variables in a tuple
  | Action Lambda -- Action is simply a list of expressions in order
  | Constructors [Lambda] -- only for constructor list inside sum types
  | CaseOf Record Expr SourceInfo
  | SumType Lambda -- sum type definition, which is also basically a lambda with 
  -- body expression being a tuple of Lambdas which are constructors
  | UnaryOp Name Expr
  | BinaryOp Name Expr Expr
  | U Int -- Universe hierarchy
  | Instance Name [Expr] [Expr] -- instance declarations
-}

traverseExprM :: (Expr -> IntState Expr) -> Expr -> IntState Expr
traverseExprM f UNDEFINED = pure UNDEFINED
traverseExprM f (Typed e1 e2) = Typed <$> (f e1) <*> (f e2)
traverseExprM f (App e exs) = App <$> (f e) <*> (mapM f exs)
traverseExprM f (PatternMatches exs) = PatternMatches <$> (mapM f exs)
traverseExprM f (NTuple fields) = NTuple <$> mapM (\(mn,e) -> (,) mn <$> f e) fields
traverseExprM f (Telescope fields) = Telescope <$> mapM (\(mn,e) -> (,) mn <$> f e) fields
traverseExprM f (DeclBlock exs) = DeclBlock <$> (mapM f exs)
traverseExprM f (Statements exs) = Statements <$> (mapM f exs)
traverseExprM f (UnaryOp nm e) = UnaryOp <$> (pure nm) <*> (f e)
traverseExprM _ (Primitive lam) = pure (Primitive lam)
traverseExprM _ Intrinsic = pure Intrinsic
traverseExprM _ Derive = pure Derive
traverseExprM f (Repr nm tp def fns inv) = Repr nm <$> f tp <*> pure def <*> mapM f fns <*> traverse f inv
traverseExprM f (ReprCast e tp) = ReprCast <$> f e <*> f tp
traverseExprM f (SubtypeCoerce e fromTy toTy) = SubtypeCoerce <$> f e <*> f fromTy <*> f toTy
traverseExprM f (LevelConstrained cs e) = LevelConstrained cs <$> f e
traverseExprM f (PatternGuard pc ex) = PatternGuard pc <$> f ex
-- Module system nodes
traverseExprM _ e@(ModuleDecl _) = pure e
traverseExprM _ e@(Import _ _ _) = pure e
traverseExprM _ e@(Open _) = pure e
traverseExprM _ e@(Export _ _) = pure e
traverseExprM f (PrivateDecl e) = PrivateDecl <$> f e
traverseExprM _ e@(OpaqueTy _ _) = pure e
traverseExprM _ e@(TargetBlock _ _) = pure e
traverseExprM _ e@(TargetSwitch _) = pure e
traverseExprM f (ArrayLit exs) = ArrayLit <$> mapM f exs
-- Record system nodes
traverseExprM f (RecFieldAccess ac e) = RecFieldAccess ac <$> f e
traverseExprM f (RecordType fields isOpen) = (\fs -> RecordType fs isOpen) <$> mapM (\(n,e) -> (,) n <$> f e) fields
traverseExprM f (RecordConstruct nm fields) = RecordConstruct nm <$> mapM (\(n,e) -> (,) n <$> f e) fields
traverseExprM f (RecordUpdate e fields) = RecordUpdate <$> f e <*> mapM (\(n,ex) -> (,) n <$> f ex) fields
traverseExprM f (RecordPattern nm fields) = RecordPattern nm <$> mapM (\(n,e) -> (,) n <$> f e) fields
-- Fixity declarations (leaf node)
traverseExprM _ e@(FixityDecl _ _ _) = pure e
-- Effect system nodes
traverseExprM _ e@(EffectDecl _ _ _ _) = pure e
traverseExprM _ e@(HandlerDecl _ _ _ _ _) = pure e
traverseExprM f (HandlerReturn binder ex) = HandlerReturn binder <$> f ex
traverseExprM f (HandlerFinally ex) = HandlerFinally <$> f ex
traverseExprM f (OverrideApp func overrides args) =
    OverrideApp <$> f func <*> mapM (\(mn, e) -> (,) mn <$> f e) overrides <*> mapM f args
traverseExprM f (HandleWith e handlers) = do
  e' <- f e
  handlers' <- mapM (\(label, handler) -> do
    handler' <- f handler
    pure (label, handler')) handlers
  pure (HandleWith e' handlers')
traverseExprM f (ActionBlock stmts) = ActionBlock <$> mapM (traverseActionStmtM f) stmts
traverseExprM f (EffType row res) = EffType <$> f row <*> f res
-- Remaining expressions
traverseExprM f (BinaryOp nm e1 e2) = BinaryOp nm <$> f e1 <*> f e2
traverseExprM f (ConTuple ct exs) = ConTuple ct <$> mapM f exs
traverseExprM f (ExpandedCase exs e si) = ExpandedCase <$> mapM f exs <*> f e <*> pure si
traverseExprM f (CaseOf recs e si) = CaseOf recs <$> f e <*> pure si
traverseExprM f (Function lam) = do
    b <- f (body lam)
    pure $ Function (lam { body = b })
traverseExprM f (Action lam) = do
    b <- f (body lam)
    pure $ Action (lam { body = b })
traverseExprM f (SumType lam) = do
    b <- f (body lam)
    pure $ SumType (lam { body = b })
traverseExprM f (Structure lam si) = do
    b <- f (body lam)
    pure $ Structure (lam { body = b }) si
traverseExprM f (Binding (Var nm tp val)) = Binding <$> (Var nm <$> f tp <*> f val)
traverseExprM f (Instance nm mTag targs impls reqs) = Instance nm mTag <$> mapM f targs <*> mapM f impls <*> mapM f reqs
traverseExprM f (NamedRef e tag) = (\e' -> NamedRef e' tag) <$> f e
traverseExprM f (IfThenElse c t e) = IfThenElse <$> f c <*> f t <*> f e
traverseExprM f (LetIn binds bdy) = LetIn <$> mapM (\(v,ex) -> (,) v <$> f ex) binds <*> f bdy
traverseExprM f (Pi mn e1 e2) = Pi mn <$> f e1 <*> f e2
traverseExprM f (Implicit e) = Implicit <$> f e
traverseExprM f (Value v ex) = Value v <$> f ex
traverseExprM f (Constructors lams) = Constructors <$> mapM (\l -> do { b <- f (body l); pure (l { body = b }) }) lams
traverseExprM _ e@(Meta _) = pure e
traverseExprM _ RowEmpty = pure RowEmpty
traverseExprM f (RowExtend n t r) = RowExtend n <$> f t <*> f r
traverseExprM f (Sigma mn e1 e2) = Sigma mn <$> f e1 <*> f e2
traverseExprM f (Exists binders payload) = do
    binders' <- mapM (\v -> do { tp' <- f (typ v); pure (v { typ = tp' }) }) binders
    Exists binders' <$> f payload
traverseExprM f (Unpack package witness payload body) =
    Unpack <$> f package <*> pure witness <*> pure payload <*> f body
traverseExprM f (ExistentialPack witnesses payload resultTy) =
    ExistentialPack <$> mapM f witnesses <*> f payload <*> f resultTy
traverseExprM f e = f e

traverseActionStmtM :: (Expr -> IntState Expr) -> ActionStmt -> IntState ActionStmt
traverseActionStmtM f (ActionBind nm e) = ActionBind nm <$> f e
traverseActionStmtM f (ActionLet nm e) = ActionLet nm <$> f e
traverseActionStmtM f (ActionExpr e) = ActionExpr <$> f e

---------------------------- BASIC FUNCTIONS -----------------------------
lookupLambda :: Name -> Environment -> Maybe Lambda
lookupLambda n env = Map.lookup n (topLambdas env)

lookupConstructor :: Name -> Environment -> Maybe (Lambda, Int)
lookupConstructor n env = Map.lookup n (constructors env)

-- | Unified constructor lookup: checks both constructors map (sum types)
-- AND classDecls (OOP classes). Class constructors are synthesized from ClassMeta
-- to produce a compatible (Lambda, Int) result for pattern matching.
-- This is the type-directed approach: classDecls is authoritative for class types.
lookupAnyConstructor :: Name -> Environment -> Maybe (Lambda, Int)
lookupAnyConstructor n env =
    case lookupConstructor n env of
        Just result -> Just result
        Nothing -> case Map.lookup n (classDecls env) of
            Just cm ->
                let tag = cmTag cm
                    fields = cmAllFields cm
                    consLam = mkLambda n fields
                                (ConTuple (ConsTag n tag)
                                    (Prelude.map (\v -> Id (name v)) fields))
                                (Id n)
                in Just (consLam, tag)
            Nothing -> Nothing

lookupType :: Name -> Environment -> Maybe Expr
lookupType n env = Map.lookup n (types env)

addLambda :: Name -> Lambda -> Environment -> Environment
addLambda n l env = env { topLambdas = Map.insert n l (topLambdas env) }

addNamedSumType :: Expr -> Environment -> Environment
addNamedSumType tp@(SumType lam) env = env { types = Map.insert (lamName lam) tp (types env) } 
addNamedSumType e env = env

addNamedStructure :: Expr -> Environment -> Environment
addNamedStructure st@(Structure lam _si) env = env { types = Map.insert (lamName lam) st (types env) }
addNamedStructure e env = env

-- Register structure inheritance: child extends parents (with optional tags)
registerInheritance :: Name -> [(Name, Maybe Name)] -> Environment -> Environment
registerInheritance child parents env =
    env { structInheritance = Map.insert child parents (structInheritance env) }

-- Get all transitive parents of a structure (names only, ignoring tags)
getAllParents :: Name -> Environment -> [Name]
getAllParents name env = go [name] []
  where
    go [] visited = visited
    go (n:ns) visited
      | n `Prelude.elem` visited = go ns visited
      | otherwise = case Map.lookup n (structInheritance env) of
          Nothing      -> go ns (visited ++ [n])
          Just parents -> go (Prelude.map fst parents ++ ns) (visited ++ [n])

-- Get all transitive parents with their tags
getAllParentsWithTags :: Name -> Environment -> [(Name, Maybe Name)]
getAllParentsWithTags name env = go [(name, Nothing)] []
  where
    go [] visited = visited
    go ((n, tag):ns) visited
      | (n, tag) `Prelude.elem` visited = go ns visited
      | otherwise = case Map.lookup n (structInheritance env) of
          Nothing      -> go ns (visited ++ [(n, tag)])
          Just parents -> go (parents ++ ns) (visited ++ [(n, tag)])

-- Class hierarchy helpers
lookupClass :: Name -> Environment -> Maybe ClassMeta
lookupClass nm env = Map.lookup nm (classDecls env)

isSubclassOf :: Name -> Name -> Environment -> Bool
isSubclassOf className targetName env
    | className == targetName = True
    | otherwise = case lookupClass className env of
        Just cm -> case cmParent cm of
            Just parent -> isSubclassOf parent targetName env
            Nothing -> False
        Nothing -> False

isSealedClass :: Name -> Environment -> Bool
isSealedClass nm env = case lookupClass nm env of
    Just cm -> cmModifier cm == ClassSealed
    Nothing -> False

-- Get all transitive subclasses of a class
getAllSubclasses :: Name -> Environment -> [Name]
getAllSubclasses nm env = go [nm] []
  where
    go [] visited = visited
    go (n:ns) visited
        | n `Prelude.elem` visited = go ns visited
        | otherwise = case lookupClass n env of
            Just cm -> go (cmChildren cm ++ ns) (visited ++ [n])
            Nothing -> go ns (visited ++ [n])

addNamedLambda :: Lambda -> Environment -> Environment
addNamedLambda l env = env { topLambdas = Map.insert (lamName l) l (topLambdas env) }

addManyNamedLambdas :: [Lambda] -> Environment -> Environment
addManyNamedLambdas ls env = env { topLambdas = Prelude.foldl (\acc l1 -> Map.insert (lamName l1) l1 acc) (topLambdas env) ls }

addNamedConstructor :: Int -> Lambda -> Environment -> Environment
addNamedConstructor i l env = env { constructors = Map.insert (lamName l) (l,i) (constructors env) }

addManyNamedConstructors :: Int -> [Lambda] -> Environment -> Environment
addManyNamedConstructors i []     env = env
addManyNamedConstructors i (c:cs) env = addManyNamedConstructors (i+1) cs (addNamedConstructor i c env)

-- addManyNamedConstructors :: [Lambda] -> Environment -> Environment
-- addManyNamedConstructors ls env = env { constructors = Prelude.foldl (\acc l1 -> Map.insert (lamName l1) l1 acc) (topLambdas env) ls }

-- Instance functions: keyed by "funcName\0type1\0type2\0..." or with tag "funcName\0type1\0...\0@Tag"
-- For single-param: mkInstanceKey "==" ["Nat"] Nothing → "==\0Nat" (backward compatible)
-- For named instances: mkInstanceKey "combine" ["Int"] (Just "Additive") → "combine\0Int\0@Additive"
--
-- Each type argument is one structural key. In particular, List(Int) must not
-- collapse to List or be flattened into two NUL-separated instance arguments.
semanticTypeKey :: Expr -> Name
semanticTypeKey expression = case expression of
    Typed _ annotation -> semanticTypeKey annotation
    LevelConstrained _ inner -> semanticTypeKey inner
    Id name -> name
    App headExpr arguments -> semanticTypeKey headExpr ++ "("
        ++ Data.List.intercalate "," (Prelude.map semanticTypeKey arguments) ++ ")"
    U level -> "U(" ++ show level ++ ")"
    Pi binder domain codomain -> "Pi(" ++ maybe "_" id binder ++ ":"
        ++ semanticTypeKey domain ++ ")." ++ semanticTypeKey codomain
    Sigma binder domain codomain -> "Sigma(" ++ maybe "_" id binder ++ ":"
        ++ semanticTypeKey domain ++ ")." ++ semanticTypeKey codomain
    Telescope fields -> "Telescope(" ++ Data.List.intercalate ","
        [maybe "_" id fieldName ++ ":" ++ semanticTypeKey fieldType
        | (fieldName, fieldType) <- fields] ++ ")"
    RecordType fields isOpen -> "Record(" ++ Data.List.intercalate ","
        [fieldName ++ ":" ++ semanticTypeKey fieldType
        | (fieldName, fieldType) <- fields]
        ++ (if isOpen then ",.." else "") ++ ")"
    Implicit inner -> "Implicit(" ++ semanticTypeKey inner ++ ")"
    NamedRef inner tag -> semanticTypeKey inner ++ "@" ++ tag
    EffType row result -> "Eff(" ++ semanticTypeKey row ++ ")"
        ++ semanticTypeKey result
    other -> show other

mkInstanceKey :: Name -> [Name] -> Maybe Name -> Name
mkInstanceKey funcName typeNames Nothing    = funcName ++ "\0" ++ Data.List.intercalate "\0" typeNames
mkInstanceKey funcName typeNames (Just tag) = funcName ++ "\0" ++ Data.List.intercalate "\0" typeNames ++ "\0@" ++ tag

addInstanceLambda :: Name -> [Name] -> Maybe Name -> Lambda -> Environment -> Environment
addInstanceLambda funcNm typeNms mTag lam env =
    env { instanceLambdas = Map.insert (mkInstanceKey funcNm typeNms mTag) lam (instanceLambdas env) }

-- | Add a target-qualified instance lambda.
addTargetInstance :: Name -> Name -> [Name] -> Maybe Name -> Lambda -> Environment -> Environment
addTargetInstance target funcNm typeNms mTag lam env =
    let key = mkInstanceKey funcNm typeNms mTag
        existing = maybe Map.empty id (Map.lookup target (targetInstances env))
        updated = Map.insert key lam existing
    in env { targetInstances = Map.insert target updated (targetInstances env) }

-- | Add a target-qualified effect handler.
addTargetHandler :: Name -> Name -> (Name, [Var], [Expr]) -> Environment -> Environment
addTargetHandler target handlerName handler env =
    let existing = maybe Map.empty id (Map.lookup target (targetHandlers env))
        updated = Map.insert handlerName handler existing
    in env { targetHandlers = Map.insert target updated (targetHandlers env) }

-- | Add a target-qualified extern function declaration.
addTargetExtern :: Name -> Name -> ([Var], Expr, Maybe (Name, String)) -> Environment -> Environment
addTargetExtern target funcName decl env =
    let existing = maybe Map.empty id (Map.lookup target (targetExterns env))
        updated = Map.insert funcName decl existing
    in env { targetExterns = Map.insert target updated (targetExterns env) }

lookupInstanceLambda :: Name -> [Name] -> Maybe Name -> Environment -> Maybe Lambda
lookupInstanceLambda funcNm typeNms mTag env = Map.lookup (mkInstanceKey funcNm typeNms mTag) (instanceLambdas env)

-- | Tagged fallback: find any tagged instance when untagged fails.
-- Mirrors lookupCLMInstanceAnyTag but on instanceLambdas.
lookupInstanceLambdaAnyTag :: Name -> [Name] -> Environment -> Maybe Lambda
lookupInstanceLambdaAnyTag funcNm typeNms env =
    let baseKey = mkInstanceKey funcNm typeNms Nothing
        tagPrefix = baseKey ++ "\0@"
        matches = Data.List.sortOn fst $ Map.toList $ Map.filterWithKey
                    (\k _ -> Prelude.take (Prelude.length tagPrefix) k == tagPrefix) (instanceLambdas env)
    in case matches of
        ((_, v):_) -> Just v
        [] -> Nothing

-- | Prefix-based lookup for morphisms (arg types known, return type unknown).
-- Prefers non-composed instances to avoid infinite recursion.
lookupInstanceLambdaPrefix :: Name -> [Name] -> Environment -> Maybe Lambda
lookupInstanceLambdaPrefix funcNm typeNms env =
    let key = mkInstanceKey funcNm typeNms Nothing
        prefix = key ++ "\0"
    in case Map.lookup key (instanceLambdas env) of
        Just lam -> Just lam
        Nothing ->
            let matches = Map.toList $ Map.filterWithKey
                    (\k _ -> Prelude.take (Prelude.length prefix) k == prefix) (instanceLambdas env)
                (direct, composed) = Data.List.partition (isDirectInstanceLam funcNm . snd) matches
            in case direct of
                ((_, v):_) -> Just v
                [] -> case composed of
                    ((_, v):_) -> Just v
                    [] -> Nothing

-- | Check if a lambda is "direct" (not a composed morphism that re-dispatches).
isDirectInstanceLam :: Name -> Lambda -> Bool
isDirectInstanceLam funcNm lam = case body lam of
    App (Id n) _ | n == funcNm -> False  -- re-dispatches same function
    _ -> True

-- Reverse lookup: given a constructor name, find which type it belongs to
lookupTypeOfConstructor :: Name -> Environment -> Maybe Name
lookupTypeOfConstructor consName env =
    case Map.lookup consName (constructors env) of
        Just (lam, _) -> case lamType lam of
            Id nm -> Just nm
            App (Id nm) _ -> Just nm  -- parameterized types like List(a)
            _     -> Nothing
        Nothing -> Nothing

-- Find all instances of a morphism's function: given function name prefix "funcName\0",
-- return all (type1, type2) pairs for 2-param morphisms
findMorphismInstances :: Name -> Environment -> [(Name, Name)]
findMorphismInstances funcNm env =
    let prefix = funcNm ++ "\0"
        keys = Map.keys (instanceLambdas env)
        matching = Prelude.filter (\k -> Prelude.take (Prelude.length prefix) k == prefix) keys
    in Prelude.concatMap parseKey matching
  where
    parseKey k = case Prelude.break (== '\0') (Prelude.drop (Prelude.length funcNm + 1) k) of
        (t1, '\0':t2) | not (Prelude.null t1) && not (Prelude.null t2) && '\0' `Prelude.notElem` t2
            -> [(t1, t2)]
        _   -> []

-- Evidence declaration helpers

mkEvidenceHeadKey :: Name -> [Expr] -> Maybe Name -> Name
mkEvidenceHeadKey structureName typeArgs tag =
    Data.List.intercalate "\0" (structureName : Prelude.map semanticTypeKey typeArgs)
        ++ maybe "" ("\0@" ++) tag

addEvidenceDecl :: EvidenceDecl -> Environment -> Environment
addEvidenceDecl decl env =
    let key = mkEvidenceHeadKey (evidenceStructure decl) (evidenceTypeArgs decl) (evidenceTag decl)
        evidence' = Map.insertWith (uniqueOn evidenceDeclId) key [decl] (evidenceDecls env)
        attach law
          | Prelude.any ((== evidenceDeclId decl) . lawValidationEvidenceId)
              (lawValidations law) = law
          | otherwise = law { lawValidations = LawValidation
              (evidenceDeclId decl) ValidationUnchecked (evidenceSource decl)
                : lawValidations law }
        laws' = Map.adjust (Prelude.map attach) (evidenceStructure decl) (lawDecls env)
    in env { evidenceDecls = evidence', lawDecls = laws' }

setEvidenceRequirements :: EM.SemanticId -> [Expr] -> Environment -> Environment
setEvidenceRequirements wanted requirements env = env
    { evidenceDecls = Map.map (Prelude.map update) (evidenceDecls env) }
  where
    update declaration
      | evidenceDeclId declaration == wanted = declaration
          { evidenceRequires = requirements }
      | otherwise = declaration

lookupEvidenceDecls :: Name -> [Expr] -> Maybe Name -> Environment -> [EvidenceDecl]
lookupEvidenceDecls structureName typeArgs tag env =
    maybe [] (uniqueOn evidenceDeclId [])
      (Map.lookup (mkEvidenceHeadKey structureName typeArgs tag) (evidenceDecls env))

addLawDecl :: LawDecl -> Environment -> Environment
addLawDecl law env =
    let ownerEvidence =
          [ evidence
          | declarations <- Map.elems (evidenceDecls env)
          , evidence <- declarations
          , evidenceStructure evidence == lawOwner law
          ]
        attach evidence declaration
          | Prelude.any ((== evidenceDeclId evidence) . lawValidationEvidenceId)
              (lawValidations declaration) = declaration
          | otherwise = declaration { lawValidations = LawValidation
              (evidenceDeclId evidence) ValidationUnchecked (evidenceSource evidence)
                : lawValidations declaration }
        law' = Prelude.foldr attach law ownerEvidence
    in env { lawDecls = Map.insertWith (uniqueOn lawDeclId)
        (lawOwner law') [law'] (lawDecls env) }

lookupLawDecls :: Name -> Environment -> [LawDecl]
lookupLawDecls owner env = maybe [] id (Map.lookup owner (lawDecls env))

lookupLawValidation :: EM.SemanticId -> EM.SemanticId -> Environment
                    -> Maybe ValidationStatus
lookupLawValidation wantedLaw wantedEvidence env = do
    law <- Data.List.find ((== wantedLaw) . lawDeclId)
      (Prelude.concat (Map.elems (lawDecls env)))
    validation <- Data.List.find
      ((== wantedEvidence) . lawValidationEvidenceId) (lawValidations law)
    pure (lawValidationStatus validation)

setLawValidationStatus :: EM.SemanticId -> EM.SemanticId -> ValidationStatus
                       -> Environment -> Either String Environment
setLawValidationStatus wantedLaw wantedEvidence status env
  | not lawExists = Left "unknown law validation identity"
  | not evidenceExists = Left "unknown evidence identity for law validation"
  | not validationExists = Left "law/evidence validation pair is not registered"
  | otherwise = Right env { lawDecls = Map.map (Prelude.map updateLaw) (lawDecls env) }
  where
    laws = Prelude.concat (Map.elems (lawDecls env))
    declarations = Prelude.concat (Map.elems (evidenceDecls env))
    lawExists = Prelude.any ((== wantedLaw) . lawDeclId) laws
    evidenceExists = Prelude.any ((== wantedEvidence) . evidenceDeclId) declarations
    validationExists = Prelude.any
      (Prelude.any ((== wantedEvidence) . lawValidationEvidenceId) . lawValidations)
      (Prelude.filter ((== wantedLaw) . lawDeclId) laws)
    updateLaw law
      | lawDeclId law /= wantedLaw = law
      | otherwise = law { lawValidations = Prelude.map updateValidation
          (lawValidations law) }
    updateValidation validation
      | lawValidationEvidenceId validation == wantedEvidence =
          validation { lawValidationStatus = status }
      | otherwise = validation

lawValidationPairs :: Environment -> [(LawDecl, EvidenceDecl, ValidationStatus)]
lawValidationPairs env =
    [ (law, evidence, lawValidationStatus validation)
    | laws <- Map.elems (lawDecls env)
    , law <- laws
    , validation <- lawValidations law
    , evidence <- maybe [] pure
        (Data.List.find
          ((== lawValidationEvidenceId validation) . evidenceDeclId) declarations)
    ]
  where
    declarations = Prelude.concat (Map.elems (evidenceDecls env))

optimizerMayUseValidation :: OptimizerLawPolicy -> ValidationStatus -> Bool
optimizerMayUseValidation _ ValidationCompilerFact = True
optimizerMayUseValidation _ ValidationProved = True
optimizerMayUseValidation OptimizerAllowTrusted ValidationTrusted = True
optimizerMayUseValidation _ _ = False

optimizerMayUseLaw :: OptimizerLawPolicy -> EM.SemanticId -> EM.SemanticId
                   -> Environment -> Bool
optimizerMayUseLaw policy lawId evidenceId env =
    maybe False (optimizerMayUseValidation policy)
      (lookupLawValidation lawId evidenceId env)

uniqueOn :: Eq key => (value -> key) -> [value] -> [value] -> [value]
uniqueOn key left right = Data.List.nubBy (\a b -> key a == key b) (left ++ right)

-- Repr map helpers

-- | Build a repr map key from a user type expression.
-- Simple types: Id "Nat" → "Nat"
-- Parameterized types: App (Id "Array") [Id "Byte"] → "Array\0Byte"
mkReprKey :: Expr -> Name
mkReprKey (Id n) = n
mkReprKey (App (Id n) args) = Data.List.intercalate "\0" (n : Prelude.map exprToKeyPart args)
  where
    exprToKeyPart (Id nm) = nm
    exprToKeyPart (App (Id nm) as) = nm ++ "(" ++ Data.List.intercalate "," (Prelude.map exprToKeyPart as) ++ ")"
    exprToKeyPart _ = "_"
mkReprKey _ = "_unknown_"

addRepr :: Name -> Name -> Bool -> Lambda -> Lambda -> Maybe Expr -> Environment -> Environment
addRepr userType reprType isDefault toR fromR inv env =
    let existing = maybe [] id (Map.lookup userType (reprMap env))
        source = lamSrcInfo toR
        stableId = EM.mkSemanticId EM.ReprIdentity Nothing source
            (userType ++ "=" ++ reprType) 0
        evidence = ReprEvidence stableId userType reprType isDefault toR fromR inv
            ValidationUnchecked source
        updated = evidence : existing
    in env { reprMap = Map.insert userType updated (reprMap env) }

reprToStorageKey :: ReprEvidence -> Name
reprToStorageKey evidence = reprConversionKey
    ReprToStorage (reprUserType evidence) (reprStorageType evidence)

reprFromStorageKey :: ReprEvidence -> Name
reprFromStorageKey evidence = reprConversionKey
    ReprFromStorage (reprUserType evidence) (reprStorageType evidence)

reprConversionKey :: ReprDirection -> Name -> Name -> Name
reprConversionKey direction userType storageType =
    mkInstanceKey functionName [userType, storageType] Nothing
  where
    functionName = case direction of
      ReprToStorage -> "__repr_to"
      ReprFromStorage -> "__repr_from"

lookupRepr :: Name -> Environment -> [ReprEvidence]
lookupRepr nm env = maybe [] id (Map.lookup nm (reprMap env))

getDefaultRepr :: Name -> Environment -> Maybe (Name, Lambda, Lambda)
getDefaultRepr nm env = case resolveDefaultRepr nm env of
    Right evidence -> Just
      (reprStorageType evidence, reprToStorage evidence, reprFromStorage evidence)
    Left _ -> Nothing

-- | Resolve a default without consulting declaration/map insertion order. A
-- sole representation is coherent by itself; multiple representations need
-- exactly one explicit default for the active profile/context.
resolveDefaultRepr :: Name -> Environment -> Either String ReprEvidence
resolveDefaultRepr nm env =
    case (lookupRepr nm env, Prelude.filter reprIsDefault (lookupRepr nm env)) of
      ([], _) -> Left ("no representation declared for " ++ nm)
      ([evidence], []) -> Right evidence
      (_, [evidence]) -> Right evidence
      (candidates, []) -> Left ("ambiguous default representation for " ++ nm
          ++ ": " ++ show (Prelude.length candidates)
          ++ " candidates and none marked default")
      (_, defaults) -> Left ("ambiguous default representation for " ++ nm
          ++ ": " ++ show (Prelude.length defaults) ++ " defaults")

setReprInvariantStatus :: EM.SemanticId -> ValidationStatus -> Environment
                       -> Either String Environment
setReprInvariantStatus wanted status env
  | not found = Left "unknown representation evidence identity"
  | otherwise = Right env { reprMap = Map.map (Prelude.map update) (reprMap env) }
  where
    found = Prelude.any
      (Prelude.any ((== wanted) . reprEvidenceId)) (Map.elems (reprMap env))
    update evidence
      | reprEvidenceId evidence == wanted =
          evidence { reprInvariantStatus = status }
      | otherwise = evidence

optimizerMayUseReprInvariant :: OptimizerLawPolicy -> ReprEvidence -> Bool
optimizerMayUseReprInvariant policy =
    optimizerMayUseValidation policy . reprInvariantStatus

lookupReprPair :: Name -> Name -> Environment -> Maybe (Lambda, Lambda)
lookupReprPair userType reprType env = case lookupRepr userType env of
    [] -> Nothing
    xs -> case Prelude.filter (\e -> reprStorageType e == reprType) xs of
        (e:_) -> Just (reprToStorage e, reprFromStorage e)
        [] -> Nothing

-- | Resolve exactly one declared representation edge. Both directions share
-- one evidence declaration; arbitrary conversion and insertion-order choice
-- are rejected.
resolveReprCast :: Expr -> Expr -> Environment
                -> Either String (ReprDirection, ReprEvidence)
resolveReprCast sourceType targetType env =
    case forward ++ backward of
        [match] -> Right match
        [] -> Left ("no representation mapping from " ++ show sourceType
            ++ " to " ++ show targetType)
        matches -> Left ("ambiguous representation mapping from " ++ show sourceType
            ++ " to " ++ show targetType ++ ": " ++ show (Prelude.length matches)
            ++ " candidates")
  where
    sourceKey = mkReprKey (stripType sourceType)
    targetKey = mkReprKey (stripType targetType)
    sourceSimple = simpleTypeKey (stripType sourceType)
    targetSimple = simpleTypeKey (stripType targetType)
    targetKeys = Data.List.nub [targetKey, targetSimple]
    sourceKeys = Data.List.nub [sourceKey, sourceSimple]
    forward =
        [ (ReprToStorage, evidence)
        | userKey <- sourceKeys
        , evidence <- lookupRepr userKey env
        , reprStorageType evidence `Prelude.elem` targetKeys
        ]
    backward =
        [ (ReprFromStorage, evidence)
        | userKey <- targetKeys
        , evidence <- lookupRepr userKey env
        , reprStorageType evidence `Prelude.elem` sourceKeys
        ]
    stripType (Typed _ ty) = stripType ty
    stripType (LevelConstrained _ ty) = stripType ty
    stripType ty = ty
    simpleTypeKey (Id n) = n
    simpleTypeKey (App (Id n) _) = n
    simpleTypeKey ty = mkReprKey ty

-- Check if a type name is a repr target (appears as reprType in some repr declaration)
isReprTarget :: Name -> Environment -> Bool
isReprTarget nm env = Prelude.any (Prelude.any (\e -> reprStorageType e == nm)) (Map.elems (reprMap env))

addManyLambdas :: [(Name, Lambda)] -> Environment -> Environment
addManyLambdas ls env = env { topLambdas = Prelude.foldl (\acc (n1,l1) -> Map.insert n1 l1 acc) (topLambdas env) ls }


------------------ Monadic interface to the Environment ---------------------
-- lookupLambdaM :: Name -> IntState (Maybe Lambda)
-- lookupLambdaM n = get >>= pure . currentEnvironment >>= pure . (lookupLambda n)

-- outputs a message only if tracing is on
trace :: String -> IntState ()
trace msg = do
    tr <- currentFlags <$> get >>= pure . tracing
    if tr then emitCompilerEvent Trace stageInternal EventProgress "compiler" msg Nothing [] else pure ()

-- outputs a message only if verbosity >= Verbose
verboseLog :: String -> IntState ()
verboseLog msg = do
    v <- verbosity . currentFlags <$> get
    if v >= Verbose then emitCompilerEvent Verbose stageInternal EventProgress "detail" msg Nothing [] else pure ()

-- | Output a debug trace message (only when :s debug on).
-- Pure variant for use outside IntState (e.g. in monomorphizer).
debugLogPure :: CurrentFlags -> String -> IO ()
debugLogPure flags msg =
    -- Trace verbosity is reserved for bounded, structured pass telemetry.
    -- Potentially large IR dumps require the explicit debug switch so that a
    -- diagnostic run cannot retain/render an entire artifact by accident.
    when (debugTrace flags) $ hPutStrLn stderr $
      renderDiagnostic (diagnosticRenderOptions flags) Nothing $
        mkDiagnostic "TLC-DEBUG-0001" stageInternal SeverityDebug InternalDiagnostic
          SourceInteractive "compiler debug trace" msg

-- | Output a debug trace message (only when :s debug on). IntState variant.
debugLog :: String -> IntState ()
debugLog msg = do
    flags <- currentFlags <$> get
    liftIO $ debugLogPure flags msg

-- | Display accumulated logs respecting verbosity + independent error/warning flags, then clear.
-- Replaces clearAllLogs everywhere in the pipeline.
flushLogs :: IntState ()
flushLogs = do
    st <- get
    logMsgs <- State.getAllLogs
    let flags = currentFlags st
        v = verbosity flags
        errOn = showErrors flags
        warnOn = showWarnings flags
        srcMap = loadedSources st
        src = currentSource st
        opts = diagnosticRenderOptions flags
        visible = Prelude.filter (shouldShow v errOn warnOn) (Foldable.toList logMsgs)
        errorCap = maxErrors flags
        limited = limitErrors errorCap visible
    let diagnostics =
          [ withSeverity (severityFor (Log.level entry)) (payload entry) | entry <- limited ]
    if messageFormat flags == FormatSARIF && aggregateSARIF flags
      then modify (\state -> state
        { diagnosticBuffer = diagnosticBuffer state ++ diagnostics })
      else if messageFormat flags == FormatSARIF
      then when (not (Prelude.null diagnostics)) $ liftIO $ hPutStrLn stderr $ renderSARIF diagnostics
      else liftIO $ forM_ limited $ \logMsg ->
          let fname = filename (payload logMsg)
              srcText = case Map.lookup fname srcMap of
                  Just s  -> s
                  Nothing -> src
          in hPutStrLn stderr (showErrorWithSourceOptions opts srcText logMsg)
    let omitted = Prelude.length visible - Prelude.length limited
    when (omitted > 0) $ emitDiagnosticNow $
        addHelp "Use --max-errors 0 or :set max-errors 0 to show every diagnostic."
          (mkDiagnostic "TLC-DRIVER-0002" stageDriver SeverityNote GeneralDiagnostic
            SourceInteractive "additional diagnostics omitted"
            (show omitted ++ " message(s) were not rendered."))
    State.clearAllLogs
  where
    shouldShow v errOn warnOn logMsg = case Log.level logMsg of
      LogError   -> v > Silent && errOn
      LogWarning -> v > Silent && warnOn
      _          -> v >= Verbose
    limitErrors cap entries
      | cap <= 0 = entries
      | otherwise = go cap entries
      where
        go _ [] = []
        go remaining (x:xs)
          | Log.level x == LogError && remaining <= 0 = go remaining xs
          | Log.level x == LogError = x : go (remaining - 1) xs
          | otherwise = x : go remaining xs
    severityFor LogError = SeverityError
    severityFor LogWarning = SeverityWarning
    severityFor LogInfo = SeverityNote
    severityFor LogVerbose = SeverityRemark
    severityFor LogDebug = SeverityDebug
    severityFor LogTrace = SeverityTrace
    severityFor _ = SeverityNote

diagnosticRenderOptions :: CurrentFlags -> RenderOptions
diagnosticRenderOptions flags = defaultRenderOptions
  { renderDetail = diagnosticDetail flags
  , renderFormat = messageFormat flags
  , renderColor = diagnosticColorEnabled flags && messageFormat flags == FormatHuman
  }

emitDiagnosticNow :: Diagnostic -> IntState ()
emitDiagnosticNow diagnostic = do
  flags <- currentFlags <$> get
  let severity = diagnosticSeverity diagnostic
      allowed = case severity of
        SeverityError -> verbosity flags > Silent && showErrors flags
        SeverityWarning -> verbosity flags > Silent && showWarnings flags
        SeverityRemark -> remarkLevel flags /= RemarksOff
        SeverityDebug -> verbosity flags >= Verbose
        SeverityTrace -> verbosity flags >= Trace
        _ -> verbosity flags >= Normal
  when allowed $
    if messageFormat flags == FormatSARIF && aggregateSARIF flags
      then modify (\state -> state
        { diagnosticBuffer = diagnosticBuffer state ++ [diagnostic] })
      else liftIO $ hPutStrLn stderr
        (renderDiagnostic (diagnosticRenderOptions flags) Nothing diagnostic)

emitCompilerEvent :: Verbosity -> StageId -> EventKind -> String -> String
                  -> Maybe Double -> [(String, String)] -> IntState ()
emitCompilerEvent minLevel stage kind name msg duration fields = do
  flags <- currentFlags <$> get
  when (verbosity flags >= minLevel) $ do
    let rendered = renderCompilerEvent (diagnosticRenderOptions flags)
          (CompilerEvent kind stage name msg duration fields)
    when (not (Prelude.null rendered)) $ liftIO $ hPutStrLn stderr rendered

-- | Successful-build detail is useful independently of error expansion.
-- Detailed/explain mode requests these records at normal verbosity; verbose
-- mode requests them regardless of diagnostic detail.
emitDetailedCompilerEvent :: StageId -> EventKind -> String -> String
                          -> Maybe Double -> [(String, String)] -> IntState ()
emitDetailedCompilerEvent stage kind name msg duration fields = do
  flags <- currentFlags <$> get
  let enabled = verbosity flags >= Verbose
        || (verbosity flags >= Normal && diagnosticDetail flags >= DetailDetailed)
  when enabled $ emitCompilerEvent Normal stage kind name msg duration fields

runRegisteredPass :: PassId -> IntState a -> IntState a
runRegisteredPass ident action = case lookupPass ident of
  Nothing -> do
    emitDiagnosticNow $ addHelp "Register the pass in Compiler.Stage.allCompilerPasses."
      (mkDiagnostic "TLC-INTERNAL-0001" stageInternal SeverityError InternalDiagnostic
        SourceInteractive "unregistered compiler pass" (unPassId ident))
    modify (\state -> state
      { tcErrorCount = tcErrorCount state + 1
      , compilationBlocked = Just ("unregistered compiler pass: " ++ unPassId ident)
      })
    -- An unregistered pass is a compiler-programming error. Preserve the
    -- structured blocked state for diagnostics, but never execute unknown
    -- work. The poison result makes accidental consumption fail immediately.
    pure (error ("unregistered compiler pass result: " ++ unPassId ident))
  Just descriptor -> do
    flags <- currentFlags <$> get
    when (verbosity flags >= Trace) $
      emitCompilerEvent Trace (passStage descriptor) EventPassStarted
        (unPassId ident) ("starting " ++ passLabel descriptor) Nothing []
    started <- liftIO getCurrentTime
    result <- action
    finished <- liftIO getCurrentTime
    sourceState <- get
    let seconds = realToFrac (diffUTCTime finished started)
    let passFields =
          [("pass", unPassId ident)]
          ++ [("source", currentSourceFile sourceState) | not (Prelude.null (currentSourceFile sourceState))]
          ++ [ ("status", show (passStatus descriptor))
             , ("kind", show (operationKind descriptor))
             , ("owner", passOwner descriptor)
             , ("inputs", renderContracts (operationInputs descriptor))
             , ("outputs", renderContracts (operationOutputs descriptor))
             , ("predecessors", renderPredecessors (operationPredecessors descriptor))
             ]
        isLibraryPass = "lib/" `Data.List.isPrefixOf` currentSourceFile sourceState
    when (verbosity flags >= Verbose
          || (verbosity flags >= Normal && diagnosticDetail flags >= DetailDetailed
              && not isLibraryPass)) $
      emitCompilerEvent Normal (passStage descriptor) EventPassFinished
        (unPassId ident) ("finished " ++ passLabel descriptor) (Just seconds)
        passFields
    pure result
  where
    renderContracts = Data.List.intercalate "," . Prelude.map unContractId
    renderPredecessors = Data.List.intercalate "," . Prelude.map unPassId

-- | Output a compiler progress/status message at a given verbosity threshold.
compilerMsg :: Verbosity -> String -> IntState ()
compilerMsg minLevel msg = do
    emitCompilerEvent minLevel stageDriver EventProgress "compiler" msg Nothing []

-- | T2.10: find which loaded module (if any) publicly declared a name.
-- Used by the orphan-instance check: an instance for Structure(T) is legal
-- only when declared in the module defining the Structure or the module
-- defining the head type T.
moduleDeclaring :: Name -> HashMap String ModuleEnv -> Maybe String
moduleDeclaring nm mods =
    case [k | (k, menv) <- Map.toList mods, Set.member nm (publicNames menv)] of
      (k:_) -> Just k
      []    -> Nothing

-- | Emit a safety-pass diagnostic according to the configured policy.
-- PolicyError bumps tcErrorCount AND logs to the error channel, so the
-- pipeline-halt check in runPhase1Passes / runPhase2Passes picks it up.
-- PolicyWarn logs a warning but does not contribute to halt state.
-- PolicyOff is a silent no-op (saves the work of formatting the message).
emitSafety :: SafetyPolicy -> LogPayload -> IntState ()
emitSafety PolicyOff   _   = pure ()
emitSafety PolicyWarn  lpl = lift (Log.logWarning (withSeverity SeverityWarning lpl))
emitSafety PolicyError lpl = do
    lift (Log.logError (withSeverity SeverityError lpl))
    modify (\s -> s { tcErrorCount = tcErrorCount s + 1 })

-- lifted versions of the IOLogger monad functions
logError :: LogPayload -> IntState ()
logError    = lift . Log.logError . withSeverity SeverityError
logWarning :: LogPayload -> IntState ()
logWarning  = lift . Log.logWarning . withSeverity SeverityWarning
logInfo :: LogPayload -> IntState ()
logInfo     = lift . Log.logInfo . withSeverity SeverityNote
logVerbose :: LogPayload -> IntState ()
logVerbose  = lift . Log.logVerbose . withSeverity SeverityRemark
logDebug :: LogPayload -> IntState ()
logDebug    = lift . Log.logDebug . withSeverity SeverityDebug
logTrace :: LogPayload -> IntState ()
logTrace    = lift . Log.logTrace . withSeverity SeverityTrace

showAllLogsWSource :: IntState ()
showAllLogsWSource = do
    st <- get
    let src = currentSource st
    let srcMap = loadedSources st
    lift (Logs.showAllLogsWSourceMap srcMap src)

clearAllLogs :: IntState ()
clearAllLogs = lift Log.clearAllLogs    

getAllLogs :: IntState (Seq (LogMessage LogPayload))
getAllLogs = lift Log.getAllLogs

showAllLogs :: IntState ()
showAllLogs = State.getAllLogs >>= \logs -> liftIO (mapM_ (putStrLn . ppr) logs)

-- Acquire once per host session; reset/rollback preserves this operational supply.
getSourceSession :: IntState SourceSession
getSourceSession = do
  state <- get
  case inputSourceSession state of
    Just session -> pure session
    Nothing -> do
      session <- liftIO newSourceSession
      modify (\s -> s { inputSourceSession = Just session })
      pure session
