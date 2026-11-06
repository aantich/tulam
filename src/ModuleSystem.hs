{-# LANGUAGE OverloadedStrings #-}

-- | Module system for tulam: path resolution, dependency graph, cycle detection,
-- and shared module loading functions.
module ModuleSystem
    ( resolveModulePath
    , buildDependencyGraph
    , topologicalSort
    , detectCycles
    , extractDependencies
    , extractModuleKey
    , extractImports
    , filterVisibleNames
    , extractPrivateNames
    , extractModulePath
    , extractExports
    , ModuleInfo(..)
    , ModuleGraph
    , modPathToKey
    , defaultLibPaths
    -- Shared loading functions (M2: single source of truth)
    , loadFileQuiet
    , loadFileQuietSnapshot
    , loadFileWithCache
    , loadModuleTree
    , resolveAllDeps
    , resolveAllDepSnapshots
    , reportSourceAcquisitionProblem
    , runParseOnly
    , SnapshotParseProblem(..)
    , runParseSnapshot
    , runModulePasses
    , runPhase1Passes
    , runPhase2Passes
    , loadResolvedModules
    , loadResolvedSnapshots
    , sliceModuleEnvironment
    , CompiledModule(..)
    , baseModulePath
    , preludeModulePath
    ) where

import Surface (Name, ModulePath, Expr(..), ImportSpec(..), Lambda(..), Var(..))
import State
import Compiler.Stage (PassId(..))
import Compiler.Source.Snapshot
import Compiler.Source.Provider (SourceSession, newSourceSession, acquireSessionDiskSnapshot)
import Compiler.Input
  ( PackageId(..), SourceAcquisitionProblem(..), SourceOwnership(..)
  , SourceRootId(..)
  )
import Pipeline (afterparserPass, actionDesugarPass, stringLiteralDesugarPass, buildEnvPass, recordDesugarPass, timedPass)
import CaseOptimization (caseOptimizationPass, checkSealedExhaustiveness, positivityCheckPass, terminationCheckPass, coverageCheckPass)
import Parser (parseWholeFile, parseErrorSourceInfo, parseErrorMessage)
import Logs
import TypeCheck (typeCheckPass, typeAnnotatePass)
import TypeElaborate (typeElaboratePass)

import Control.Monad.IO.Class (liftIO)
import Control.Monad (forM, when)
import Control.Monad.Trans.State.Strict (get, put, modify, evalStateT, execStateT)
import Control.Monad.Trans.Except (ExceptT, runExceptT, throwE)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.FilePath
  ((</>), joinPath, normalise, splitDirectories, takeDirectory, takeFileName)
import System.Directory (doesFileExist)
import Data.HashMap.Strict as Map
import qualified Data.Set as Set
import Data.List (intercalate, nub)

import Util.IOLogger (initLogState)
import Interface
    ( ModuleCache(..), StdlibCache(..), StdlibModule(..)
    , writeModuleCache, loadCacheIfFresh, writeStdlibCache
    , loadStdlibCacheIfFresh, stdlibCacheMatchesInputs
    , hashSource, toCachePath, ensureCacheDir
    , cacheVersion
    )

-- | Module tree entry points
baseModulePath :: FilePath
baseModulePath = "lib/Base.tl"

preludeModulePath :: FilePath
preludeModulePath = "lib/Prelude.tl"

-- | Information about a loaded module
data ModuleInfo = ModuleInfo
    { modPath       :: ModulePath           -- ^ Qualified module path
    , modFilePath   :: FilePath             -- ^ Absolute file path on disk
    , modImports    :: [(ModulePath, ImportSpec, Maybe Name)]  -- ^ Imports (path, spec, target)
    , modExports    :: [(ModulePath, Maybe [Name])]            -- ^ Re-exports
    , modPublicNames  :: [Name]             -- ^ Public names (default visibility)
    , modPrivateNames :: [Name]             -- ^ Private names
    , modIsLoaded   :: Bool                 -- ^ Has been fully loaded
    } deriving (Show)

-- | Dependency graph: module path -> list of imported module paths
type ModuleGraph = HashMap String [String]

-- | Default library search paths
defaultLibPaths :: [FilePath]
defaultLibPaths = ["lib/"]

-- | Resolve a module path to a file path, trying each search directory.
-- Returns the first existing file path found, or Nothing.
resolveModulePath :: [FilePath] -> ModulePath -> IO (Maybe FilePath)
resolveModulePath searchPaths modName = go searchPaths
  where
    relPath = joinPath modName ++ ".tl"
    go [] = return Nothing
    go (dir:dirs) = do
        let fullPath = dir </> relPath
        exists <- doesFileExist fullPath
        if exists then return (Just fullPath)
        else go dirs

-- | Extract the module key from parsed expressions (from ModuleDecl).
-- Returns the module name as a dot-separated string, or Nothing if no ModuleDecl found.
extractModuleKey :: [Expr] -> Maybe String
extractModuleKey [] = Nothing
extractModuleKey (ModuleDecl path : _) = Just (modPathToKey path)
extractModuleKey (_ : rest) = extractModuleKey rest

-- | Extract all tulam module dependencies from parsed expressions.
-- Includes imports, opens, and exports (re-exports are dependencies too).
-- Skips target-specific imports (those with Just target).
extractDependencies :: [Expr] -> [ModulePath]
extractDependencies = nub . go
  where
    go [] = []
    go (Import path _ Nothing : rest) = path : go rest     -- tulam import (no target)
    go (Import _ _ (Just _) : rest) = go rest               -- target import, skip
    go (Open path : rest) = path : go rest                   -- open = import + re-export
    go (Export path _ : rest) = path : go rest               -- re-exports are deps
    go (_ : rest) = go rest

-- | Extract the module path from parsed expressions (from ModuleDecl).
extractModulePath :: [Expr] -> ModulePath
extractModulePath [] = []
extractModulePath (ModuleDecl path : _) = path
extractModulePath (_ : rest) = extractModulePath rest

-- | Extract export declarations from parsed expressions.
extractExports :: [Expr] -> [(ModulePath, Maybe [Name])]
extractExports [] = []
extractExports (Export path names : rest) = (path, names) : extractExports rest
extractExports (_ : rest) = extractExports rest

-- | Extract names declared as private. Looks at PrivateDecl wrappers
-- and extracts the inner declaration's name.
extractPrivateNames :: [Expr] -> Set.Set Name
extractPrivateNames = Set.fromList . concatMap go
  where
    go (PrivateDecl inner) = declNames inner
    go _ = []
    declNames (Function lam) = [lamName lam]
    declNames (SumType lam) = lamName lam : consNames (body lam)
    declNames (Structure lam _) = [lamName lam]
    declNames (Primitive lam) = [lamName lam]
    declNames (Action lam) = [lamName lam]
    declNames _ = []
    consNames (Constructors cs) = Prelude.map lamName cs
    consNames _ = []

-- | Extract module imports from a list of parsed top-level expressions.
extractImports :: [Expr] -> [(ModulePath, ImportSpec, Maybe Name)]
extractImports [] = []
extractImports (Import path spec tgt : rest) = (path, spec, tgt) : extractImports rest
extractImports (Open path : rest) = (path, ImportAll, Nothing) : extractImports rest
extractImports (_ : rest) = extractImports rest

-- | Build a dependency graph from a map of module paths to their expressions.
buildDependencyGraph :: HashMap String [Expr] -> ModuleGraph
buildDependencyGraph modules = Map.mapWithKey (\_ exprs ->
    nub [modPathToKey path | (path, _, Nothing) <- extractImports exprs]
    ) modules

-- | Convert a module path to a graph key
modPathToKey :: ModulePath -> String
modPathToKey = intercalate "."

-- | Detect cycles in the dependency graph. Returns Nothing if acyclic,
-- or Just the cycle (list of module names) if a cycle exists.
detectCycles :: ModuleGraph -> Maybe [String]
detectCycles graph = go (Map.keys graph) [] []
  where
    go [] _ _ = Nothing
    go (node:rest) visited stack
        | node `elem` stack = Just (dropWhile (/= node) stack ++ [node])
        | node `elem` visited = go rest visited stack
        | otherwise = case dfs node (node : stack) of
            Just cycle -> Just cycle
            Nothing -> go rest (node : visited) stack
    dfs node stack =
        let deps = maybe [] id (Map.lookup node graph)
        in goNeighbors deps stack
    goNeighbors [] _ = Nothing
    goNeighbors (dep:deps) stack
        | dep `elem` stack = Just (dropWhile (/= dep) stack ++ [dep])
        | otherwise = case dfs dep (dep : stack) of
            Just cycle -> Just cycle
            Nothing -> goNeighbors deps stack

-- | Topological sort of the dependency graph (Kahn's algorithm).
-- Returns Left if cycles detected, Right with sorted order otherwise.
topologicalSort :: ModuleGraph -> Either [String] [String]
topologicalSort graph =
    case detectCycles graph of
        Just cycle -> Left cycle
        Nothing -> Right (reverse $ go initQueue Map.empty [])
  where
    -- In-degree count for each node
    allNodes = nub $ Map.keys graph ++ concat (Map.elems graph)
    inDegrees = Prelude.foldl (\m node ->
        let deps = maybe [] id (Map.lookup node graph)
        in Prelude.foldl (\m' dep -> Map.insertWith (+) dep (1::Int) m') m deps
        ) (Map.fromList [(n, 0::Int) | n <- allNodes]) allNodes
    -- Start with nodes that have in-degree 0
    initQueue = [n | (n, d) <- Map.toList inDegrees, d == 0]
    -- Process queue
    go [] _ result = result
    go (node:queue) processed result =
        if Map.member node processed then go queue processed result
        else
            let deps = maybe [] id (Map.lookup node graph)
                processed' = Map.insert node () processed
                -- Find newly unblocked nodes
                newQueue = [dep | dep <- deps, allDepsProcessed dep processed']
            in go (queue ++ newQueue) processed' (node : result)
    allDepsProcessed node processed =
        let incomingFrom = [src | (src, dsts) <- Map.toList graph, node `elem` dsts]
        in Prelude.all (\src -> Map.member src processed) incomingFrom

--------------------------------------------------------------------------------
-- Module visibility enforcement (M3)
--------------------------------------------------------------------------------

-- | Filter which names from a module are visible based on an ImportSpec.
-- Given a module's public names and an import spec, returns the visible names.
filterVisibleNames :: Set.Set Name -> ImportSpec -> Set.Set Name
filterVisibleNames publicNames ImportAll = publicNames
filterVisibleNames publicNames (ImportOnly names) =
    Set.intersection publicNames (Set.fromList names)
filterVisibleNames publicNames (ImportHiding names) =
    Set.difference publicNames (Set.fromList names)
filterVisibleNames publicNames (ImportAs _) = publicNames  -- qualified access handled separately

-- | Get the visible names from a loaded module, respecting import spec.
-- Private names are never visible to other modules.
getModuleVisibleNames :: String -> ImportSpec -> HashMap String ModuleEnv -> Set.Set Name
getModuleVisibleNames modKey spec loadedMods =
    case Map.lookup modKey loadedMods of
        Nothing   -> Set.empty
        Just menv -> filterVisibleNames (publicNames menv) spec

--------------------------------------------------------------------------------
-- Shared module loading functions (M2: single source of truth)
--------------------------------------------------------------------------------

-- | Result of compiling a single module.
data CompiledModule = CompiledModule
    { cmModuleKey   :: String           -- ^ e.g. "Algebra.Eq" or file path
    , cmModulePath  :: ModulePath       -- ^ e.g. ["Algebra", "Eq"]
    , cmPublicNames :: Set.Set Name     -- ^ names visible to downstream modules
    , cmPrivateNames :: Set.Set Name    -- ^ names hidden from downstream modules
    , cmImports     :: [(ModulePath, ImportSpec, Maybe Name)]
    , cmExports     :: [(ModulePath, Maybe [Name])]
    } deriving (Show)

-- | Run all module passes through closed Stage-R on the current parsedModule.
-- Assumes parsedModule is already populated with this module's expressions.
-- Executable runtime core is created later from an explicit artifact plan.
runModulePasses :: IntState ()
runModulePasses = do
    -- Reset the compilation-error counter once per module. Safety passes (in
    -- Phase 1) and the type checker (Phase 2) both bump this; we want them to
    -- share state so a Phase-1 failure halts before Phase 2 starts.
    modify (\s -> s { tcErrorCount = 0 })
    runPhase1Passes
    flushLogs
    -- If safety passes (positivity/coverage/sealed) emitted errors under
    -- PolicyError, halt before running the type checker.
    st1 <- get
    let phase1Errors = tcErrorCount st1
    if phase1Errors > 0 && strictTypes (currentFlags st1)
      then do
        modify (\s -> s { compilationBlocked = Just
          (show phase1Errors ++ " safety error(s) in " ++ currentSourceFile s) })
        compilerMsg Errors $ "[safety] " ++ show phase1Errors
             ++ " safety error(s) found. Halting compilation (strict mode)."
      else runPhase2Passes

-- | Phase 1: Parse through case optimization (Passes 0-2).
-- Builds the environment but does NOT type-check or generate CLM.
-- Used in two-phase compilation: all modules run Phase 1 first.
runPhase1Passes :: IntState ()
runPhase1Passes = do
    timedPass (PassId "desugar.surface") afterparserPass
    flushLogs
    timedPass (PassId "desugar.strings") stringLiteralDesugarPass
    flushLogs
    timedPass (PassId "desugar.actions") actionDesugarPass
    flushLogs
    timedPass (PassId "environment.build") buildEnvPass
    flushLogs
    timedPass (PassId "desugar.records") recordDesugarPass
    flushLogs
    timedPass (PassId "cases.optimize") caseOptimizationPass
    timedPass (PassId "safety.sealed") checkSealedExhaustiveness
    timedPass (PassId "safety.positivity") positivityCheckPass
    timedPass (PassId "safety.coverage") coverageCheckPass
    flushLogs

-- | Phase 2: type checking and closed Stage-R construction.
-- Assumes Phase 1 has run and currentEnvironment is fully populated.
runPhase2Passes :: IntState ()
runPhase2Passes = do
    -- NOTE: tcErrorCount is reset in runModulePasses, not here. Safety passes
    -- in Phase 1 share the counter so their failures halt before Phase 2.
    -- Conversion transparency must be known before the checker asks whether
    -- two types are definitionally equal.
    timedPass (PassId "safety.termination") terminationCheckPass
    flushLogs
    timedPass (PassId "types.annotate") typeAnnotatePass
    timedPass (PassId "types.check") typeCheckPass
    flushLogs
    -- Strict checking is the gate into Stage-R. Invalid declarations must
    -- never be elaborated, finalized as checked, cached, or reach artifacts.
    st <- get
    let moduleErrors = tcErrorCount st
    let shouldHalt = strictTypes (currentFlags st) && moduleErrors > 0
    if shouldHalt
      then do
        modify (\s -> s { compilationBlocked = Just
          (show moduleErrors ++ " type error(s) in " ++ currentSourceFile s) })
        compilerMsg Errors $ "[TC] " ++ show moduleErrors
             ++ " type error(s) found. Halting compilation (strict mode)."
      else do
        timedPass (PassId "types.elaborate") typeElaboratePass
        flushLogs

-- | Finalize a compiled module: compute public/private names, build ModuleEnv,
-- enforce visibility, and write cache if applicable.
finalizeModule :: Bool -> String -> T.Text -> Set.Set Name -> HashMap String ModuleEnv
               -> [Expr] -> IntState CompiledModule
finalizeModule allowCache nm fileText moduleNames _prevLoadedMods exprs = do
    st' <- get
    let privDeclNames = extractPrivateNames exprs
    let pubNames = Set.difference moduleNames privDeclNames
    let privNames = Set.intersection moduleNames privDeclNames
    let modPath = extractModulePath exprs
    let imports = extractImports exprs
    let exports = extractExports exprs
    let modKey = case modPath of
            [] -> nm
            path -> modPathToKey path
    -- Use CURRENT loadedModules (not stale Phase 1 snapshot) so all previously
    -- finalized modules are visible
    let currentLoaded = loadedModules (currentModuleEnv st')
    let menv = ModuleEnv
            { moduleName = modPath
            , publicNames = pubNames
            , privateNames = privNames
            , moduleImports = imports
            , moduleExports = exports
            , loadedModules = Map.insert modKey
                (ModuleEnv modPath pubNames privNames imports exports Map.empty)
                currentLoaded
            }
    let env' = if Set.null privNames
            then currentEnvironment st'
            else removeNames privNames (currentEnvironment st')
    put $ st' { currentEnvironment = env'
              , currentModuleEnv = menv
              }
    -- Record source hash for dependency tracking
    let srcHash = hashSource fileText
    modify (\s -> s { moduleSourceHashes = Map.insert modKey srcHash (moduleSourceHashes s) })
    -- Write module cache for modules with proper module declarations only
    case (allowCache, modPath) of
        (False, _) -> return ()
        (_, []) -> return ()
        (_, _)  -> do
            st'' <- get
            let depModKeys = [modPathToKey dp | (dp, _, Nothing) <- imports]
            let depsHashes = [(dk, h) | dk <- depModKeys
                                      , Just h <- [Map.lookup dk (moduleSourceHashes st'')]]
            let envSlice = sliceModuleEnvironment exprs pubNames
                    (currentEnvironment st'')
            liftIO $ writeModuleCache ModuleCache
                { mcVersion     = cacheVersion
                , mcModuleKey   = modKey
                , mcSourceHash  = srcHash
                , mcDepsHashes  = depsHashes
                , mcEnvironment = envSlice
                }
    return $ CompiledModule modKey modPath pubNames privNames imports exports

-- | Restrict global target registries to declarations owned by this module.
-- Target registries are keyed separately from ordinary public names, so the
-- general environment slicer cannot infer their ownership from 'pubNames'.
sliceModuleEnvironment :: [Expr] -> Set.Set Name -> Environment -> Environment
sliceModuleEnvironment exprs keepNames env =
    publicSlice
        { targetImports =
            [ entry
            | entry <- targetImports env
            , entry `Prelude.elem` ownedTargetImports
            ]
        , targetInstances = sliceTargetMap ownedInstances (targetInstances env)
        , targetHandlers = sliceTargetMap ownedHandlers (targetHandlers env)
        , targetExterns = sliceTargetMap ownedExterns (targetExterns env)
        -- Evidence heads are keyed by structure (Eq\0Int), while method
        -- implementations are keyed by member (==\0Int). Preserve ownership
        -- from the source instance declarations rather than guessing from
        -- public names.
        , evidenceDecls = Map.filterWithKey
            (\evidenceKey _ -> Set.member evidenceKey ownedEvidenceHeads)
            (evidenceDecls env)
        -- A repr edge is owned by the module containing the declaration, not
        -- by the module that originally declared its user type. For example,
        -- Utf8 owns `repr String as Utf8` even though String is imported.
        , reprMap = Map.mapMaybeWithKey sliceOwnedReprs (reprMap env)
        -- Private helpers cannot participate in source lookup, but checked
        -- public bodies may call them. Preserve only their non-source-visible
        -- implementation forms for artifact reachability.
        , topLambdasElab = keepPrivateImplementations
            (topLambdasElab publicSlice) (topLambdasElab env)
        , topLambdasR = keepPrivateImplementations
            (topLambdasR publicSlice) (topLambdasR env)
        , topLambdaBinderInfo = keepPrivateImplementations
            (topLambdaBinderInfo publicSlice) (topLambdaBinderInfo env)
        }
  where
    publicSlice = sliceEnvironment keepNames env
    targetBlocks = [(target, declarations) | TargetBlock target declarations <- exprs]
    ownedTargetImports =
        [(path, target) | Import path _ (Just target) <- exprs]
    ownedInstances = Map.fromListWith Set.union
        [ (target, Set.fromList (instanceKeys declarations))
        | (target, declarations) <- targetBlocks
        ]
    ownedHandlers = Map.fromListWith Set.union
        [ (target, Set.fromList
            [handlerName | HandlerDecl handlerName _ _ _ _ <- declarations])
        | (target, declarations) <- targetBlocks
        ]
    ownedExterns = Map.fromListWith Set.union
        [ (target, Set.fromList
            [funcName | ExternFunc funcName _ _ _ <- declarations])
        | (target, declarations) <- targetBlocks
        ]
    ownedEvidenceHeads = Set.fromList
        [ mkEvidenceHeadKey structureName typeArgs tag
        | declaration <- exprs
        , Instance structureName tag typeArgs _ _ <- publicDeclaration declaration
        ]
    ownedReprEdges = Set.fromList
        [ (semanticTypeKey userType, semanticTypeKey storageType)
        | declaration <- exprs
        , Repr userType storageType _ _ _ <- publicDeclaration declaration
        ]
    sliceOwnedReprs userType candidates =
        let owned = Prelude.filter
              (\evidence -> Set.member
                (userType, reprStorageType evidence) ownedReprEdges)
              candidates
        in if Prelude.null owned then Nothing else Just owned
    privateImplementationNames = extractPrivateNames exprs
    keepPrivateImplementations publicEntries allEntries = Map.union
        (Map.filterWithKey
          (\name' _ -> Set.member name' privateImplementationNames)
          allEntries)
        publicEntries
    publicDeclaration (PrivateDecl _) = []
    publicDeclaration declaration = [declaration]
    instanceKeys declarations =
        [ mkInstanceKey methodName (Prelude.map semanticTypeKey typeArgs) tag
        | Instance _ tag typeArgs implementations _ <- declarations
        , methodName <- implementationNames implementations
        ]
    implementationNames implementations =
        [lamName lam | Function lam <- implementations]
        ++ [valueName | Value (Var valueName _ _) _ <- implementations]

sliceTargetMap :: HashMap Name (Set.Set Name)
               -> HashMap Name (NameMap value)
               -> HashMap Name (NameMap value)
sliceTargetMap ownership = Map.mapMaybeWithKey $ \target declarations -> do
    names <- Map.lookup target ownership
    let owned = Map.filterWithKey (\declaration _ -> Set.member declaration names)
            declarations
    if Map.null owned then Nothing else Just owned

-- | Two-phase file loading for a single file.
-- Phase 1 (env build + case opt) then immediately Phase 2 (TC + CLM).
-- Used for shell :load and test-program loading (single files on an existing env).
loadFileQuiet :: String -> IntState ()
loadFileQuiet nm = do
    loadFileQuietPhase1 nm
    runModulePhase2 nm

loadFileQuietSnapshot :: DocumentSnapshot -> IntState ()
loadFileQuietSnapshot document = do
    loadFileQuietPhase1Snapshot document
    runModulePhase2 (sourceLocatorDisplayName (snapshotLocator document))

-- | Phase 1 only version of loadFileQuiet.
-- Runs Passes 0-2 (desugar, env build, case opt) but NOT type checking or CLM.
-- Saves the parsedModule to moduleParsedExprs for Phase 2 retrieval.
-- Does NOT call finalizeModule (deferred to Phase 2).
loadFileQuietPhase1 :: String -> IntState ()
loadFileQuietPhase1 nm = do
    session <- getSourceSession
    acquired <- liftIO (acquireModuleSnapshot session (documentRoleForPath nm) nm)
    case acquired of
      Left problem -> reportSourceAcquisitionProblem problem
      Right document -> loadFileQuietPhase1Snapshot document

loadFileQuietPhase1Snapshot :: DocumentSnapshot -> IntState ()
loadFileQuietPhase1Snapshot document = do
    let nm = sourceLocatorDisplayName (snapshotLocator document)
    st <- get
    let prevParsedModule = parsedModule st
    decoded <- decodeSnapshotForCompilation document
    case decoded of
      Nothing -> pure ()
      Just fileText -> do
        let srcs = Map.insert nm fileText (loadedSources st)
        put $ st
          { parsedModule = []
          , currentSource = fileText
          , currentSourceFile = nm
          , loadedSources = srcs
          }
        emitDetailedCompilerEvent stageModule EventProgress nm
          ("compiling module source " ++ nm) Nothing [("source", nm)]
        res <- timedPass (PassId "parse") (parseWholeFile fileText nm)
        st2 <- get
        -- Snapshot names before this module's phase 1.
        let namesBefore = allEnvNames (currentEnvironment st2)
            prevLoadedMods = loadedModules (currentModuleEnv st2)
        put $ st2
          { currentSource = fileText
          , currentSourceFile = nm
          , currentModuleEnv = emptyModuleEnv { loadedModules = prevLoadedMods }
          }
        case res of
          Left err -> do
            modify (\s -> s
              { parsedModule = prevParsedModule
              , tcErrorCount = tcErrorCount s + 1
              , compilationBlocked = Just ("parse failed in " ++ nm)
              })
            emitDiagnosticNow $ addHelp
              "Correct the highlighted syntax and run the command again."
              (mkDiagnostic "TLC-PARSE-0001" stageParser SeverityError SyntaxDiagnostic
                (parseErrorSourceInfo err) "could not parse source file"
                (parseErrorMessage err))
          Right _exprs -> do
            runPhase1Passes
            st' <- get
            let thisModuleParsed = parsedModule st'
                moduleNames = Set.difference
                  (allEnvNames (currentEnvironment st')) namesBefore
            modify (\s -> s { moduleParsedExprs =
              Map.insert nm (thisModuleParsed, moduleNames, prevLoadedMods)
                (moduleParsedExprs s) })
            let allParsed = thisModuleParsed ++ prevParsedModule
            modify (\s -> s { parsedModule = allParsed })
            emitDetailedCompilerEvent stageModule EventSummary nm
              ("finished module front end phase 1 for " ++ nm) Nothing
              [("source", nm), ("declarations", show (Prelude.length thisModuleParsed))]

-- | Run Phase 2 (TC + CLM) for a module that already went through Phase 1.
-- Restores parsedModule from moduleParsedExprs, runs type checking and CLM,
-- then finalizes the module.
runModulePhase2 :: String -> IntState ()
runModulePhase2 nm = do
    st <- get
    case Map.lookup nm (moduleParsedExprs st) of
        Nothing -> return ()  -- Module not found (maybe cached or parse error)
        Just (savedParsed, moduleNames, savedPrevLoadedMods) -> do
            -- Save current parsedModule and restore this module's
            let prevParsedModule = parsedModule st
            -- Load file text for finalize
            let fileText = case Map.lookup nm (loadedSources st) of
                    Just t  -> t
                    Nothing -> ""
            let priorErrors = tcErrorCount st
                priorBlock = compilationBlocked st
            put $ st { parsedModule = savedParsed
                     , currentSource = fileText
                     , currentSourceFile = nm
                     , tcErrorCount = 0
                     , compilationBlocked = Nothing
                     }
            let exprs = Prelude.map fst savedParsed
            -- Phase 1 has already built the complete semantic environment for
            -- every source module, including legal mutually dependent groups.
            -- Phase 2 therefore checks every module directly; waiting for
            -- interface finalization here would create an unchecked-cache path.
            runPhase2Passes
            checked <- get
            let moduleErrors = tcErrorCount checked
                moduleBlock = compilationBlocked checked
                moduleSucceeded = moduleErrors == 0 && moduleBlock == Nothing
                localFailure = case moduleBlock of
                  Just reason -> Just reason
                  Nothing | moduleErrors > 0 ->
                    Just (show moduleErrors ++ " type error(s) in " ++ nm)
                  Nothing -> Nothing
                combinedBlock = case priorBlock of
                  Just reason -> Just reason
                  Nothing -> localFailure
            -- Finalization still records ownership so later diagnostics can
            -- resolve names, but only checked modules publish cache entries.
            compiledModule <- finalizeModule moduleSucceeded nm fileText
              moduleNames savedPrevLoadedMods exprs
            modify (\s -> s
              { tcErrorCount = priorErrors + moduleErrors
              , compilationBlocked = combinedBlock
              })
            when moduleSucceeded $
              emitDetailedCompilerEvent stageModule EventSummary nm
                ("checked and elaborated module " ++ nm ++ " successfully") Nothing
                [("source", nm),
                 ("cache", toCachePath (cmModuleKey compiledModule))]
            st' <- get
            let allParsed = parsedModule st' ++ prevParsedModule
            modify (\s -> s { parsedModule = allParsed })

-- | Load a module from cache if fresh, otherwise compile from source and cache.
-- Returns True for a cache restoration and False for source compilation.
loadFileWithCache :: String -> String -> IntState Bool
loadFileWithCache modKey filePath = do
    session <- getSourceSession
    acquired <- liftIO (acquireModuleSnapshot session (documentRoleForPath filePath) filePath)
    case acquired of
      Left problem -> reportSourceAcquisitionProblem problem >> pure False
      Right document -> loadFileWithCacheSnapshot modKey document

loadFileWithCacheSnapshot :: String -> DocumentSnapshot -> IntState Bool
loadFileWithCacheSnapshot modKey document = do
    let filePath = sourceLocatorDisplayName (snapshotLocator document)
    decoded <- decodeSnapshotForCompilation document
    let srcHash = snapshotContentHash document
    -- Pass all known module source hashes for dependency freshness checking
    st0 <- get
    mCache <- liftIO $ loadCacheIfFresh modKey srcHash (moduleSourceHashes st0)
    case decoded of
      Nothing -> pure False
      Just _ -> case mCache of
        Just mc -> do
            emitDetailedCompilerEvent stageModule EventCache modKey
              ("restored module " ++ modKey ++ " from cache") Nothing
              [("source", filePath), ("cache", toCachePath modKey), ("result", "hit")]
            -- Cache hit: merge cached environment slice directly
            modify (\s -> s {
                currentEnvironment = mergeEnvironment (currentEnvironment s) (mcEnvironment mc),
                -- Record source hash so downstream modules can track this as a dep
                moduleSourceHashes = Map.insert modKey srcHash (moduleSourceHashes s)
            })
            -- Also register in loadedModules so downstream visibility queries work
            st <- get
            let prevLoadedMods = loadedModules (currentModuleEnv st)
            let pubNames = allEnvNames (mcEnvironment mc)
            let menv = (currentModuleEnv st) {
                    loadedModules = Map.insert modKey
                        (ModuleEnv [] pubNames Set.empty [] [] Map.empty)
                        prevLoadedMods
                }
            put $ st { currentModuleEnv = menv }
            return True
        Nothing -> do
            -- Cache miss: full compile (loadFileQuiet writes cache + records hash)
            emitDetailedCompilerEvent stageModule EventCache modKey
              ("cache miss for module " ++ modKey ++ "; compiling source") Nothing
              [("source", filePath), ("cache", toCachePath modKey), ("result", "miss")]
            loadFileQuietSnapshot document
            return False

-- | Load a module tree starting from an entry file.
-- Uses two-phase compilation: Phase 1 (env build) for ALL modules first,
-- then Phase 2 (TC + CLM) for ALL modules. This ensures the type checker
-- sees the complete global environment including definitions from later modules.
loadModuleTree :: FilePath -> IntState ()
loadModuleTree entryFile = do
    st <- get
    let cleanStart = Set.null (allEnvNames (currentEnvironment st))
          && Map.null (loadedModules (currentModuleEnv st))
          && Map.null (moduleSourceHashes st)
        canUseSnapshot = cleanStart
          && takeFileName entryFile == "Base.tl"
          && takeFileName (takeDirectory entryFile) == "lib"
        searchPaths = libSearchPaths st
    liftIO ensureCacheDir
    resolvedPrelude <- liftIO $ resolveModulePath searchPaths ["Prelude"]
    let preludeFile = maybe preludeModulePath normalise resolvedPrelude
    session <- getSourceSession
    preludeAcquired <- liftIO (acquireModuleSnapshot session RoleStandardLibraryModule preludeFile)
    case preludeAcquired of
      Left problem -> reportSourceAcquisitionProblem problem
      Right preludeDocument -> loadModuleTreeAfterPrelude
        searchPaths entryFile canUseSnapshot preludeDocument

loadModuleTreeAfterPrelude
    :: [FilePath]
    -> FilePath
    -> Bool
    -> DocumentSnapshot
    -> IntState ()
loadModuleTreeAfterPrelude searchPaths entryFile canUseSnapshot preludeDocument = do
    session <- getSourceSession
    resolved <- liftIO $ resolveLibraryDepSnapshots session searchPaths Set.empty [entryFile]
    case resolved of
      Left problem -> reportSourceAcquisitionProblem problem
      Right allModules -> loadModuleTreeAfterResolution
        canUseSnapshot preludeDocument allModules

loadModuleTreeAfterResolution
    :: Bool
    -> DocumentSnapshot
    -> [(String, DocumentSnapshot)]
    -> IntState ()
loadModuleTreeAfterResolution canUseSnapshot preludeDocument allModules = do
    candidateSnapshot <- if canUseSnapshot
        then liftIO loadStdlibCacheIfFresh
        else return Nothing
    snapshot <- case candidateSnapshot of
        Nothing -> return Nothing
        Just cache -> do
            inputRows <- liftIO $ mapM snapshotInputRow
              (("Prelude", preludeDocument) : allModules)
            matchesGraph <- liftIO $ stdlibCacheMatchesInputs inputRows cache
            return (if matchesGraph then Just cache else Nothing)
    case snapshot of
        Just cache -> restoreStdlibSnapshot cache
        Nothing -> loadModuleTreeFromSnapshots preludeDocument allModules canUseSnapshot

loadModuleTreeFromSnapshots
    :: DocumentSnapshot
    -> [(String, DocumentSnapshot)]
    -> Bool
    -> IntState ()
loadModuleTreeFromSnapshots preludeDocument allModules publishSnapshot = do
    -- Load prelude first (primitives, no dependencies) — full pipeline (no cross-deps)
    compilerMsg Normal "  Loading Prelude..."
    preludeRestored <- loadFileWithCacheSnapshot "Prelude" preludeDocument
    compilerMsg Normal "  Resolving module dependencies..."
    -- Cache validation must see the complete source graph before deciding any
    -- individual hit. In SCCs, checking incrementally by traversal order can
    -- otherwise mix a restored environment slice with the same source module.
    graphHashes <- liftIO $ forM allModules $ \(modKey, document) -> do
      pure (modKey, snapshotContentHash document)
    modify (\s -> s { moduleSourceHashes = Map.union
      (Map.fromList graphHashes) (moduleSourceHashes s) })
    compilerMsg Normal $ "  Loading " ++ show (length allModules) ++ " modules..."
    mapM_ (\(modKey, document) ->
      emitDetailedCompilerEvent stageModule EventProgress modKey
        ("discovered module " ++ modKey) Nothing
        [("source", sourceLocatorDisplayName (snapshotLocator document))]) allModules
    -- Phase 1: All modules through env build + case optimization
    -- After this, currentEnvironment has ALL types, constructors, lambdas, instances
    compilerMsg Normal "  Phase 1: Building environments..."
    phase1Modules <- loadAllModuleSnapshotsPhase1 allModules
    -- Phase 2: All modules through type checking + CLM generation
    -- TC now sees the complete global environment
    compilerMsg Normal "  Phase 2: Type checking & CLM..."
    mapM_ (\(_, document) -> do
        runModulePhase2 (sourceLocatorDisplayName (snapshotLocator document))
        ) phase1Modules
    afterPhase2 <- get
    let pendingModules = deferredTCModules afterPhase2
    when (not (Prelude.null pendingModules)) $ do
      let pendingNames = [name | (name, _, _) <- pendingModules]
      emitDiagnosticNow $ addHelp
        "Fix failed or missing imports; unchecked modules cannot enter an artifact."
        (mkDiagnostic "TLC-PIPE-0001" stageModule SeverityError
          GeneralDiagnostic SourceInteractive
          "module validation did not complete"
          ("Deferred modules: " ++ intercalate ", " pendingNames))
      modify (\s -> s
        { tcErrorCount = tcErrorCount s + 1
        , compilationBlocked = Just
            ("module validation incomplete: " ++ intercalate ", " pendingNames)
        })
    emitDetailedCompilerEvent stageModule EventSummary "standard-library"
      "standard library module load complete" Nothing
      [("modules", show (Prelude.length allModules + 1))
      , ("compiled", show (Prelude.length phase1Modules + if preludeRestored then 0 else 1))
      , ("restored", show (Prelude.length allModules - Prelude.length phase1Modules
          + if preludeRestored then 1 else 0))]
    when publishSnapshot $ do
      completed <- get
      when (tcErrorCount completed == 0
            && compilationBlocked completed == Nothing
            && Prelude.null (deferredTCModules completed)) $ do
        let moduleFiles = ("Prelude", preludeDocument) : allModules
        sourceEntries <- liftIO $ forM moduleFiles $ \(modKey, document) -> do
            let filePath = sourceLocatorDisplayName (snapshotLocator document)
            return (StdlibModule modKey filePath (snapshotContentHash document))
        liftIO $ writeStdlibCache StdlibCache
            { scVersion = cacheVersion
            , scModules = sourceEntries
            , scEnvironment = currentEnvironment completed
            , scModuleEnvironment = currentModuleEnv completed
            , scSourceHashes = Map.toList (moduleSourceHashes completed)
            }
        emitDetailedCompilerEvent stageModule EventCache "standard-library"
          "published aggregate standard library cache" Nothing
          [("cache", toCachePath "__stdlib__"), ("modules", show (Prelude.length moduleFiles))]
    compilerMsg Normal "  All modules loaded."

restoreStdlibSnapshot :: StdlibCache -> IntState ()
restoreStdlibSnapshot cache = do
    st <- get
    put $ st
      { currentEnvironment = scEnvironment cache
      , currentModuleEnv = scModuleEnvironment cache
      , moduleSourceHashes = Map.fromList (scSourceHashes cache)
      }
    let modules = scModules cache
        nonPrelude = Prelude.filter ((/= "Prelude") . smModuleKey) modules
    compilerMsg Normal "  Loading Prelude..."
    mapM_ emitRestored (Prelude.filter ((== "Prelude") . smModuleKey) modules)
    compilerMsg Normal "  Resolving module dependencies..."
    compilerMsg Normal $ "  Loading " ++ show (Prelude.length nonPrelude) ++ " modules..."
    mapM_ (\source -> emitDetailedCompilerEvent stageModule EventProgress
      (smModuleKey source) ("discovered module " ++ smModuleKey source) Nothing
      [("source", smFilePath source)]) nonPrelude
    compilerMsg Normal "  Phase 1: Building environments..."
    mapM_ emitRestored nonPrelude
    compilerMsg Normal "  Phase 2: Type checking & CLM..."
    emitDetailedCompilerEvent stageModule EventSummary "standard-library"
      "standard library module load complete" Nothing
      [("modules", show (Prelude.length modules)), ("compiled", "0")
      , ("restored", show (Prelude.length modules))
      , ("aggregateCache", toCachePath "__stdlib__")]
    compilerMsg Normal "  All modules loaded."
  where
    emitRestored source =
      emitDetailedCompilerEvent stageModule EventCache (smModuleKey source)
        ("restored module " ++ smModuleKey source ++ " from cache") Nothing
        [("source", smFilePath source), ("cache", toCachePath (smModuleKey source))
        , ("result", "aggregate-hit")]

-- | Load all modules through Phase 1 only (env build + case opt).
-- Returns the list of modules that need Phase 2 (excludes cache hits).
-- Cache hits go through full pipeline immediately since they don't need TC.
loadAllModulesPhase1 :: [(String, FilePath)] -> IntState [(String, FilePath)]
loadAllModulesPhase1 modules = do
    -- For each module: try cache first, otherwise run Phase 1 only
    phase2Needed <- mapM (\(modKey, filePath) -> do
        needsPhase2 <- loadFileWithCacheOrPhase1 modKey filePath
        return (if needsPhase2 then Just (modKey, filePath) else Nothing)
        ) modules
    return [m | Just m <- phase2Needed]

loadAllModuleSnapshotsPhase1
    :: [(String, DocumentSnapshot)]
    -> IntState [(String, DocumentSnapshot)]
loadAllModuleSnapshotsPhase1 modules = do
    phase2Needed <- mapM (\(modKey, document) -> do
        needsPhase2 <- loadFileWithCacheOrPhase1Snapshot modKey document
        pure (if needsPhase2 then Just (modKey, document) else Nothing)
        ) modules
    pure [module' | Just module' <- phase2Needed]

-- | Compile an already validated, dependency-first module plan. Project
-- discovery owns path resolution and graph diagnostics; this function keeps
-- the normal two-phase compiler invariant so every module sees the complete
-- Phase-1 environment before any module is checked or lowered. Project modules
-- intentionally bypass the legacy module-name-only cache until project and
-- dependency identity are part of cache keys (Phase 14).
loadResolvedModules :: [(String, FilePath)] -> IntState ()
loadResolvedModules modules = do
    mapM_ (\(modKey, filePath) ->
      emitDetailedCompilerEvent stageModule EventProgress modKey
        ("compiling planned project module " ++ modKey) Nothing
        [("source", filePath)]) modules
    mapM_ (loadFileQuietPhase1 . snd) modules
    mapM_ (runModulePhase2 . snd) modules
    emitDetailedCompilerEvent stageModule EventSummary "project-modules"
      "project module compilation complete" Nothing
      [("modules", show (Prelude.length modules))
      , ("compiled", show (Prelude.length modules))
      , ("restored", "0")]

-- | Compile a dependency-first plan from the exact immutable documents that
-- project acquisition published. No path is reopened after this boundary.
loadResolvedSnapshots :: [(String, DocumentSnapshot)] -> IntState ()
loadResolvedSnapshots modules = do
    mapM_ (\(modKey, document) ->
      emitDetailedCompilerEvent stageModule EventProgress modKey
        ("compiling published project module " ++ display document) Nothing
        [("source", display document)]) modules
    mapM_ (loadFileQuietPhase1Snapshot . snd) modules
    mapM_ (runModulePhase2 . display . snd) modules
    emitDetailedCompilerEvent stageModule EventSummary "project-modules"
      "published project module compilation complete" Nothing
      [("modules", show (Prelude.length modules))
      , ("compiled", show (Prelude.length modules))
      , ("restored", "0")]
  where
    display = sourceLocatorDisplayName . snapshotLocator

-- | Try to load from cache; if cache miss, run Phase 1 only.
-- Returns True if Phase 2 is still needed (cache miss), False if fully loaded from cache.
loadFileWithCacheOrPhase1 :: String -> String -> IntState Bool
loadFileWithCacheOrPhase1 modKey filePath = do
    session <- getSourceSession
    acquired <- liftIO (acquireModuleSnapshot session (documentRoleForPath filePath) filePath)
    case acquired of
      Left problem -> reportSourceAcquisitionProblem problem >> pure False
      Right document -> loadFileWithCacheOrPhase1Snapshot modKey document

loadFileWithCacheOrPhase1Snapshot :: String -> DocumentSnapshot -> IntState Bool
loadFileWithCacheOrPhase1Snapshot modKey document = do
    let filePath = sourceLocatorDisplayName (snapshotLocator document)
    decoded <- decodeSnapshotForCompilation document
    let srcHash = snapshotContentHash document
    st0 <- get
    mCache <- liftIO $ loadCacheIfFresh modKey srcHash (moduleSourceHashes st0)
    case decoded of
      Nothing -> pure False
      Just _ -> case mCache of
        Just mc -> do
            emitDetailedCompilerEvent stageModule EventCache modKey
              ("restored module " ++ modKey ++ " from cache") Nothing
              [("source", filePath), ("cache", toCachePath modKey), ("result", "hit")]
            -- Cache hit: merge cached environment slice directly (full load)
            modify (\s -> s {
                currentEnvironment = mergeEnvironment (currentEnvironment s) (mcEnvironment mc),
                moduleSourceHashes = Map.insert modKey srcHash (moduleSourceHashes s)
            })
            st <- get
            let prevLoadedMods = loadedModules (currentModuleEnv st)
            let pubNames = allEnvNames (mcEnvironment mc)
            let menv = (currentModuleEnv st) {
                    loadedModules = Map.insert modKey
                        (ModuleEnv [] pubNames Set.empty [] [] Map.empty)
                        prevLoadedMods
                }
            put $ st { currentModuleEnv = menv }
            return False  -- No Phase 2 needed
        Nothing -> do
            -- Cache miss: run Phase 1 only
            emitDetailedCompilerEvent stageModule EventCache modKey
              ("cache miss for module " ++ modKey ++ "; compiling source") Nothing
              [("source", filePath), ("cache", toCachePath modKey), ("result", "miss")]
            -- Dependency hashes describe source identity, not validation.
            -- Record all of them before Phase 2 so mutually dependent modules
            -- receive complete cache dependency metadata.
            modify (\s -> s { moduleSourceHashes =
              Map.insert modKey srcHash (moduleSourceHashes s) })
            loadFileQuietPhase1Snapshot document
            return True  -- Phase 2 still needed

-- | Recursively resolve all dependencies starting from a list of files.
-- Returns modules in dependency order (dependencies first).
-- Tracks both fully loaded modules AND modules currently being resolved
-- to prevent infinite recursion on circular dependencies.
resolveAllDeps :: [FilePath] -> Set.Set String -> [FilePath]
               -> IO (Either SourceAcquisitionProblem [(String, FilePath)])
resolveAllDeps searchPaths loaded files = do
    session <- newSourceSession
    resolved <- resolveAllDepSnapshots session searchPaths loaded files
    pure $ fmap (\modules ->
        [(name, sourceLocatorDisplayName (snapshotLocator document))
        | (name, document) <- modules]) resolved

resolveAllDepSnapshots :: SourceSession -> [FilePath]
                       -> Set.Set String
                       -> [FilePath]
                       -> IO (Either SourceAcquisitionProblem [(String, DocumentSnapshot)])
resolveAllDepSnapshots session searchPaths loaded files =
    resolveDepSnapshotsWithRole session (const RoleProjectModule) searchPaths loaded files

resolveLibraryDepSnapshots :: SourceSession -> [FilePath]
                           -> Set.Set String
                           -> [FilePath]
                           -> IO (Either SourceAcquisitionProblem [(String, DocumentSnapshot)])
resolveLibraryDepSnapshots session = resolveDepSnapshotsWithRole session documentRoleForPath

resolveDepSnapshotsWithRole
    :: SourceSession
    -> (FilePath -> DocumentRole)
    -> [FilePath]
    -> Set.Set String
    -> [FilePath]
    -> IO (Either SourceAcquisitionProblem [(String, DocumentSnapshot)])
resolveDepSnapshotsWithRole session roleForPath searchPaths loaded files = runExceptT $
    snd <$> resolveAllDepSnapshots' session roleForPath searchPaths Map.empty loaded Set.empty files

resolveAllDepSnapshots'
    :: SourceSession
    -> (FilePath -> DocumentRole)
    -> [FilePath]
    -> Map.HashMap FilePath DocumentSnapshot
    -> Set.Set String
    -> Set.Set String
    -> [FilePath]
    -> ExceptT SourceAcquisitionProblem IO
         (Map.HashMap FilePath DocumentSnapshot, [(String, DocumentSnapshot)])
resolveAllDepSnapshots' _ _ _ acquired _ _ [] = pure (acquired, [])
resolveAllDepSnapshots' session roleForPath searchPaths acquired loaded resolving (filePath:rest) = do
    let sourceKey = normalise filePath
    (acquiredHere, document) <- case Map.lookup sourceKey acquired of
      Just existing -> pure (acquired, existing)
      Nothing -> do
        acquiredDocument <- liftIO $ acquireModuleSnapshot session (roleForPath filePath) filePath
        loadedDocument <- either throwE pure acquiredDocument
        pure (Map.insert sourceKey loadedDocument acquired, loadedDocument)
    parseResult <- liftIO (runParseSnapshot document)
    case parseResult of
      Left _ -> do
        (finalAcquired, restModules) <- resolveAllDepSnapshots' session roleForPath searchPaths
          acquiredHere loaded resolving rest
        pure (finalAcquired, (filePath, document) : restModules)
      Right exprs -> do
        let modKey = maybe filePath id (extractModuleKey exprs)
        if Set.member modKey loaded || modKey == "Prelude" || Set.member modKey resolving
          then resolveAllDepSnapshots' session roleForPath searchPaths acquiredHere loaded resolving rest
          else do
            let deps = extractDependencies exprs
            depFiles <- liftIO $ mapM (resolveModulePath searchPaths) deps
            let validDeps = [path | Just path <- depFiles]
                resolving' = Set.insert modKey resolving
            (afterDeps, depModules) <- resolveAllDepSnapshots' session roleForPath searchPaths acquiredHere
              loaded resolving' validDeps
            let loaded' = Set.union loaded (Set.fromList (Prelude.map fst depModules))
            if Set.member modKey loaded'
              then resolveAllDepSnapshots' session roleForPath searchPaths afterDeps loaded' resolving rest
              else do
                (afterRest, restModules) <- resolveAllDepSnapshots' session roleForPath searchPaths afterDeps
                  (Set.insert modKey loaded') resolving rest
                pure (afterRest, depModules ++ [(modKey, document)] ++ restModules)

-- | Parse a file just to extract expressions (no state effects).
-- Runs the full parser in a fresh monad stack and discards the state.
runParseOnly :: T.Text -> FilePath -> IO (Either String [Expr])
runParseOnly text filePath = do
    result <- evalStateT (evalStateT (parseWholeFile text filePath) emptyIntState) initLogState
    case result of
        Left err  -> return $ Left (show err)
        Right exs -> return $ Right exs

data SnapshotParseProblem
  = SnapshotDecodeFailure SnapshotProblem
  | SnapshotGrammarFailure String
  deriving (Show, Eq)

runParseSnapshot :: DocumentSnapshot -> IO (Either SnapshotParseProblem [Expr])
runParseSnapshot document = case decodeSnapshotUtf8 document of
    Left problem -> pure (Left (SnapshotDecodeFailure problem))
    Right text -> fmap (either (Left . SnapshotGrammarFailure) Right)
      (runParseOnly text (sourceLocatorDisplayName (snapshotLocator document)))

acquireModuleSnapshot
  :: SourceSession
  -> DocumentRole
  -> FilePath
  -> IO (Either SourceAcquisitionProblem DocumentSnapshot)
acquireModuleSnapshot session role filePath =
    acquireSessionDiskSnapshot session ident role ownership filePath
  where
    roleName = case role of
      RoleStandardLibraryModule -> "standard-library"
      RoleProviderModule -> "provider"
      RoleDependencyModule -> "dependency"
      RoleProjectModule -> "project"
      RoleProjectManifest -> "manifest"
      RoleProjectLock -> "lock"
      RoleInteractiveCell -> "interactive"
    ident = DocumentId (WorkspaceId "compiler")
      (roleName ++ ":" ++ unContentHash (hashContent
        (TE.encodeUtf8 (T.pack (normalise filePath)))))
    ownership = SourceOwnership (PackageId roleName) (SourceRootId roleName)
      filePath Nothing

documentRoleForPath :: FilePath -> DocumentRole
documentRoleForPath filePath
  | "Backend" `Prelude.elem` components = RoleProviderModule
  | "lib" `Prelude.elem` components = RoleStandardLibraryModule
  | otherwise = RoleProjectModule
  where components = splitDirectories (normalise filePath)

decodeSnapshotForCompilation :: DocumentSnapshot -> IntState (Maybe T.Text)
decodeSnapshotForCompilation document = case decodeSnapshotUtf8 document of
    Right text -> pure (Just text)
    Left problem -> do
      let sourceName = sourceLocatorDisplayName (snapshotLocator document)
      emitDiagnosticNow $ mkDiagnostic "TLC-SOURCE-0013" stageInput SeverityError
        SyntaxDiagnostic (SourceInfo 0 0 sourceName "")
        "source document is not valid UTF-8" (show problem)
      modify (\state -> state
        { tcErrorCount = tcErrorCount state + 1
        , compilationBlocked = Just ("invalid UTF-8 in " ++ sourceName)
        })
      pure Nothing

reportSourceAcquisitionProblem :: SourceAcquisitionProblem -> IntState ()
reportSourceAcquisitionProblem problem = do
  emitDiagnosticNow $ mkDiagnostic "TLC-SOURCE-0011" stageInput SeverityError
    GeneralDiagnostic SourceInteractive "could not acquire source document"
    (sourceAcquisitionMessage problem)
  modify (\state -> state
    { tcErrorCount = tcErrorCount state + 1
    , compilationBlocked = Just (sourceAcquisitionMessage problem)
    })

snapshotInputRow :: (String, DocumentSnapshot) -> IO (String, FilePath, ContentHash)
snapshotInputRow (moduleKey, document) =
    pure ( moduleKey
         , sourceLocatorDisplayName (snapshotLocator document)
         , snapshotContentHash document
         )
