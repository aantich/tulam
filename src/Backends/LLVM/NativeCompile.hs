{-# LANGUAGE OverloadedStrings #-}
-- | NativeCompile: thin adapter that compiles a CompilationPlan to native binary.
--
-- Pipeline:
--   1. CompileDriver builds a CompilationPlan (reachability + monomorphization)
--   2. This module converts plan functions to CLM
--   3. Lowers CLM → LIR using ExternMap (only needed externs)
--   4. Emits LIR → LLVM IR text
--   5. Invokes clang++ with C++ runtime → native binary
module Backends.LLVM.NativeCompile
    ( compileNative
    , CompileResult(..)
    , NativeConfig(..)
    , NativeDebugInfo(..)
    , defaultNativeConfig
    , fpContractClangArgs
    ) where

import qualified Data.HashMap.Strict as Map
import qualified Data.HashSet as HSet
import Data.Maybe (fromMaybe)
import Data.List (nub, nubBy, foldl', intercalate)
import System.Process (readProcessWithExitCode)
import System.Exit (ExitCode(..))
import System.Directory (doesFileExist)

import Surface (Name, Lambda(..), Var(..), Expr(..), isRuntimeVar)
import State (Environment(..), InterpreterState(..), lookupLambda, MonomorphLevel(..),
              CurrentFlags(..), FPContractMode(..), ClassMeta(..),
              HandlerDeclInfo(..), debugLogPure)
import Pipeline (lambdaToCLMLambda)
import CompileDriver (CompilationPlan(..), EvidencePlanIssue(..),
                      evidenceIssueCode, renderEvidencePlanIssue,
                      buildCompilationPlanWithRoots, collectLambdaRefs)
import ElabCore (ElabLambda(..), ElabBinder(..))
import ElabMetadata (Relevance(..), binderRelevance)
import ElabToCLM (ElabCLMResult(..), lowerElabLambda,
                  lowerElabLambdaWithHandlers,
                  specializeElabLambdaTypes)
import EffectCore (EffectOperationId(..), EffectRequest(..))
import EffectLowering
  ( UnhandledEffectPolicy(..)
  , lowerEffectProgramFrom
  , residualEffectRequests
  , renderEffectLoweringError
  )
import Monomorphize (buildHandlerOpsMap, resolveImplicitCalls)
import Backends.LLVM.LIR
import CLM (CLMLam(..), CLMExpr(..), findResidualCLMIAP, pprSummary,
            residualCLMIAPCallees)
import ClassDispatch (ClassDispatchPlan(..), buildClassDispatchPlan,
                      rewriteClassCalls, rewriteClassImplementation)
import Backends.LLVM.CLMToLIR (lowerFunction, buildExternMap,
                                surfaceTypeToLType, surfaceRetTypeToLType,
                                ExternMap, externDeclarations,
                                sanitizeName, LowerError(..))
import Backends.LLVM.LIRToLLVM (EmitOptions(..), defaultEmitOptions,
                                emitModuleWithOptions, addRuntimeExterns)
import Logs

-- | Compilation result.
data CompileResult
    = CompileOK FilePath     -- ^ Path to produced binary
    | CompileIR String       -- ^ LLVM IR text (when emitIR mode)
    | CompileError String    -- ^ Error message
    | CompileDiagnostic Diagnostic -- ^ Structured lowering/toolchain failure
    deriving (Show)

-- | Configuration for native compilation.
data NativeConfig = NativeConfig
    { ncOptLevel     :: Int        -- ^ clang -O level (0-3)
    , ncEmitIR       :: Bool       -- ^ Just produce LLVM IR text, don't compile
    , ncEntryPoint   :: Maybe Name -- ^ Function to call from main()
    , ncOutputPath   :: FilePath   -- ^ Output binary path
    , ncRuntimePath  :: FilePath   -- ^ Path to runtime .cpp
    , ncFPContract   :: FPContractMode -- ^ implicit floating multiply-add policy
    , ncDebugInfo    :: NativeDebugInfo -- ^ native debug metadata policy
    } deriving (Show)

data NativeDebugInfo = NativeDebugNone | NativeDebugLineTables | NativeDebugFull
    deriving (Show, Eq)

defaultNativeConfig :: NativeConfig
defaultNativeConfig = NativeConfig
    { ncOptLevel = 3
    , ncEmitIR = False
    , ncEntryPoint = Nothing
    , ncOutputPath = "/tmp/tulam_native"
    , ncRuntimePath = "runtime/LLVM/tlm_runtime.cpp"
    , ncFPContract = FPContractOff
    , ncDebugInfo = NativeDebugNone
    }

fpContractClangArgs :: FPContractMode -> [String]
fpContractClangArgs FPContractOff = ["-ffp-contract=off"]
fpContractClangArgs FPContractFast = ["-ffp-contract=fast"]

debugInfoClangArgs :: NativeDebugInfo -> [String]
debugInfoClangArgs NativeDebugNone = []
debugInfoClangArgs NativeDebugLineTables = ["-gline-tables-only"]
debugInfoClangArgs NativeDebugFull = ["-g"]

-- | Compile tulam functions to a native binary (or LLVM IR).
compileNative :: Environment -> InterpreterState -> NativeConfig -> [Name] -> IO CompileResult
compileNative _env state _config _funcNames
    | Just reason <- compilationBlocked state =
        return $ nativeFailure "TLC-PIPE-0001" stageDriver GeneralDiagnostic
          "compilation blocked" reason
compileNative env state config funcNames = do
    -- Check target declarations are loaded
    case Map.lookup "native" (targetExterns env) of
        Nothing -> return $ nativeFailure "TLC-TARGET-0001" stageTargetPlanning TargetDiagnostic
            "native target is unavailable" "Load lib/Backend/LLVM/Native.tl first."
        Just allTexterns -> do
            -- Step 1: Build compilation plan (reachability + monomorphization)
            let flags = currentFlags state
                classPlan = buildClassDispatchPlan "native" env
                classRoots = Map.keys (cdpOwners classPlan)
                plan = buildCompilationPlanWithRoots (debugTrace flags)
                         funcNames classRoots "native"
                         (monomorphLevel flags) (specLevel flags) env state
            debugLogPure flags $ "native compilation plan entries: "
                ++ show (cpEntryPoints plan)
            debugLogPure flags $ "native compilation plan functions: "
                ++ show (Map.keys (cpFunctions plan))
            debugLogPure flags $ "native compilation plan instances: "
                ++ show (Map.keys (cpInstances plan))
            debugLogPure flags $ "native compilation plan externs: "
                ++ show (HSet.toList (cpExternRefs plan))
            let targetInstanceMap = fromMaybe Map.empty
                    (Map.lookup "native" (targetInstances env))
                missingProviders = missingIntrinsicProviders env allTexterns
                    targetInstanceMap funcNames plan
            if not (Prelude.null missingProviders)
                then return $ nativeFailure "TLC-TARGET-0003" stageTargetPlanning TargetDiagnostic
                    "intrinsic provider is unavailable"
                    ("The native target has no provider for:\n"
                      ++ unlines (map ("  - " ++) missingProviders))
                else if not (Prelude.null (cpStageRIssues plan))
                then return $ nativeFailure "TLC-ELAB-0001" stageElaboration StaticDiagnostic
                    "typed IR boundary failed" (unlines (map ("  - " ++) (cpStageRIssues plan)))
                else if not (Prelude.null (cpEvidenceIssues plan))
                    then return $ nativeEvidenceFailure (cpEvidenceIssues plan)
                else if not (Prelude.null (cpUnresolved plan))
                    then return $ nativeFailure "TLC-MONO-0001" stageMonomorphization StaticDiagnostic
                        "unresolved semantic dispatch" (unlines (map ("  - " ++) (cpUnresolved plan)))
                    else compilePlan classPlan plan allTexterns
  where
    compilePlan classPlan plan allTexterns = do
            -- Include non-intrinsic instance functions (MonoFull rewrites
            -- implicit-param calls to direct instance function references)
            let compilableInsts = Map.filter isRuntimeInstance (cpInstances plan)
            let compilable = Map.union (cpFunctions plan) compilableInsts
            if Map.null compilable
                then return $ nativeFailure "TLC-TARGET-0002" stageTargetPlanning TargetDiagnostic
                    "no compilable functions found" "Check that the entry function exists and has concrete types."
                else do
                    -- Step 2: Convert plan functions to CLM
                    -- Calls must be checked and erased against the same
                    -- post-elaboration signatures that are emitted below.
                    -- In particular, `requires` adds a retained evidence
                    -- binder to the compiled lambda telescope.
                    let loweringEnv = env
                            { topLambdas = Map.union compilable (topLambdas env)
                            }
                    let targetInstanceMap = fromMaybe Map.empty
                            (Map.lookup "native" (targetInstances env))
                    let handlerOps = buildHandlerOpsMap "native" env
                    let targetProvidedEffects =
                            [ effectName
                            | (_handlerName, (effectName, _parameters, _members)) <-
                                maybe [] Map.toList
                                  (Map.lookup "native" (targetHandlers loweringEnv))
                            ]
                    let deploymentDefaultsFor lam =
                            [ handlerName
                            | effectName <- entryEffectNames (lamType lam)
                            , effectName `Prelude.notElem` targetProvidedEffects
                            , Just handlerName <- [Map.lookup effectName
                                (defaultHandlers loweringEnv)]
                            , maybe False (Prelude.null . handlerParameters)
                                (Map.lookup handlerName (effectHandlers loweringEnv))
                            ]
                    let lowerPlanned name lam = case lookupPlannedStageR name lam of
                            Just stageRLambda ->
                                let lowerStageR
                                      | name `Prelude.elem` cpEntryPoints plan =
                                          lowerElabLambdaWithHandlers loweringEnv
                                            targetInstanceMap handlerOps
                                            (deploymentDefaultsFor lam)
                                      | otherwise = lowerElabLambda loweringEnv
                                          targetInstanceMap handlerOps
                                    result = lowerStageR stageRLambda
                                in (elabCLMLambda result,
                                    not (Prelude.null
                                      (elabCLMProviderAdapters result)),
                                    elabCLMCalls result)
                            Nothing -> (lambdaToCLMLambda loweringEnv lam, False, [])
                    let loweredPlanned = Map.mapWithKey
                            (\name lam ->
                              let (lowered, usedAdapter, loweredCalls) = lowerPlanned name lam
                                  rewritten = if Map.member name (cdpOwners classPlan)
                                    then rewriteClassImplementation loweringEnv classPlan name lowered
                                    else rewriteClassCalls classPlan lowered
                              in (rewritten, usedAdapter, loweredCalls))
                            compilable
                    let loweredClass = Map.mapWithKey
                            (\name fallback ->
                              case Map.lookup name (cdpSignatures classPlan) of
                                Just signature -> case lookupPlannedStageR name signature of
                                  Just stageRLambda ->
                                    let result = lowerElabLambda loweringEnv
                                          targetInstanceMap handlerOps stageRLambda
                                    in ( rewriteClassImplementation loweringEnv classPlan name
                                           (elabCLMLambda result)
                                       , not (Prelude.null
                                           (elabCLMProviderAdapters result))
                                       , elabCLMCalls result
                                       )
                                  Nothing -> (fallback, False, [])
                                Nothing -> (fallback, False, []))
                            (cdpFunctions classPlan)
                    let clmFuncsBeforeEffects = Map.union
                            (Map.map (\(lowered, _, _) -> lowered) loweredPlanned)
                            (Map.map (\(lowered, _, _) -> lowered) loweredClass)
                    let loweredCallMap = Map.union
                            (Map.map (\(_, _, calls) -> calls) loweredPlanned)
                            (Map.map (\(_, _, calls) -> calls) loweredClass)
                    let effectLowered = lowerEffectProgramFrom
                            (cpEntryPoints plan)
                            RejectUnhandledEffects
                            (targetEffectProviders loweringEnv)
                            clmFuncsBeforeEffects
                    let clmFuncs = either (const Map.empty) id effectLowered
                    let residualEffects = residualEffectRequests clmFuncs
                    let residualIAP = findResidualCLMIAP clmFuncs

                    -- Effect and target-provider lowering can introduce extern
                    -- calls after the source reachability plan is closed. Keep
                    -- the provider's declarations available until a later
                    -- target-aware reachability pass can prune the final CLM.
                    let neededTexterns = allTexterns
                    let extMap = buildExternMap neededTexterns

                    -- Step 4: Build function types from the same Stage-R
                    -- telescope that produced each CLM lambda. Target/class
                    -- compatibility functions without Stage-R retain the
                    -- transitional Surface signature path.
                    let allSignatures = Map.union compilable (cdpSignatures classPlan)
                    let funcTypeMap = Map.fromList
                            [(n, ("tulam_" ++ sanitizeName n, paramTypes, retType))
                            | (n, lam) <- Map.toList allSignatures
                            , let (paramTypes, retType) = plannedSignature n lam]

                    -- Detect nullary-as-null tags using type-aware analysis.
                    -- A constructor is null-eligible only if:
                    --   1. It's nullary (no fields)
                    --   2. Its type has at least one NON-nullary constructor
                    --   3. It's the ONLY nullary constructor in its type
                    -- This prevents pure-enum types (Color3, Ordering) from
                    -- having all constructors as null (indistinguishable).
                    let globalNullary = computeNullaryAsNull env

                    -- Phase N8: extract (tag, fieldCount) for every class so
                    -- CLMNEW can allocate objects with correct tag + size.
                    let classMeta = Map.fromList
                            [ (cname, (cmTag cm, length (cmAllFields cm)))
                            | (cname, cm) <- Map.toList (classDecls env)
                            ]

                    debugLogPure (currentFlags state) $ "Stage-R to CLM lowering complete: functions="
                        ++ show (Map.keys clmFuncsBeforeEffects)
                    mapM_ (\(name, lambda) -> debugLogPure (currentFlags state) $
                        "CLM before effect lowering: " ++ name ++ "\n  "
                          ++ pprSummary 1200 (CLMLAM lambda))
                      (Map.toList clmFuncsBeforeEffects)
                    debugLogPure (currentFlags state) "effect lowering started"
                    case effectLowered of
                        Left _ -> pure ()
                        Right _ -> mapM_ (\(name, lambda) ->
                            debugLogPure (currentFlags state) $
                              "CLM after effect lowering: " ++ name ++ "\n  "
                                ++ pprSummary 1200 (CLMLAM lambda))
                          (Map.toList clmFuncs)

                    case (effectLowered, residualEffects, residualIAP) of
                        (Left loweringError, _, _) -> return $ nativeFailure
                            "TLC-EFFECT-0006" stageEffects StaticDiagnostic
                            "effect lowering failed"
                            (renderEffectLoweringError loweringError)
                        (Right _, effects@(_:_), _) -> return $ nativeFailure
                            "TLC-EFFECT-0006" stageEffects StaticDiagnostic
                            "effect lowering left residual requests"
                            (unlines
                              [ "  - " ++ owner ++ ": "
                                  ++ show (requestOperation request)
                              | (owner, request) <- effects
                              ] ++ unlines
                              [ "    core " ++ owner ++ ": "
                                  ++ maybe "<missing>" (pprSummary 1200 . CLMLAM)
                                    (Map.lookup owner clmFuncs)
                              | owner <- nub (Prelude.map fst effects)
                              ])
                        (Right _, [], xs@(_:_)) -> return $ nativeFailure "TLC-CLM-0001" stageCLM StaticDiagnostic
                            "CLM boundary contains residual dispatch"
                            (unlines
                              [ "  - " ++ n ++ ": " ++ show count ++ " residual call(s)\n"
                                  ++ "    callees: " ++ maybe "<missing>"
                                      (intercalate ", " . residualCLMIAPCallees)
                                      (Map.lookup n clmFuncs)
                                  ++ "\n"
                                  ++ "    core: " ++ maybe "<missing>" (pprSummary 1200 . CLMLAM)
                                      (Map.lookup n clmFuncs)
                                  ++ "\n    stage-r: " ++ maybe "<missing>"
                                      (Prelude.take 1200 . show . elabLamBody)
                                      (Map.lookup n (topLambdasR env)
                                        `orElse` Map.lookup n (instanceLambdasR env))
                                  ++ "\n    lowered calls: " ++ maybe "<not Stage-R lowered>" show
                                      (Map.lookup n loweredCallMap)
                              | (n, count) <- xs
                              ])
                        (Right _, [], []) -> do
                            debugLogPure (currentFlags state) $
                              "effect lowering complete: executable functions="
                                ++ show (Map.keys clmFuncs)
                            -- Step 5: Lower CLM → LIR (with per-function error reporting)
                            results <- mapM (\(n, clm) -> do
                                debugLogPure (currentFlags state) $
                                  "LIR lowering started: " ++ n
                                r <- lowerFunction n clm funcTypeMap extMap globalNullary classMeta
                                debugLogPure (currentFlags state) $
                                  "LIR lowering finished: " ++ n
                                case r of
                                    Left (LowerError err) ->
                                      let origin = maybe SourceInteractive lamSrcInfo (Map.lookup n compilable)
                                      in return $ Left $ (mkDiagnostic "TLC-LLVM-0001" stageLIR SeverityError
                                          TargetDiagnostic origin "LIR lowering failed"
                                          ("in function '" ++ n ++ "': " ++ err))
                                          { diagnosticTarget = Just "native" }
                                    Right ok -> return $ Right ok
                                ) (Map.toList clmFuncs)

                            case sequence results of
                                Left diagnostic -> return $ CompileDiagnostic diagnostic
                                Right funcsAndGlobals -> do
                                    debugLogPure (currentFlags state)
                                      "LLVM module emission started"
                                    let (lirFuncLists, globalss) = unzip funcsAndGlobals
                                        lirFuncs = nubBy (\a b -> lfuncName a == lfuncName b)
                                                         (concat lirFuncLists)
                                        mainFunc = case ncEntryPoint config of
                                            Just ep -> [generateMain ep funcTypeMap]
                                            Nothing -> []
                                        extDecls = externDeclarations extMap
                                        allGlobals = nubBy (\a b -> globalName a == globalName b)
                                                           (concat globalss)
                                        lmod = addRuntimeExterns $ LModule "tulam_native"
                                            allGlobals
                                            (lirFuncs ++ mainFunc)
                                            extDecls
                                        emitOptions = defaultEmitOptions
                                            { emitFPContract =
                                                ncFPContract config == FPContractFast
                                            }
                                        llvmIR = emitModuleWithOptions emitOptions lmod

                                    if ncEmitIR config
                                        then return $ CompileIR llvmIR
                                        else compileWithClang config llvmIR

    isRuntimeInstance lam = body lam /= Intrinsic
        && body lam /= Derive && body lam /= UNDEFINED

    entryEffectNames expression = nub (goComputation expression)
      where
        goComputation (EffType row _) = goRow row
        goComputation (Typed _ valueType) = goComputation valueType
        goComputation (LevelConstrained _ valueType) = goComputation valueType
        goComputation _ = []
        goRow (RowExtend _ effectType rest) = case effectHead effectType of
          Just effectName -> effectName : goRow rest
          Nothing -> goRow rest
        goRow _ = []
        effectHead (Id effectName) = Just effectName
        effectHead (App (Id effectName) _) = Just effectName
        effectHead (Typed value _) = effectHead value
        effectHead (LevelConstrained _ value) = effectHead value
        effectHead _ = Nothing

    targetEffectProviders loweringEnv = Map.fromList
        [ (EffectOperationId effectName (lamName operation),
            lambdaToCLMLambda loweringEnv (resolveTargetProvider operation))
        | (_handlerName, (effectName, _handlerParams, members)) <-
            maybe [] Map.toList (Map.lookup "native" (targetHandlers loweringEnv))
        , Function operation <- members
        ]
      where
        targetInstanceMap = fromMaybe Map.empty
          (Map.lookup "native" (targetInstances loweringEnv))
        handlerOperationMap = buildHandlerOpsMap "native" loweringEnv
        resolveTargetProvider operation = operation
          { body = resolveImplicitCalls False MonoFull loweringEnv
              targetInstanceMap handlerOperationMap Map.empty
              (surfaceResultName (lamType operation)) (body operation)
          }
        surfaceResultName (Id typeName) = Just typeName
        surfaceResultName (App (Id typeName) _) = Just typeName
        surfaceResultName (EffType _ resultType) = surfaceResultName resultType
        surfaceResultName (Typed _ resultType) = surfaceResultName resultType
        surfaceResultName _ = Nothing

    lookupPlannedStageR name specializedSurface =
        specializeElabLambdaTypes env name specializedSurface <$> baseStageR
      where
        baseStageR = Map.lookup name (topLambdasR env)
          `orElse` Map.lookup name (instanceLambdasR env)
          `orElse` Map.lookup (baseSpecializationKey name) (instanceLambdasR env)

    plannedSignature name specializedSurface =
        case lookupPlannedStageR name specializedSurface of
          Just stageRLambda ->
            ( [ surfaceTypeToLType (elabBinderType binder)
              | binder <- elabLamBinders stageRLambda
              , binderRelevance (elabBinderInfo binder) == Runtime
              ]
            , surfaceRetTypeToLType (elabLamType stageRLambda)
            )
          Nothing ->
            ( map (surfaceTypeToLType . typ)
                (filter isRuntimeVar (params specializedSurface))
            , surfaceRetTypeToLType (lamType specializedSurface)
            )

    -- Specialization appends one or more NUL-delimited "$Type" components to
    -- the checked instance key. Stage-R remains owned by the original instance;
    -- only its type metadata is instantiated for the planned native function.
    baseSpecializationKey = go []
      where
        go acc ('\0':'$':_) = reverse acc
        go acc (char:rest) = go (char:acc) rest
        go acc [] = reverse acc

    orElse (Just value) _ = Just value
    orElse Nothing fallback = fallback

-- | Find reachable intrinsic declarations that cannot be supplied by this
-- target. This runs before CLM/LIR lowering so an intrinsic can never turn
-- into a null literal or an unresolved linker symbol.
missingIntrinsicProviders
    :: Environment
    -> Map.HashMap Name ([Var], Expr, Maybe (Name, String))
    -> Map.HashMap Name Lambda
    -> [Name]
    -> CompilationPlan
    -> [Name]
missingIntrinsicProviders env targetExts targetInsts roots plan =
    nub
      [ requirement
      | requirement <- requirements
      , hasIntrinsicDeclaration requirement
      , not (hasTargetProvider requirement)
      ]
  where
    planned = Map.elems (cpFunctions plan) ++ Map.elems (cpInstances plan)
    requirements = roots
      ++ Map.keys (cpInstances plan)
      ++ concatMap (collectLambdaRefs env) planned

    hasIntrinsicDeclaration requirement =
      maybe False isIntrinsicWrapper (lookupLambda requirement env)
        || Prelude.any isMatchingIntrinsicInstance
             (Map.toList (instanceLambdas env))
      where
        isMatchingIntrinsicInstance (providerKey, provider) =
          providerMatches requirement providerKey && body provider == Intrinsic

    hasTargetProvider requirement =
      Map.member requirement targetExts
        || Prelude.any (providerMatches requirement) (Map.keys targetInsts)
        || providerBase requirement `Prelude.elem` targetHandlerProviders

    targetHandlerProviders =
      [ lamName operation
      | (_handlerName, (_effectName, _parameters, members)) <-
          maybe [] Map.toList (Map.lookup "native" (targetHandlers env))
      , Function operation <- members
      ]

    providerBase = takeWhile (/= '\0')

    providerMatches requirement providerKey =
      providerKey == requirement
        || ('\0' `Prelude.notElem` requirement
          && (requirement ++ "\0") `isPrefixOf` providerKey)

    isIntrinsicWrapper wrapper = case body wrapper of
      PatternMatches [CaseOf [] (Function provider) _] -> body provider == Intrinsic
      _ -> False

    isPrefixOf prefix value = take (length prefix) value == prefix

-- | Compute nullary-as-null tags using type-aware analysis from Environment.
-- Groups constructors by their type name, then determines which (if any)
-- nullary constructors can be safely represented as null pointers.
computeNullaryAsNull :: Environment -> HSet.HashSet Name
computeNullaryAsNull env =
    let -- Group constructors by type name
        allCons = Map.toList (constructors env)
        -- Extract: (typeName, consName, tag, isNullary) for each constructor
        consInfo = [(getTypeName (lamType lam), cname, tag, null (filter (not . isImplicitVar) (params lam)))
                   | (cname, (lam, tag)) <- allCons]
        -- Group by type name
        byType = foldl' (\acc (tyName, cname, _tag, isNull) ->
                    Map.insertWith (++) tyName [(cname, isNull)] acc)
                  Map.empty consInfo
        -- For each type: find null-eligible constructor names
        nullNames = concatMap findNullCons (Map.elems byType)
    in HSet.fromList nullNames
  where
    -- Extract the base type name from a return type expression
    getTypeName (Id name) = name
    getTypeName (App (Id name) _) = name  -- parameterized: Maybe(a) → "Maybe"
    getTypeName (App f _) = getTypeName f  -- nested app
    getTypeName other = show other  -- fallback

    -- Find at most one null-eligible constructor name for a type.
    -- Null is safe when the constructor carries no payload AND the choice
    -- between null and heap-allocated forms never needs to be distinguished.
    -- Cases:
    --   (1 nullary, ≥1 non-nullary): classic sum type like Maybe. Nullary ↔ null,
    --       non-nullary ↔ heap-allocated. Pattern match distinguishes by `ptr==null`.
    --   (1 nullary, 0 non-nullary): singleton type like Unit. Only one value
    --       possible, so null is unambiguous. This eliminates per-call Unit
    --       allocations in tight mutating loops (Sieve, Queens).
    findNullCons :: [(Name, Bool)] -> [Name]
    findNullCons consList =
        let nullary = [cname | (cname, True) <- consList]
            nonNullary = [cname | (cname, False) <- consList]
        in case (nullary, nonNullary) of
            ([singleNull], _) -> [singleNull]   -- 1 nullary + any number of non-nullary
            _                 -> []               -- multiple nullary or none

-- | Invoke clang++ to compile LLVM IR + runtime to native binary.
compileWithClang :: NativeConfig -> String -> IO CompileResult
compileWithClang config llvmIR = do
    let llFile = ncOutputPath config ++ ".ll"
    writeFile llFile llvmIR
    hasRuntime <- doesFileExist (ncRuntimePath config)
    if not hasRuntime
        then return $ nativeFailure "TLC-TOOL-0001" stageToolchain ToolchainDiagnostic
          "native runtime was not found" (ncRuntimePath config)
        else do
            let optFlag = "-O" ++ show (ncOptLevel config)
                fpArgs = fpContractClangArgs (ncFPContract config)
                debugArgs = debugInfoClangArgs (ncDebugInfo config)
            (exitCode, _, stderr) <- readProcessWithExitCode "clang++"
                ([ "-std=c++17", optFlag, "-flto", "-march=native" ] ++ fpArgs ++ debugArgs ++
                [ llFile, ncRuntimePath config
                , "-o", ncOutputPath config
                , "-lm"
                ]) ""
            case exitCode of
                ExitSuccess -> return $ CompileOK (ncOutputPath config)
                ExitFailure n -> return $ CompileDiagnostic $
                  (mkDiagnostic "TLC-TOOL-0001" stageToolchain SeverityError ToolchainDiagnostic
                    SourceInteractive "clang++ failed"
                    ("exit " ++ show n ++ ": " ++ stderr))
                    { diagnosticTarget = Just "native"
                    , diagnosticNotes = ["LLVM input: " ++ llFile]
                    }

nativeFailure :: String -> StageId -> DiagnosticCategory -> String -> String -> CompileResult
nativeFailure code stage category title body = CompileDiagnostic $
  (mkDiagnostic code stage SeverityError category SourceInteractive title body)
    { diagnosticTarget = Just "native" }

nativeEvidenceFailure :: [EvidencePlanIssue] -> CompileResult
nativeEvidenceFailure [] = nativeFailure "TLC-INTERNAL-0001" stageInternal
  InternalDiagnostic "evidence preflight failed" "No evidence issue was provided."
nativeEvidenceFailure issues@(firstIssue:_) = CompileDiagnostic $
  (mkDiagnostic (evidenceIssueCode firstIssue) stageElaboration SeverityError
    StaticDiagnostic (evidenceIssueSource firstIssue)
    "implicit evidence resolution failed"
    (unlines (Prelude.map (("  - " ++) . renderEvidencePlanIssue) issues)))
    { diagnosticTarget = Just "native" }

-- | Generate a main() function that calls the entry point and prints result.
generateMain :: Name -> Map.HashMap Name (Name, [LType], LType) -> LFunction
generateMain entryName funcTypeMap =
    let (llvmName, _, retTy) = fromMaybe
            ("tulam_" ++ sanitizeName entryName, [], LTInt64)
            (Map.lookup entryName funcTypeMap)
        -- For void-returning functions (Unit), just call without printing
        instrs = case retTy of
            LTVoid ->
                [ ("_call", LCall llvmName [] LTVoid) ]
            LTBool ->
                [ ("result", LCall llvmName [] LTBool)
                , ("result_i32", LZext (LVar "result" LTBool) LTInt32)
                , ("_p", LCall "tlm_print_bool" [LVar "result_i32" LTInt32] LTVoid)
                , ("_n", LCall "tlm_print_newline" [] LTVoid)
                ]
            _ ->
                [ ("result", LCall llvmName [] retTy)
                , printResult retTy
                , ("_n", LCall "tlm_print_newline" [] LTVoid)
                ]
    in LFunction "main" [] LTInt32
        [ LBlock "entry" instrs (LRet (LLitInt 0 LTInt32))
        ] False []
  where
    printResult LTInt64   = ("_p", LCall "tlm_print_int" [LVar "result" LTInt64] LTVoid)
    printResult LTFloat64 = ("_p", LCall "tlm_print_float" [LVar "result" LTFloat64] LTVoid)
    printResult LTBool    = ("_p", LCall "tlm_print_bool" [LVar "result" LTInt32] LTVoid)
    printResult LTPtr     = ("_p", LCall "tlm_print_string" [LVar "result" LTPtr] LTVoid)
    printResult _         = ("_p", LCall "tlm_print_int" [LVar "result" LTInt64] LTVoid)

-- | Check if a Var has Implicit type
isImplicitVar :: Var -> Bool
isImplicitVar (Var _ (Implicit _) _) = True
isImplicitVar _ = False
