{-# LANGUAGE OverloadedStrings #-}
-- | Backend-agnostic compilation driver.
--
-- Provides reachability analysis and compilation plan building that respects
-- the module system. Any backend (LLVM, JS, .NET) consumes a CompilationPlan
-- rather than operating on the raw Environment.
--
-- The driver:
--   1. Computes the transitive closure of functions reachable from entry points
--   2. Conservatively includes instances for implicit-param functions
--   3. Monomorphizes only the reachable set (not the entire 500+ function env)
--   4. Collects only the extern references actually used
--   5. Tracks module provenance for each function (for cache invalidation)
module CompileDriver
    ( CompilationPlan(..)
    , EvidencePlanIssue(..)
    , evidenceIssueCode
    , renderEvidencePlanIssue
    , collectEvidenceIssuesR
    , buildCompilationPlan
    , buildCompilationPlanWithRoots
    , computeReachableSet
    , collectTargetProviderRoots
    , collectSurfaceRefs
    , collectLambdaRefs
    , collectStageRArtifactRefs
    , collectStageRInstanceRefs
    , collectExternRefs
    , buildOriginMap
    ) where

import qualified Data.HashMap.Strict as Map
import Data.HashMap.Strict (HashMap)
import qualified Data.HashSet as HSet
import Data.HashSet (HashSet)
import qualified Data.Set as Set

import Data.List (nub)
import qualified Data.Maybe as Maybe

import Surface
import State
import qualified ElabMetadata as EM
import ElabMetadata (binderVisibility, binderRole, defaultExplicitBinderInfo, isSemanticRole)
import ElabCore
import ElabObligation
import Evidence
import ElabToCLM (specializeElabLambdaTypes)
import Logs (SourceInfo)
import Monomorphize (monomorphizeLambdas, buildHandlerOpsMap)
import Specialize (specializeLambdas)
import TypeCheck (toStageRLambda)

-- | A compilation plan: the minimal set of functions, instances, externs,
-- and types needed to compile the given entry points.
-- Produced by the CompileDriver, consumed by any backend.
data CompilationPlan = CompilationPlan
    { cpFunctions    :: HashMap Name Lambda  -- ^ Reachable top-level functions (monomorphized)
    , cpInstances    :: HashMap Name Lambda  -- ^ Reachable instance functions (monomorphized)
    , cpFunctionsR   :: HashMap Name ElabLambda -- ^ Authoritative compiled Stage-R functions
    , cpInstancesR   :: HashMap Name ElabLambda -- ^ Authoritative compiled Stage-R instances
    , cpExternRefs   :: HashSet Name         -- ^ Extern functions actually referenced
    , cpConstructors :: HashSet Name         -- ^ Constructors needed
    , cpTypes        :: HashSet Name         -- ^ Types needed
    , cpEntryPoints  :: [Name]              -- ^ User-specified entry points
    , cpModuleOrigin :: HashMap Name String  -- ^ Function name → source module key
    , cpUnresolved   :: [Name]              -- ^ Unresolved implicit dispatch after mono (should be empty)
    , cpStageRIssues :: [String]            -- ^ Missing/opaque typed IR for reachable functions
    , cpEvidenceIssues :: [EvidencePlanIssue] -- ^ Typed evidence failures caught before lowering
    , cpInstanceRootOrigins :: HashMap Name [Name] -- ^ Stage-R declarations selecting each instance root
    } deriving (Show)

data EvidencePlanIssue = EvidencePlanIssue
    { evidenceIssueOwner :: Name
    , evidenceIssueSource :: SourceInfo
    , evidenceIssueFailure :: EvidenceFailure
    } deriving (Show, Eq)

evidenceIssueCode :: EvidencePlanIssue -> String
evidenceIssueCode issue = case evidenceFailureKind (evidenceIssueFailure issue) of
    EvidenceNotFound -> "TLC-EVID-0001"
    EvidenceResolutionAmbiguous -> "TLC-EVID-0002"
    EvidenceMethodMissing -> "TLC-EVID-0003"

renderEvidencePlanIssue :: EvidencePlanIssue -> String
renderEvidencePlanIssue issue = evidenceIssueOwner issue ++ ": "
    ++ evidenceFailureMessage (evidenceIssueFailure issue)

-- | Build a compilation plan for the given entry points and target.
-- This is the main entry point for any backend.
buildCompilationPlan :: Bool                -- ^ Debug tracing enabled
                     -> [Name]             -- ^ Entry point function names
                     -> Name               -- ^ Target name (e.g. "native")
                     -> MonomorphLevel     -- ^ How aggressively to resolve instances
                     -> SpecLevel          -- ^ How aggressively to specialize generic instances
                     -> Environment        -- ^ Full loaded environment
                     -> InterpreterState   -- ^ For module provenance
                     -> CompilationPlan
buildCompilationPlan debug entryPoints targetName monoLevel specLvl env state =
    buildCompilationPlanWithRoots debug entryPoints [] targetName monoLevel specLvl env state

-- | Build a plan with compiler-owned closure roots that do not become public
-- artifact entry points.
buildCompilationPlanWithRoots :: Bool -> [Name] -> [Name] -> Name
                              -> MonomorphLevel -> SpecLevel
                              -> Environment -> InterpreterState
                              -> CompilationPlan
buildCompilationPlanWithRoots debug entryPoints compilerRoots targetName monoLevel specLvl env state =
    let -- Phase A: Reachability analysis (pre-monomorphization)
        planningRoots = nub (entryPoints ++ compilerRoots)
        -- Pass target name so reachability prefers selected target refinements
        -- over canonical fallback instances.
        (reachFuncs, reachInsts, reachCons, reachTypes) =
            computeReachableSet planningRoots targetName monoLevel env

        -- Project reachable raw keys into the elaborated view explicitly.
        -- Reachability is computed over canonical/raw names, while mono/spec work
        -- best on elaborated lambdas when available.
        reachableLams = Map.fromList
            [ (k, lam)
            | k <- HSet.toList reachFuncs
            , Just lam <- [lookupLambdaRep ElabLambdaRep k env]
            ]
        reachableInsts = Map.fromList
            [ (k, lam)
            | k <- HSet.toList reachInsts
            , Just lam <- [lookupInstanceLambdaByKeyRep ElabLambdaRep k env]
            ]

        candidateStageRInstanceRootOrigins = Map.fromListWith mergeOwners
            [ (instanceKey, [owner])
            | owner <- Map.keys reachableLams
            , Just rlam <- [Map.lookup owner (topLambdasR env)]
            , instanceKey <- collectStageRInstanceRefs targetName env rlam
            ]
        candidateStageRInstanceRoots = Map.keys candidateStageRInstanceRootOrigins
        mergeOwners newer older = nub (older ++ newer)
        stageRReachableInsts = Map.fromList
            [ (key, lam)
            | key <- candidateStageRInstanceRoots
            , Just lam <- [lookupInstanceLambdaByKeyRep ElabLambdaRep key env]
            ]
        reachableInstsWithStageR = Map.union reachableInsts stageRReachableInsts

        -- Phase A.2: Monomorphize only reachable functions, using FULL env for lookups.
        -- The full env is needed so lookupLambda can find dispatch templates like "+"
        (monoLams, monoInsts) = monomorphizeLambdas debug monoLevel targetName env
          reachableLams reachableInstsWithStageR

        -- Phase A.3: Specialize generic instance functions for concrete type args.
        -- Creates specialized copies (e.g., show\0List\0$Int) and rewrites call sites.
        (specLams, specInsts) = case specLvl of
            SpecNone -> (monoLams, monoInsts)
            SpecFull -> specializeLambdas debug targetName env monoLams monoInsts

        -- Pre-monomorphization reachability conservatively discovers every
        -- candidate instance for a semantic method. Once calls have concrete
        -- keys, close over Stage-R-only evidence from declarations that remain
        -- reachable; never promote roots found in discarded candidates.
        (usedLams, usedInsts, stageRInstanceRootOrigins) =
          closeSpecializedClosure HSet.empty Map.empty
        closeSpecializedClosure knownStageRRoots knownOrigins =
          let closureRoots = planningRoots ++ HSet.toList knownStageRRoots
                ++ Map.keys knownOrigins
              (closedLams, closedInsts) = pruneCompilationClosure env
                closureRoots specLams specInsts
              closedEntries = Map.toList closedLams ++ Map.toList closedInsts
              discoveredStageRRoots = HSet.fromList
                [ referencedName
                | item <- closedEntries
                , Just stageRLambda <- [stageRFor item]
                , referencedName <- collectStageRArtifactRefs
                    (Map.union specLams specInsts) stageRLambda
                ]
              discoveredOrigins = Map.fromListWith mergeOwners
                [ (instanceKey, [owner])
                | item@(owner, _) <- closedEntries
                , Just stageRLambda <- [stageRFor item]
                , instanceKey <- collectStageRInstanceRefs
                    targetName env stageRLambda
                ]
              -- Recompute the exact Stage-R roots admitted by the current
              -- closure. A monotonic union retains transient generic templates
              -- even after specialization rewrites every incoming edge.
              nextStageRRoots = discoveredStageRRoots
              nextOrigins = discoveredOrigins
          in if nextStageRRoots == knownStageRRoots
                && nextOrigins == knownOrigins
              then (closedLams, closedInsts, nextOrigins)
              else closeSpecializedClosure nextStageRRoots nextOrigins

        -- Phase B: Collect extern refs from specialized bodies
        targetExts = case Map.lookup targetName (targetExterns env) of
            Just te -> te
            Nothing -> Map.empty
        externRefs = collectExternRefs usedLams usedInsts targetExts

        -- Module provenance
        allReachableNames = Map.keys reachableLams ++ Map.keys reachableInsts
        origin = buildOriginMap allReachableNames
                    (loadedModules (currentModuleEnv state))

        -- Phase C: Detect unresolved implicit dispatch after specialization
        -- After SpecFull, user functions and specialized instances (keys with $)
        -- should have zero unresolved calls. Generic instances may still have
        -- some if specialization couldn't resolve all type params.
        compiledFuncs = Map.filterWithKey (\n lam -> not
            ( hasImplicit lam
           || maybe False hasImplicit (lookupLambda n env)
           || lambdaHasSemanticImplicit lam (lookupLambdaBinderInfo n env)
           || hasOpenRequirements lam
           || Map.member n targetExts
           || isTypeLevelBinderType (lamType lam))) usedLams
        hasOpenRequirements = Prelude.any containsOpenTypeVariable . lamRequires
        containsOpenTypeVariable = go []
          where
            go bound requirement = case requirement of
              Id name'@(first:_) -> first >= 'a' && first <= 'z'
                && name' `Prelude.notElem` bound
              App function arguments -> go bound function
                || Prelude.any (go bound) arguments
              NamedRef inner _ -> go bound inner
              Typed _ annotation -> go bound annotation
              LevelConstrained _ inner -> go bound inner
              Pi binder domain codomain -> go bound domain
                || go (maybe bound (:bound) binder) codomain
              Sigma binder domain codomain -> go bound domain
                || go (maybe bound (:bound) binder) codomain
              Telescope fields -> Prelude.any (go bound . snd) fields
              RecordType fields _ -> Prelude.any (go bound . snd) fields
              _ -> False
        specializedInsts = Map.filterWithKey (\k _ -> '$' `elem` k) usedInsts
        checkSet = Map.union compiledFuncs specializedInsts
        -- Compiled artifacts consume the exact specialized Stage-R body. A
        -- specialized map key has no same-named entry in the environment, so
        -- asking collectUnresolvedCalls to rediscover it used to fall back to
        -- the compatibility Surface copy and report dispatch already closed in
        -- Stage-R. Never make artifact admission depend on that stale view.
        unresolvedWithSource =
            [ (fname ++ " (" ++ show (lamSrcInfo lam) ++ ")", unresolvedName)
            | item@(fname, lam) <- Map.toList checkSet
            , Just stageRLambda <- [stageRFor item]
            , unresolvedName <- collectUnresolvedCallsR targetName env stageRLambda
            ]
        unresolved = nub [u ++ " in " ++ src | (src, u) <- unresolvedWithSource]

        -- Compiled targets require the typed Stage-R representation. Falling
        -- back to Surface here would reintroduce name/type guessing after TC.
        stageRIssues = nub $
            concatMap requireStageR
                [ (key, lam)
                | (key, lam) <- Map.toList usedLams
                , not (hasImplicit lam || hasOpenRequirements lam
                    || lambdaHasSemanticImplicit lam
                      (lookupLambdaBinderInfo key env))
                ]
            ++ concatMap checkExistingStageR (Map.toList usedInsts)
        requireStageR item@(key, _) = case stageRFor item of
            Nothing -> ["missing Stage-R for " ++ key]
            Just rlam -> prefixIssues key rlam
        -- Instance templates are not yet all stored by instance key. Enforce
        -- opacity when Stage-R exists, without misclassifying erased templates.
        checkExistingStageR item@(key, lam)
            | not (isRuntimeInstance lam) = []
            | otherwise = case stageRFor item of
                Nothing -> []
                Just rlam -> prefixIssues key rlam
        stageRFor (key, lam) =
          rewriteStageRFunctionCalls (Map.union specLams specInsts)
            . specializeElabLambdaTypes env key lam <$> baseStageR
          where
            baseStageR = case lookupStageR key of
              Just rlam -> Just rlam
              Nothing -> case specializationSourceName key >>= lookupStageR of
                Just rlam -> Just rlam
                Nothing -> lookupStageR (lamName lam)
        prefixIssues key rlam =
            [key ++ ": " ++ issue | issue <- validateStageRExpr (elabLamBody rlam)]
        isRuntimeInstance lam = body lam /= Intrinsic
            && body lam /= Derive && body lam /= UNDEFINED
        lookupStageR n = case Map.lookup n (topLambdasR env) of
            Just rlam -> Just rlam
            Nothing -> Map.lookup n (instanceLambdasR env)

        -- Generic semantic wrappers (for example Eq.==(a)) are planning
        -- scaffolding, not executable declarations. Checking them here would
        -- reject their intentionally open obligations even after every call
        -- site had selected closed evidence. Validate exactly the Stage-R
        -- closure admitted to the artifact instead.
        evidenceIssues = nub $ Prelude.concat
            [ collectEvidenceIssuesR targetName env key rlam
            | item@(key, _) <- Map.toList compiledFuncs ++ Map.toList usedInsts
            , Just rlam <- [stageRFor item]
            ]

        compiledFunctionsR = Map.fromList
            [ (key, stageRLambda)
            | item@(key, _) <- Map.toList compiledFuncs
            , Just stageRLambda <- [stageRFor item]
            ]
        compiledInstancesR = Map.fromList
            [ (key, stageRLambda)
            | item@(key, lam) <- Map.toList usedInsts
            , isRuntimeInstance lam
            , Just stageRLambda <- [stageRFor item]
            ]

    in CompilationPlan
        { cpFunctions    = compiledFuncs
        , cpInstances    = usedInsts
        , cpFunctionsR   = compiledFunctionsR
        , cpInstancesR   = compiledInstancesR
        , cpExternRefs   = externRefs
        , cpConstructors = reachCons
        , cpTypes        = reachTypes
        , cpEntryPoints  = entryPoints
        , cpModuleOrigin = origin
        , cpUnresolved   = unresolved
        , cpStageRIssues = stageRIssues
        , cpEvidenceIssues = evidenceIssues
        , cpInstanceRootOrigins = stageRInstanceRootOrigins
        }

-- | Recover the checked declaration that owns a compiler-generated
-- specialization. The suffix is an artifact identity; every preceding NUL
-- component remains part of the canonical instance key.
specializationSourceName :: Name -> Maybe Name
specializationSourceName = go []
  where
    go _ [] = Nothing
    go reversed ('\0':'$':_) = Just (Prelude.reverse reversed)
    go reversed (character:rest) = go (character:reversed) rest

-- | Project artifact-planning specialization decisions onto checked Stage-R.
-- Specialize still uses typed Surface lambdas to discover concrete clones, but
-- target lowering consumes only this rewritten immutable Stage-R graph. No
-- expression is re-elaborated and no Surface body can supply runtime meaning.
rewriteStageRFunctionCalls :: HashMap Name Lambda -> ElabLambda -> ElabLambda
rewriteStageRFunctionCalls plannedFunctions lambda = lambda
  { elabLamBody = rewrite (elabLamBody lambda) }
  where
    specializations = Map.fromListWith (++)
      [ (baseName, [(specializedName, specializedLambda)])
      | (specializedName, specializedLambda) <- Map.toList plannedFunctions
      , Just baseName <- [specializationSourceName specializedName]
      ]

    rewrite expression = case expression of
      EAnn value ty -> EAnn (rewrite value) ty
      ELam binders bodyExpr ty -> ELam binders (rewrite bodyExpr) ty
      EAction binders bodyExpr ty -> EAction binders (rewrite bodyExpr) ty
      ELet bindings bodyExpr -> ELet
        [(binder, rewrite value) | (binder, value) <- bindings]
        (rewrite bodyExpr)
      EProject field value ty -> EProject field (rewrite value) ty
      EIf condition yes no ty -> EIf (rewrite condition) (rewrite yes)
        (rewrite no) ty
      ECase alternatives ty -> ECase (Prelude.map rewriteAlternative alternatives) ty
      EPatternGuard check value -> EPatternGuard check (rewrite value)
      ECall callId origin kind headExpr arguments layout retTy ->
        let rewrittenHead = rewrite headExpr
            rewrittenArguments = Prelude.map rewriteArgument arguments
            selectedSpecialization = case kind of
              DirectCall -> elabHeadName rewrittenHead >>=
                (\baseName -> selectSpecialization baseName rewrittenArguments retTy)
              EvidenceCall InstanceWitness{witnessKey = selectedKey} ->
                selectSpecialization selectedKey rewrittenArguments retTy
              _ -> Nothing
            selectedHead = case kind of
              DirectCall -> maybe rewrittenHead
                (\specializedName -> renameHead origin specializedName rewrittenHead)
                selectedSpecialization
              _ -> rewrittenHead
            selectedKind = case (kind, selectedSpecialization) of
              (EvidenceCall witness@InstanceWitness{}, Just specializedName) ->
                EvidenceCall (witness { witnessKey = specializedName })
              _ -> kind
        in ECall callId origin selectedKind selectedHead rewrittenArguments layout retTy
      EArray values ty -> EArray (Prelude.map rewrite values) ty
      EList values -> EList (Prelude.map rewrite values)
      EVector values -> EVector (Prelude.map rewrite values)
      ETuple fields layout ty -> ETuple (Prelude.map rewriteField fields) layout ty
      EConstructor tag fields layout ty -> EConstructor tag
        (Prelude.map rewriteField fields) layout ty
      EExistentialPack witnesses hidden payload layout ty -> EExistentialPack
        witnesses hidden (rewrite payload) layout ty
      EExistentialUnpack hidden binder package bodyExpr layout ty ->
        EExistentialUnpack hidden binder (rewrite package) (rewrite bodyExpr)
          layout ty
      ESequence values -> ESequence (Prelude.map rewrite values)
      EBinding variable value -> EBinding variable (rewrite value)
      EUnary operator value ty -> EUnary operator (rewrite value) ty
      EBinary operator left right ty -> EBinary operator (rewrite left)
        (rewrite right) ty
      EReprCast value targetTy ty -> EReprCast (rewrite value) targetTy ty
      ECoerce value fromTy toTy -> ECoerce (rewrite value) fromTy toTy
      ERecordConstruct recordName fields ty -> ERecordConstruct recordName
        [(fieldName, rewrite value) | (fieldName, value) <- fields] ty
      ERecordUpdate base fields ty -> ERecordUpdate (rewrite base)
        [(fieldName, rewrite value) | (fieldName, value) <- fields] ty
      ERecordPattern recordName fields -> ERecordPattern recordName
        [(fieldName, rewrite value) | (fieldName, value) <- fields]
      EHandleWith bodyExpr handlers ty -> EHandleWith (rewrite bodyExpr)
        [installation { elabHandlerValue = rewrite
            (elabHandlerValue installation) } | installation <- handlers] ty
      EActionBlock statements ty -> EActionBlock
        (Prelude.map rewriteStatement statements) ty
      ETargetSwitch branches ty -> ETargetSwitch
        [(target, rewrite value) | (target, value) <- branches] ty
      EOverrideCall headExpr overrides arguments layout retTy -> EOverrideCall
        (rewrite headExpr)
        [(label, rewrite value) | (label, value) <- overrides]
        (Prelude.map rewriteArgument arguments) layout retTy
      other -> other

    rewriteArgument argument = argument
      { elabArgExpr = rewrite (elabArgExpr argument) }
    rewriteField field = field
      { elabFieldValue = rewrite (elabFieldValue field) }
    rewriteAlternative alternative = alternative
      { elabAltChecks = Prelude.map rewrite (elabAltChecks alternative)
      , elabAltBody = rewrite (elabAltBody alternative)
      }
    rewriteStatement statement = case statement of
      EActionBind binderName value -> EActionBind binderName (rewrite value)
      EActionLet binderName value -> EActionLet binderName (rewrite value)
      EActionExpr value -> EActionExpr (rewrite value)

    -- A generic result can carry specialization information that is absent
    -- from runtime arguments (for example, @renderer[a]() : a -> String@).
    -- Requiring one exact argument-and-result match also prevents HashMap
    -- iteration order from silently choosing among indistinguishable clones.
    selectSpecialization baseName arguments callResultType = do
      candidates <- Map.lookup baseName specializations
      let argumentTypes =
            [ stripType (preferExprType argument)
            | argument <- arguments
            , EM.binderRelevance (elabBinderInfo (elabArgBinder argument)) == EM.Runtime
            , EM.binderRole (elabBinderInfo (elabArgBinder argument))
                /= EM.EvidenceRole
            ]
          matches =
            [ candidate
            | candidate@(_, candidateLambda) <- candidates
            , let parameterTypes = Prelude.map (stripType . typ) $
                    Prelude.drop (Prelude.length (lamRequires candidateLambda)) $
                      Prelude.filter isRuntimeVar (params candidateLambda)
            , let evidencePrefix = Prelude.length argumentTypes - Prelude.length parameterTypes
            , evidencePrefix >= 0
            , evidencePrefix <= Prelude.length (lamRequires candidateLambda)
            , parameterTypes == Prelude.drop evidencePrefix argumentTypes
            , stripType (lamType candidateLambda) == stripType callResultType
            ]
      case matches of
        [(specializedName, _)] -> Just specializedName
        _ -> Nothing

    preferExprType argument = case elabExpressionType (elabArgExpr argument) of
      UNDEFINED -> elabBinderType (elabArgBinder argument)
      actual -> actual

    elabExpressionType expression = case expression of
      EAnn _ ty -> ty
      EProject _ _ ty -> ty
      EIf _ _ _ ty -> ty
      ECase _ ty -> ty
      ECall _ _ _ _ _ _ ty -> ty
      EArray _ ty -> ty
      ETuple _ _ ty -> ty
      EConstructor _ _ _ ty -> ty
      EExistentialPack _ _ _ _ ty -> ty
      EExistentialUnpack _ _ _ _ _ ty -> ty
      EUnary _ _ ty -> ty
      EBinary _ _ _ ty -> ty
      EReprCast _ _ ty -> ty
      ECoerce _ _ toTy -> toTy
      ERecordConstruct _ _ ty -> ty
      ERecordUpdate _ _ ty -> ty
      EHandleWith _ _ ty -> ty
      EActionBlock _ ty -> ty
      ETargetSwitch _ ty -> ty
      EOverrideCall _ _ _ _ ty -> ty
      ELit literal -> case literal of
        LInt _ -> Id "Int"
        LFloat _ -> Id "Float64"
        LString _ -> Id "String"
        LChar _ -> Id "Char"
        _ -> UNDEFINED
      _ -> UNDEFINED

    stripType expression = case expression of
      Typed _ annotation -> stripType annotation
      LevelConstrained _ inner -> stripType inner
      other -> other

    elabHeadName expression = case expression of
      EGlobal ref -> Just (elabRefName ref)
      EAnn inner _ -> elabHeadName inner
      _ -> Nothing

    renameHead callOrigin specializedName expression = case expression of
      EGlobal ref ->
        let specializedId = EM.mkSemanticId EM.CallSiteIdentity
              (Just (elabRefId ref)) (EM.originSource callOrigin)
              specializedName 0
        in EGlobal ref
          { elabRefId = specializedId
          , elabRefName = specializedName
          , elabRefOrigin = EM.childOrigin (elabRefOrigin ref) specializedId
          }
      EAnn inner ty -> EAnn (renameHead callOrigin specializedName inner) ty
      other -> other

-- | Compute the transitive closure of names reachable from entry points.
-- Uses selected target refinements when available.
-- Returns (reachable functions, reachable instance keys, constructors, types).
computeReachableSet :: [Name] -> Name -> MonomorphLevel -> Environment
                    -> (HashSet Name, HashSet Name, HashSet Name, HashSet Name)
computeReachableSet entryPoints targetName monoLevel env =
    go HSet.empty HSet.empty HSet.empty HSet.empty entryPoints
  where
    allElaboratedDeclarations = Map.union
        (topLambdasByRep ElabLambdaRep env)
        (instanceLambdasByRep ElabLambdaRep env)

    stageRRefs name = case Map.lookup name (topLambdasR env) of
      Just lambda -> collectStageRArtifactRefs allElaboratedDeclarations lambda
      Nothing -> case Map.lookup name (instanceLambdasR env) of
        Just lambda -> collectStageRArtifactRefs allElaboratedDeclarations lambda
        Nothing -> []

    -- Target instances for the specific backend (e.g., "native")
    tInstMap = case Map.lookup targetName (targetInstances env) of
        Just ti -> ti
        Nothing -> Map.empty

    -- Handler operations: effect op name → Lambda body
    handlerOpsMap = case Map.lookup targetName (targetHandlers env) of
        Nothing -> Map.empty
        Just handlers ->
            Map.fromList
                [ (lamName lam, lam)
                | (_handlerName, (_effectName, _params, impls)) <- Map.toList handlers
                , Function lam <- impls
                ]

    go funcs insts cons typs [] = (funcs, insts, cons, typs)
    go funcs insts cons typs (name:rest)
        | HSet.member name funcs = go funcs insts cons typs rest
        | HSet.member name insts = go funcs insts cons typs rest
        | Just (lam, _) <- lookupConstructor name env =
            -- Sum-type processing also installs a type-level lambda, and an
            -- implicit constructor may share the type's name (NonEmpty is a
            -- concrete example).  A value reference to that name denotes the
            -- constructor, so classify it before consulting topLambdas.
            let cons' = HSet.insert name cons
                typs' = case lamType lam of
                    Id tn -> HSet.insert tn typs
                    App (Id tn) _ -> HSet.insert tn typs
                    _ -> typs
            in go funcs insts cons' typs' rest
        | otherwise =
            case lookupLambdaRep ElabLambdaRep name env of
                Just lam | not (hasImplicit lam) ->
                    -- Concrete function: add it, collect its callees
                    let funcs' = HSet.insert name funcs
                        refs = collectLambdaRefs env lam ++ stageRRefs name
                        paramRefs = concatMap (collectSurfaceRefs env . val) (params lam)
                        newWork = filter (notVisited funcs' insts) (refs ++ paramRefs)
                    in go funcs' insts cons typs (newWork ++ rest)

                Just _lam ->
                    -- Implicit-param function (dispatch template like +, show, ==, effectSeq)
                    -- Mark as visited to prevent re-processing (critical for MonoFull
                    -- where instance body refs can reference back to implicit-param functions)
                    let funcs' = HSet.insert name funcs
                    -- Check handler ops first (effectSeq, putStrLn, etc.)
                        handlerBodyRefs = stageRRefs name ++ case Map.lookup name handlerOpsMap of
                            Just hLam -> collectLambdaRefs env hLam
                            Nothing -> []
                    -- Then check target instances (algebra methods like +, show)
                        targetInstKeys = findInstanceKeysForFunc name tInstMap
                        targetBodyRefs = concatMap
                            (\k -> case Map.lookup k tInstMap of
                                Just lam -> collectLambdaRefs env lam
                                Nothing -> [])
                            targetInstKeys
                    -- When MonoFull, also add instance keys (so they get compiled)
                    -- and follow their bodies for transitive refs
                        instanceKeysAndRefs = if monoLevel == MonoFull
                            then let instKeys = findInstanceKeysForFunc name (instanceLambdas env)
                                     nonIntrinsicKeys = filter (\k -> case Map.lookup k (instanceLambdas env) of
                                        Just il -> body il /= Intrinsic
                                        _ -> False) instKeys
                                     bodyRefs = concatMap (\k -> case lookupInstanceLambdaByKeyRep ElabLambdaRep k env of
                                        Just il | body il /= Intrinsic -> collectLambdaRefs env il
                                        _ -> []) instKeys
                                 in nonIntrinsicKeys ++ bodyRefs
                            else []
                        newWork = filter (notVisited funcs' insts)
                                    (handlerBodyRefs ++ targetBodyRefs ++ instanceKeysAndRefs)
                    in go funcs' insts cons typs (newWork ++ rest)

                Nothing ->
                    -- Not a top-level function. Check if it's an instance key.
                    case lookupInstanceLambdaByKeyRep ElabLambdaRep name env of
                        Just lam ->
                            let insts' = HSet.insert name insts
                                refs = collectLambdaRefs env lam ++ stageRRefs name
                                newWork = filter (notVisited funcs insts') refs
                            in go funcs insts' cons typs (newWork ++ rest)
                        Nothing ->
                            -- Unknown name (extern, builtin, etc.) — skip
                            go funcs insts cons typs rest

    notVisited funcs insts n = not (HSet.member n funcs) && not (HSet.member n insts)

-- | Checked declarations referenced by a target provider implementation must
-- enter the same reachability, specialization, evidence, and Stage-R closure
-- machinery as ordinary source functions. Provider operation identities are
-- deliberately excluded: calls to those remain semantic effect requests and
-- are discharged by 'EffectLowering', not compiled as helper functions.
--
-- Surface references make planning conservative before specialization, while
-- Stage-R references preserve the resolved declaration identities that are
-- authoritative at the executable boundary. Neither representation supplies
-- executable meaning here; the resulting roots still have to cross the normal
-- closed Stage-R artifact pipeline.
collectTargetProviderRoots :: Name -> Environment -> [Name]
collectTargetProviderRoots targetName env = nub
    [ referencedName
    | operation <- providerOperations
    , referencedName <- operationReferences operation
    , HSet.member referencedName checkedDeclarationNames
    , not (HSet.member referencedName providerOperationNames)
    ]
  where
    providerOperations =
      [ operation
      | (_handlerName, (_effectName, _parameters, members)) <-
          maybe [] Map.toList (Map.lookup targetName (targetHandlers env))
      , Function operation <- members
      ]
    providerOperationNames = HSet.fromList (Prelude.map lamName providerOperations)
    checkedDeclarations = Map.union
      (topLambdasByRep ElabLambdaRep env)
      (instanceLambdasByRep ElabLambdaRep env)
    checkedDeclarationNames = HSet.fromList (Map.keys checkedDeclarations)

    operationReferences operation =
      collectLambdaRefs env operation ++ case toStageRLambda env Map.empty
          (lamName operation, operation) of
        Nothing -> []
        Just (_, stageRLambda) ->
          collectStageRArtifactRefs checkedDeclarations stageRLambda

-- | Recompute the executable closure after monomorphization has replaced
-- candidate semantic calls with concrete function/instance keys.
pruneCompilationClosure :: Environment -> [Name] -> HashMap Name Lambda
                        -> HashMap Name Lambda
                        -> (HashMap Name Lambda, HashMap Name Lambda)
pruneCompilationClosure env roots funcs insts =
    ( Map.filterWithKey (\k _ -> HSet.member k usedFuncs) funcs
    , Map.filterWithKey (\k _ -> HSet.member k usedInsts) insts
    )
  where
    (usedFuncs, usedInsts) = visit HSet.empty HSet.empty roots

    visit seenF seenI [] = (seenF, seenI)
    visit seenF seenI (n:rest)
        | HSet.member n seenF || HSet.member n seenI = visit seenF seenI rest
        | Just lam <- Map.lookup n funcs =
            let seenF' = HSet.insert n seenF
                refs = collectLambdaRefs env lam
            in visit seenF' seenI (refs ++ rest)
        | Just lam <- Map.lookup n insts =
            let seenI' = HSet.insert n seenI
                refs = collectLambdaRefs env lam
            in visit seenF seenI' (refs ++ rest)
        | otherwise = visit seenF seenI rest

-- | Collect executable artifact identities from the authoritative rewritten
-- Stage-R graph. Surface reachability remains useful before specialization,
-- but it cannot decide the final artifact closure: elaboration can expose
-- direct calls and specialization can replace evidence with generated keys
-- that are not present in the Surface body.
collectStageRArtifactRefs :: HashMap Name Lambda -> ElabLambda -> [Name]
collectStageRArtifactRefs planned lam = nub (go (elabLamBody lam))
  where
    admit name = [name | Map.member name planned]

    go expression = case expression of
      EVar _ -> []
      EGlobal ref -> admit (elabRefName ref)
      EAnn value _ -> go value
      ELam _ bodyExpr _ -> go bodyExpr
      EAction _ bodyExpr _ -> go bodyExpr
      ELet bindings bodyExpr -> Prelude.concatMap (go . snd) bindings
        ++ go bodyExpr
      EProject _ value _ -> go value
      EIf condition yes no _ -> go condition ++ go yes ++ go no
      ECase alternatives _ -> Prelude.concatMap goAlternative alternatives
      EPatternGuard _ value -> go value
      ECall _ _ kind headExpr arguments _ _ ->
        witnessRef kind ++ go headExpr
          ++ Prelude.concatMap (go . elabArgExpr) arguments
      EArray values _ -> Prelude.concatMap go values
      EList values -> Prelude.concatMap go values
      EVector values -> Prelude.concatMap go values
      ETuple fields _ _ -> Prelude.concatMap (go . elabFieldValue) fields
      EConstructor _ fields _ _ -> Prelude.concatMap (go . elabFieldValue) fields
      EExistentialPack _ _ payload _ _ -> go payload
      EExistentialUnpack _ _ package bodyExpr _ _ -> go package ++ go bodyExpr
      ESequence values -> Prelude.concatMap go values
      EBinding _ value -> go value
      EUnary _ value _ -> go value
      EBinary _ left right _ -> go left ++ go right
      EReprCast value _ _ -> go value
      ECoerce value _ _ -> go value
      ERecordConstruct _ fields _ -> Prelude.concatMap (go . snd) fields
      ERecordUpdate base fields _ -> go base
        ++ Prelude.concatMap (go . snd) fields
      ERecordPattern _ fields -> Prelude.concatMap (go . snd) fields
      EHandleWith bodyExpr handlers _ -> go bodyExpr
        ++ Prelude.concatMap (go . elabHandlerValue) handlers
      EActionBlock statements _ -> Prelude.concatMap goStatement statements
      ETargetSwitch branches _ -> Prelude.concatMap (go . snd) branches
      EOverrideCall headExpr overrides arguments _ _ -> go headExpr
        ++ Prelude.concatMap (go . snd) overrides
        ++ Prelude.concatMap (go . elabArgExpr) arguments
      _ -> []

    witnessRef (EvidenceCall witness@InstanceWitness{}) =
      admit (witnessKey witness)
    witnessRef _ = []

    goAlternative alternative =
      Prelude.concatMap go (elabAltChecks alternative) ++ go (elabAltBody alternative)
    goStatement statement = case statement of
      EActionBind _ value -> go value
      EActionLet _ value -> go value
      EActionExpr value -> go value

-- | Find all instance keys in a map that are for a given function name.
-- Instance keys are "funcName\0type1\0type2", so we check the prefix.
findInstanceKeysForFunc :: Name -> HashMap Name a -> [Name]
findInstanceKeysForFunc funcName m =
    let prefix = funcName ++ "\0"
    in [k | k <- Map.keys m, funcName == k || take (length prefix) k == prefix]

-- | Collect all function/constructor name references from a Surface expression.
-- This is a simple recursive walk that finds all Id references and call targets.
collectSurfaceRefs :: Environment -> Expr -> [Name]
collectSurfaceRefs env = collectSurfaceRefsWithScope env HSet.empty

collectLambdaRefs :: Environment -> Lambda -> [Name]
collectLambdaRefs env lam =
    let bound = HSet.fromList
            (Prelude.map name (params lam) ++ effectResultLabels (lamType lam))
        defaults = concatMap (collectSurfaceRefsWithScope env HSet.empty . val) (params lam)
    in defaults ++ collectSurfaceRefsWithScope env bound (body lam)

collectSurfaceRefsWithScope :: Environment -> HashSet Name -> Expr -> [Name]
collectSurfaceRefsWithScope env = go
  where
    go scope (Id n)
        | HSet.member n scope = []
        | otherwise = [n]
    go scope (App (Id n) args) =
        (if HSet.member n scope then [] else [n]) ++ concatMap (go scope) args
    go scope (App f args) = go scope f ++ concatMap (go scope) args
    go scope (Function lam) = goLambda scope lam
    go scope (LetIn binds bodyExpr) = goLets scope binds
      where
        goLets current [] = go current bodyExpr
        goLets current ((v, rhs):rest) =
            go current rhs ++ goLets (HSet.insert (name v) current) rest
    go scope (Typed e _) = go scope e
    go scope (ExpandedCase checks bodyExpr _) = concatMap (goPC scope) checks ++ go scope bodyExpr
    go scope (PatternMatches cases) = concatMap (go scope) cases
    go scope (CaseOf cv ex _) = concatMap (go scope . val) cv ++ go scope ex
    go scope (ConTuple (ConsTag cn _) args) = cn : concatMap (go scope) args
    go scope (NTuple fields) = concatMap (go scope . snd) fields
    go scope (DeclBlock exprs) = concatMap (go scope) exprs
    go scope (Statements exprs) = concatMap (go scope) exprs
    go scope (Binding v) = go scope (val v)
    go scope (Action lam) = goLambda scope lam
    go scope (ActionBlock stmts) = goActions scope stmts
    go scope (IfThenElse c t e) = go scope c ++ go scope t ++ go scope e
    go scope (BinaryOp _ l r) = go scope l ++ go scope r
    go scope (UnaryOp _ e) = go scope e
    go scope (RecFieldAccess _ e) = go scope e
    go scope (ReprCast e targetTy) =
        let sourceTy = expressionType e
            edgeRef = case resolveReprCast sourceTy targetTy env of
              Right (ReprToStorage, evidence) ->
                [reprToStorageKey evidence]
              Right (ReprFromStorage, evidence) ->
                [reprFromStorageKey evidence]
              Left _ -> []
        in edgeRef ++ go scope e
    go scope (SubtypeCoerce e _ _) = go scope e
    go scope (ArrayLit es) = concatMap (go scope) es
    go scope (RecordConstruct _ fields) = concatMap (go scope . snd) fields
    go scope (RecordUpdate base fields) = go scope base ++ concatMap (go scope . snd) fields
    go scope (RecordPattern _ fields) = concatMap (go scope . snd) fields
    go scope (HandleWith computation handlers) =
        go scope computation ++ Prelude.concatMap (go scope . snd) handlers
    go scope (OverrideApp function overrides arguments) =
        go scope function ++ concatMap (go scope . snd) overrides
          ++ concatMap (go scope) arguments
    go scope (ExistentialPack witnesses payload _) = concatMap (go scope) witnesses ++ go scope payload
    go scope (Unpack package witness payload bodyExpr) =
        go scope package ++ go (HSet.insert payload (HSet.insert witness scope)) bodyExpr
    go scope (Instance _ _ _ impls _) = concatMap (go scope) impls
    go _ _ = []  -- Lit, U, UNDEFINED, Intrinsic, Implicit, etc.

    goLambda outer lam =
        let localNames = Prelude.map name (params lam)
              ++ effectResultLabels (lamType lam)
            local = Prelude.foldr HSet.insert outer localNames
            defaults = concatMap (go outer . val) (params lam)
        in defaults ++ go local (body lam)

    goPC scope (PatternGuard _ e) = go scope e
    goPC _ _ = []

    goActions _ [] = []
    goActions scope (statement:rest) = case statement of
      ActionExpr e -> go scope e ++ goActions scope rest
      ActionBind n e -> go scope e ++ goActions (HSet.insert n scope) rest
      ActionLet n e -> go scope e ++ goActions (HSet.insert n scope) rest

    expressionType (Typed _ ty) = ty
    expressionType (LevelConstrained _ ty) = ty
    expressionType _ = UNDEFINED

effectResultLabels :: Expr -> [Name]
effectResultLabels expression = case expression of
    EffType row _ -> rowLabels row
    Pi _ _ result -> effectResultLabels result
    Typed _ ty -> effectResultLabels ty
    LevelConstrained _ ty -> effectResultLabels ty
    _ -> []
  where
    rowLabels (RowExtend label _ rest) = label : rowLabels rest
    rowLabels _ = []

-- | Collect extern function references from monomorphized lambda bodies.
-- After monomorphization, implicit-param calls have been resolved to extern names
-- (like __add_i64). This function finds which externs are actually used.
collectExternRefs :: HashMap Name Lambda    -- ^ Monomorphized top-level functions
                  -> HashMap Name Lambda    -- ^ Monomorphized instance functions
                  -> HashMap Name a         -- ^ Target extern declarations
                  -> HashSet Name
collectExternRefs topLams instLams targetExts =
    let allBodies = map body (Map.elems topLams) ++ map body (Map.elems instLams)
        allRefs = concatMap (collectBodyRefs) allBodies
    in HSet.fromList [r | r <- allRefs, Map.member r targetExts]
  where
    -- Simpler ref collection — just find all Id/App targets
    collectBodyRefs (Id n) = [n]
    collectBodyRefs (App (Id n) args) = n : concatMap collectBodyRefs args
    collectBodyRefs (App f args) = collectBodyRefs f ++ concatMap collectBodyRefs args
    collectBodyRefs (Function lam) = collectBodyRefs (body lam)
    collectBodyRefs (LetIn binds bodyExpr) = concatMap (collectBodyRefs . snd) binds ++ collectBodyRefs bodyExpr
    collectBodyRefs (Typed e _) = collectBodyRefs e
    collectBodyRefs (ExpandedCase checks bodyExpr _) =
        concatMap goPC' checks ++ collectBodyRefs bodyExpr
    collectBodyRefs (PatternMatches cases) = concatMap collectBodyRefs cases
    collectBodyRefs (CaseOf cv ex _) = concatMap (collectBodyRefs . val) cv ++ collectBodyRefs ex
    collectBodyRefs (ConTuple _ args) = concatMap collectBodyRefs args
    collectBodyRefs (NTuple fields) = concatMap (collectBodyRefs . snd) fields
    collectBodyRefs (IfThenElse c t e) = collectBodyRefs c ++ collectBodyRefs t ++ collectBodyRefs e
    collectBodyRefs (BinaryOp _ l r) = collectBodyRefs l ++ collectBodyRefs r
    collectBodyRefs (ActionBlock stmts) = concatMap goAS' stmts
    collectBodyRefs (RecFieldAccess _ e) = collectBodyRefs e
    collectBodyRefs (ArrayLit es) = concatMap collectBodyRefs es
    collectBodyRefs _ = []

    goPC' (PatternGuard _ e) = collectBodyRefs e
    goPC' _ = []

    goAS' (ActionExpr e) = collectBodyRefs e
    goAS' (ActionBind _ e) = collectBodyRefs e
    goAS' (ActionLet _ e) = collectBodyRefs e

-- | Build a map from function names to their source module key.
-- Scans loadedModules to find which module's name set contains each function.
buildOriginMap :: [Name] -> HashMap String ModuleEnv -> HashMap Name String
buildOriginMap names modules =
    Map.fromList [(n, modKey)
        | n <- names
        , (modKey, menv) <- Map.toList modules
        , Set.member n (publicNames menv) || Set.member n (privateNames menv)
        ]

-- | Collect names of dispatch calls that remain unresolved after monomorphization /
-- specialization. This must be target-aware: some dispatch heads (like effectSeq)
-- are provided by target handlers rather than top-level implicit functions.
collectUnresolvedCalls :: Name -> Environment -> Lambda -> [Name]
collectUnresolvedCalls targetName env lam =
    case Map.lookup (lamName lam) (topLambdasR env) of
        Just rlam -> collectUnresolvedCallsR targetName env rlam
        Nothing -> goSurface (body lam)
  where
    handlerOps = buildHandlerOpsMap targetName env

    isUnresolvedDispatchHead n =
        case lookupLambdaRep ElabLambdaRep n env of
            Just fun ->
                let infos = lookupAnyLambdaBinderInfo n env
                    hasSemanticImplicit = or
                        [ binderVisibility bi == EM.Implicit && isSemanticRole (binderRole bi)
                        | bi <- take (length (params fun)) (infos ++ repeat defaultExplicitBinderInfo)
                        ]
                in hasSemanticImplicit || Map.member n handlerOps
            Nothing -> Map.member n handlerOps

    goSurface (App (Id n) args) =
        let self = if isUnresolvedDispatchHead n then [n] else []
        in self ++ concatMap goSurface args
    goSurface (App f args) = goSurface f ++ concatMap goSurface args
    goSurface (Function inner) = goSurface (body inner)
    goSurface (LetIn binds bodyExpr) = concatMap (goSurface . snd) binds ++ goSurface bodyExpr
    goSurface (ExpandedCase checks bodyExpr _) = concatMap goPC checks ++ goSurface bodyExpr
    goSurface (PatternMatches cases) = concatMap goSurface cases
    goSurface (CaseOf cv ex _) = concatMap (goSurface . val) cv ++ goSurface ex
    goSurface (ConTuple _ args) = concatMap goSurface args
    goSurface (NTuple fields) = concatMap (goSurface . snd) fields
    goSurface (IfThenElse c t e) = goSurface c ++ goSurface t ++ goSurface e
    goSurface (BinaryOp _ l r) = goSurface l ++ goSurface r
    goSurface (ActionBlock stmts) = concatMap goAS stmts
    goSurface (RecFieldAccess _ e) = goSurface e
    goSurface (ArrayLit es) = concatMap goSurface es
    goSurface (Typed e _) = goSurface e
    goSurface (ReprCast e _) = goSurface e
    goSurface (SubtypeCoerce e _ _) = goSurface e
    goSurface _ = []

    goPC (PatternGuard _ e) = goSurface e
    goPC _ = []

    goAS (ActionExpr e) = goSurface e
    goAS (ActionBind _ e) = goSurface e
    goAS (ActionLet _ e) = goSurface e

-- | Canonical instance functions referenced by typed Stage-R. Target-owned
-- providers are adapted inline by ElabToCLM and therefore are not compilation
-- roots here.
collectStageRInstanceRefs :: Name -> Environment -> ElabLambda -> [Name]
collectStageRInstanceRefs targetName env lam = nub (go (elabLamBody lam))
  where
    rootTypes = Map.fromList
      [(elabBinderName binder, elabBinderType binder) | binder <- elabLamBinders lam]
    targetProviderMap = Maybe.fromMaybe Map.empty
      (Map.lookup targetName (targetInstances env))
    canonicalKey [] = []
    canonicalKey (key:rest)
      | Map.member key targetProviderMap = []
      | Map.member key (instanceLambdas env) = [key]
      | otherwise = canonicalKey rest
    semanticKeys methodName typeNames tag = nub
      [ mkInstanceKey methodName typeNames tag
      , mkInstanceKey methodName (nub typeNames) tag
      ]
    inferredKeys methodName arguments retTy =
      let argumentTypes = Maybe.mapMaybe
            (typeHeadName . elabBinderType . elabArgBinder) arguments
          uniqueArguments = nub argumentTypes
          resultTypes = maybe [] pure (typeHeadName retTy)
          combinedTypes = nub (uniqueArguments ++ resultTypes)
          key typeNames = mkInstanceKey methodName typeNames Nothing
      in nub $ [key combinedTypes, key uniqueArguments]
          ++ [key [typeName] | typeName <- uniqueArguments]
          ++ [key [typeName] | typeName <- resultTypes]
    callRefs kind headExpr arguments retTy = case kind of
      SemanticCall obligation -> canonicalKey
        (semanticKeys (oblMethod obligation) (oblTypeArgs obligation) (oblTag obligation))
      EvidenceCall witness@InstanceWitness{} ->
        let key = witnessKey witness
        in [key | Map.member key (instanceLambdas env)
                  && not (Map.member key targetProviderMap)]
      EvidenceFailureCall _ -> []
      DirectCall -> case elabHeadName headExpr of
        Just methodName -> canonicalKey
          (inferredKeys methodName arguments retTy)
        Nothing -> []
      _ -> []

    materializedEvidenceRefs headExpr arguments retTy =
      case elabHeadName headExpr >>= lookupStageRLambda of
        Nothing -> []
        Just callee -> Prelude.concatMap (materialize callee)
          (elabLamEvidence callee)
      where
        lookupStageRLambda functionName = case Map.lookup functionName (topLambdasR env) of
          Just callee -> Just callee
          Nothing -> Map.lookup functionName (instanceLambdasR env)
        materialize callee evidenceItem =
          let ordinaryBinders =
                [ binder
                | binder <- elabLamBinders callee
                , EM.binderRole (elabBinderInfo binder) /= EM.EvidenceRole
                , EM.binderRelevance (elabBinderInfo binder) == EM.Runtime
                ]
              typeVariables = oblTypeArgs (elabEvidenceObligation evidenceItem)
              substitutions = Map.fromListWith keepConsistent (Prelude.concat
                [ matchEvidenceTypeVariables typeVariables
                    (elabBinderType binder)
                    (argumentType argument)
                | (binder, argument) <- zip ordinaryBinders arguments
                ] ++ matchEvidenceTypeVariables typeVariables
                  (elabLamType callee) retTy)
              obligation = elabEvidenceObligation evidenceItem
              concreteTypes =
                [ Maybe.fromMaybe (Id typeName) (Map.lookup typeName substitutions)
                | typeName <- oblTypeArgs obligation
                ]
          in case resolveEvidence (oblClass obligation) concreteTypes
                    (oblTag obligation) env of
              EvidenceResolved evidenceMatch ->
                let candidate = matchedEvidence evidenceMatch
                    providerNames = evidenceProviderTypeNames evidenceMatch
                in Prelude.concat
                  [ canonicalKey [mkInstanceKey methodName providerNames
                      (evidenceTag candidate)]
                  | methodName <- evidenceMethods candidate
                  ]
              _ -> []
        keepConsistent replacement existing
          | replacement == existing = replacement
          | otherwise = existing
        argumentType argument =
          let expressionType = stageRExprType (elabArgExpr argument)
          in if expressionType == UNDEFINED
              then elabBinderType (elabArgBinder argument)
              else expressionType

    elabHeadName expression = case expression of
      EGlobal ref -> Just (elabRefName ref)
      EAnn inner _ -> elabHeadName inner
      EProject (fieldName, _) _ _ -> Just fieldName
      _ -> Nothing
    typeHeadName typeExpr = case typeExpr of
      Id typeName -> Just typeName
      App headExpr _ -> typeHeadName headExpr
      Typed _ ty -> typeHeadName ty
      LevelConstrained _ ty -> typeHeadName ty
      _ -> Nothing

    stageRExprType expression = case expression of
      EAnn _ ty -> ty
      EVar ref -> Maybe.fromMaybe UNDEFINED (Map.lookup (elabRefName ref) rootTypes)
      EGlobal ref -> maybe UNDEFINED lamType (lookupLambda (elabRefName ref) env)
      ECall _ _ _ _ _ _ ty -> ty
      EArray _ ty -> ty
      ETuple _ _ ty -> ty
      EConstructor _ _ _ ty -> ty
      EExistentialPack _ _ _ _ ty -> ty
      EExistentialUnpack _ _ _ _ _ ty -> ty
      EProject _ _ ty -> ty
      EIf _ _ _ ty -> ty
      ECase _ ty -> ty
      EUnary _ _ ty -> ty
      EBinary _ _ _ ty -> ty
      EReprCast _ _ ty -> ty
      ECoerce _ _ ty -> ty
      ERecordConstruct _ _ ty -> ty
      ERecordUpdate _ _ ty -> ty
      EHandleWith _ _ ty -> ty
      EActionBlock _ ty -> ty
      ETargetSwitch _ ty -> ty
      EOverrideCall _ _ _ _ ty -> ty
      ELit literal -> case literal of
        LInt _ -> Id "Int"
        LFloat _ -> Id "Float64"
        LString _ -> Id "String"
        LChar _ -> Id "Char"
        _ -> UNDEFINED
      _ -> UNDEFINED

    reprRef value targetTy = case resolveReprCast
            (stageRExprType value) targetTy env of
      Right (ReprToStorage, evidence) -> [reprToStorageKey evidence]
      Right (ReprFromStorage, evidence) -> [reprFromStorageKey evidence]
      Left _ -> []

    go (EAnn e _) = go e
    go (ELam _ e _) = go e
    go (EAction _ e _) = go e
    go (ELet binds bodyExpr) = Prelude.concatMap (go . snd) binds ++ go bodyExpr
    go (EProject _ e _) = go e
    go (EIf condition ifTrue ifFalse _) = go condition ++ go ifTrue ++ go ifFalse
    go (ECase alternatives _) = Prelude.concatMap goAlternative alternatives
    go (EPatternGuard _ e) = go e
    go (ECall _ _ kind headExpr arguments _ retTy) =
      callRefs kind headExpr arguments retTy
        ++ materializedEvidenceRefs headExpr arguments retTy
        ++ go headExpr ++ Prelude.concatMap (go . elabArgExpr) arguments
    go (EArray values _) = Prelude.concatMap go values
    go (EList values) = Prelude.concatMap go values
    go (EVector values) = Prelude.concatMap go values
    go (ETuple fields _ _) = Prelude.concatMap (go . elabFieldValue) fields
    go (EConstructor _ fields _ _) = Prelude.concatMap (go . elabFieldValue) fields
    go (EExistentialPack _ _ payload _ _) = go payload
    go (EExistentialUnpack _ _ package bodyExpr _ _) = go package ++ go bodyExpr
    go (ESequence values) = Prelude.concatMap go values
    go (EBinding _ e) = go e
    go (EUnary _ e _) = go e
    go (EBinary _ left right _) = go left ++ go right
    go (EReprCast e targetTy _) = reprRef e targetTy ++ go e
    go (ECoerce e _ _) = go e
    go (ERecordConstruct _ fields _) = Prelude.concatMap (go . snd) fields
    go (ERecordUpdate base fields _) = go base ++ Prelude.concatMap (go . snd) fields
    go (ERecordPattern _ fields) = Prelude.concatMap (go . snd) fields
    go (EHandleWith bodyExpr handlers _) = go bodyExpr
      ++ Prelude.concatMap (go . elabHandlerValue) handlers
    go (EActionBlock statements _) = Prelude.concatMap goStatement statements
    go (ETargetSwitch branches _) = Prelude.concatMap (go . snd) branches
    go (EOverrideCall headExpr overrides arguments _ _) =
      go headExpr ++ Prelude.concatMap (go . snd) overrides
        ++ Prelude.concatMap (go . elabArgExpr) arguments
    go _ = []

    goAlternative alternative =
      Prelude.concatMap go (elabAltChecks alternative) ++ go (elabAltBody alternative)
    goStatement (EActionBind _ e) = go e
    goStatement (EActionLet _ e) = go e
    goStatement (EActionExpr e) = go e

collectEvidenceIssuesR :: Name -> Environment -> Name -> ElabLambda
                       -> [EvidencePlanIssue]
collectEvidenceIssuesR targetName env owner lam = go (elabLamBody lam)
  where
    issue origin failure = EvidencePlanIssue owner (EM.originSource origin) failure

    targetProviderMap = Maybe.fromMaybe Map.empty
      (Map.lookup targetName (targetInstances env))

    exactProviderExists obligation requestedTypes methodName =
      let requestedNames = Prelude.map semanticTypeKey requestedTypes
          obligationNames = oblTypeArgs obligation
          candidateTypeNames = nub [requestedNames, obligationNames]
          candidateKeys =
            [ mkInstanceKey methodName typeNames (oblTag obligation)
            | typeNames <- candidateTypeNames
            , not (Prelude.null typeNames)
            ]
      in Prelude.any (\key -> Map.member key targetProviderMap
            || Map.member key (instanceLambdas env)) candidateKeys

    lexicalBinders = elabLamBinders lam ++ collectLexicalBinders (elabLamBody lam)

    expressionType expression = case expression of
      EAnn inner ty -> preferConcreteInner ty (expressionType inner)
      EVar ref -> Maybe.fromMaybe UNDEFINED $
        Maybe.listToMaybe
          [ elabBinderType binder
          | binder <- lexicalBinders
          , elabBinderId binder == elabRefId ref
          ] `orElse` Maybe.listToMaybe
          [ elabBinderType binder
          | binder <- lexicalBinders
          , elabBinderName binder == elabRefName ref
          ]
      EGlobal ref -> case lookupConstructor (elabRefName ref) env of
        Just (constructor, _) -> lamType constructor
        Nothing -> maybe UNDEFINED lamType
          (lookupLambdaRep ElabLambdaRep (elabRefName ref) env)
      EProject _ _ ty -> ty
      EIf _ _ _ ty -> ty
      ECase _ ty -> ty
      ECall _ _ _ _ _ _ ty -> ty
      EArray _ ty -> ty
      ETuple _ _ ty -> ty
      EConstructor _ _ _ ty -> ty
      EExistentialPack _ _ _ _ ty -> ty
      EExistentialUnpack _ _ _ _ _ ty -> ty
      EUnary _ _ ty -> ty
      EBinary _ _ _ ty -> ty
      EReprCast _ _ ty -> ty
      ECoerce _ _ toTy -> toTy
      ERecordConstruct _ _ ty -> ty
      ERecordUpdate _ _ ty -> ty
      EHandleWith _ _ ty -> ty
      EActionBlock _ ty -> ty
      ETargetSwitch _ ty -> ty
      EOverrideCall _ _ _ _ ty -> ty
      ELit literal -> literalType literal
      _ -> UNDEFINED

    preferConcreteInner annotation innerType = case annotation of
      Id (first:_)
        | first >= 'a' && first <= 'z' && innerType /= UNDEFINED -> innerType
      UNDEFINED -> innerType
      _ -> annotation

    orElse (Just value) _ = Just value
    orElse Nothing fallback = fallback

    literalType literal = case literal of
      LInt _ -> Id "Int"
      LFloat _ -> Id "Float64"
      LChar _ -> Id "Char"
      LString _ -> Id "String"
      LInt8 _ -> Id "Int8"
      LInt16 _ -> Id "Int16"
      LInt32 _ -> Id "Int32"
      LInt64 _ -> Id "Int64"
      LWord8 _ -> Id "UInt8"
      LWord16 _ -> Id "UInt16"
      LWord32 _ -> Id "UInt32"
      LWord64 _ -> Id "UInt64"
      _ -> UNDEFINED

    collectLexicalBinders expression = case expression of
      ELam binders bodyExpr _ -> binders ++ collectLexicalBinders bodyExpr
      EAction binders bodyExpr _ -> binders ++ collectLexicalBinders bodyExpr
      ELet bindings bodyExpr -> Prelude.map fst bindings
        ++ Prelude.concatMap (collectLexicalBinders . snd) bindings
        ++ collectLexicalBinders bodyExpr
      EProject _ value _ -> collectLexicalBinders value
      EIf condition trueBranch falseBranch _ ->
        collectLexicalBinders condition ++ collectLexicalBinders trueBranch
          ++ collectLexicalBinders falseBranch
      ECase alternatives _ -> Prelude.concatMap
        (\alternative ->
          Prelude.concatMap collectLexicalBinders (elabAltChecks alternative)
            ++ collectLexicalBinders (elabAltBody alternative)) alternatives
      EPatternGuard _ value -> collectLexicalBinders value
      ECall _ _ _ headExpr arguments _ _ -> collectLexicalBinders headExpr
        ++ Prelude.concatMap (collectLexicalBinders . elabArgExpr) arguments
      EArray values _ -> Prelude.concatMap collectLexicalBinders values
      EList values -> Prelude.concatMap collectLexicalBinders values
      EVector values -> Prelude.concatMap collectLexicalBinders values
      ETuple fields _ _ -> Prelude.map elabFieldBinder fields
        ++ Prelude.concatMap (collectLexicalBinders . elabFieldValue) fields
      EConstructor _ fields _ _ -> Prelude.map elabFieldBinder fields
        ++ Prelude.concatMap (collectLexicalBinders . elabFieldValue) fields
      EExistentialPack _ hidden payload _ _ -> hidden
        ++ collectLexicalBinders payload
      EExistentialUnpack hidden payloadBinder package bodyExpr _ _ ->
        hidden ++ [payloadBinder] ++ collectLexicalBinders package
          ++ collectLexicalBinders bodyExpr
      ESequence values -> Prelude.concatMap collectLexicalBinders values
      EBinding _ value -> collectLexicalBinders value
      EUnary _ value _ -> collectLexicalBinders value
      EBinary _ left right _ ->
        collectLexicalBinders left ++ collectLexicalBinders right
      EReprCast value _ _ -> collectLexicalBinders value
      ECoerce value _ _ -> collectLexicalBinders value
      ERecordConstruct _ fields _ ->
        Prelude.concatMap (collectLexicalBinders . snd) fields
      ERecordUpdate value fields _ -> collectLexicalBinders value
        ++ Prelude.concatMap (collectLexicalBinders . snd) fields
      ERecordPattern _ fields ->
        Prelude.concatMap (collectLexicalBinders . snd) fields
      EHandleWith value handlers _ ->
        collectLexicalBinders value
          ++ Prelude.concatMap (collectLexicalBinders . elabHandlerValue) handlers
      EActionBlock statements _ -> Prelude.concatMap statementBinders statements
      ETargetSwitch branches _ ->
        Prelude.concatMap (collectLexicalBinders . snd) branches
      EOverrideCall headExpr overrides arguments _ _ ->
        collectLexicalBinders headExpr
          ++ Prelude.concatMap (collectLexicalBinders . snd) overrides
          ++ Prelude.concatMap (collectLexicalBinders . elabArgExpr) arguments
      EAnn value _ -> collectLexicalBinders value
      _ -> []

    statementBinders statement = case statement of
      EActionBind _ value -> collectLexicalBinders value
      EActionLet _ value -> collectLexicalBinders value
      EActionExpr value -> collectLexicalBinders value

    classify origin obligation requestedTypes requiredMethods =
      case resolveEvidence (oblClass obligation) requestedTypes
             (oblTag obligation) env of
        EvidenceMissing
          | Prelude.all (exactProviderExists obligation requestedTypes)
              requiredMethods -> []
          | otherwise -> [issue origin (EvidenceFailure EvidenceNotFound
              obligation requestedTypes [])]
        EvidenceAmbiguous candidates -> [issue origin (EvidenceFailure
          EvidenceResolutionAmbiguous obligation requestedTypes
          (Prelude.map (evidenceHeadText . matchedEvidence) candidates))]
        EvidenceResolved evidenceMatch ->
          let declaration = matchedEvidence evidenceMatch
          in [ issue origin (EvidenceFailure EvidenceMethodMissing
                 (obligation { oblMethod = methodName }) requestedTypes
                 [evidenceHeadText declaration])
             | methodName <- requiredMethods
             , methodName `Prelude.notElem` evidenceMethods declaration
             , not (exactProviderExists obligation requestedTypes methodName)
             ]

    materialized origin headExpr arguments retTy =
      case headName headExpr >>= lookupStageRLambda of
        Nothing -> []
        Just callee -> Prelude.concatMap (forEvidence callee)
          (elabLamEvidence callee)
      where
        forEvidence callee evidenceItem =
          let obligation = elabEvidenceObligation evidenceItem
              typeVariables = oblTypeArgs obligation
              ordinaryBinders =
                [ binder
                | binder <- elabLamBinders callee
                , EM.binderRole (elabBinderInfo binder) /= EM.EvidenceRole
                , EM.binderRelevance (elabBinderInfo binder) == EM.Runtime
                ]
              substitutions = Map.fromListWith keepConsistent $
                Prelude.concat
                  [ matchEvidenceTypeVariables typeVariables
                      (elabBinderType binder)
                      (let actualType = expressionType (elabArgExpr argument)
                       in if actualType == UNDEFINED
                            then elabBinderType (elabArgBinder argument)
                            else actualType)
                  | (binder, argument) <- zip ordinaryBinders arguments
                  ] ++ matchEvidenceTypeVariables typeVariables
                    (elabLamType callee) retTy
              requestedTypes =
                [ Maybe.fromMaybe (Id typeVariable)
                    (Map.lookup typeVariable substitutions)
                | typeVariable <- typeVariables
                ]
          in classify origin obligation requestedTypes
               (elabEvidenceMembers evidenceItem)

    lookupStageRLambda functionName = case Map.lookup functionName (topLambdasR env) of
      Just callee -> Just callee
      Nothing -> Map.lookup functionName (instanceLambdasR env)

    headName expression = case expression of
      EGlobal ref -> Just (elabRefName ref)
      EAnn inner _ -> headName inner
      _ -> Nothing

    keepConsistent replacement existing
      | replacement == existing = replacement
      | otherwise = existing

    go expression = case expression of
      EAnn value _ -> go value
      ELam _ bodyExpr _ -> go bodyExpr
      EAction _ bodyExpr _ -> go bodyExpr
      ELet bindings bodyExpr -> Prelude.concatMap (go . snd) bindings ++ go bodyExpr
      EProject _ value _ -> go value
      EIf condition trueBranch falseBranch _ ->
        go condition ++ go trueBranch ++ go falseBranch
      ECase alternatives _ -> Prelude.concatMap goAlternative alternatives
      EPatternGuard _ value -> go value
      ECall _ origin kind headExpr arguments _ retTy ->
        let self = case kind of
              EvidenceFailureCall failure ->
                let obligation = evidenceFailureObligation failure
                in classify origin obligation
                    (evidenceFailureTypes failure) [oblMethod obligation]
              SemanticCall obligation -> classify origin obligation
                (Prelude.map Id (oblTypeArgs obligation)) [oblMethod obligation]
              DirectCall -> materialized origin headExpr arguments retTy
              _ -> []
        in self ++ go headExpr ++ Prelude.concatMap (go . elabArgExpr) arguments
      EArray values _ -> Prelude.concatMap go values
      EList values -> Prelude.concatMap go values
      EVector values -> Prelude.concatMap go values
      ETuple fields _ _ -> Prelude.concatMap (go . elabFieldValue) fields
      EConstructor _ fields _ _ -> Prelude.concatMap (go . elabFieldValue) fields
      EExistentialPack _ _ payload _ _ -> go payload
      EExistentialUnpack _ _ package bodyExpr _ _ -> go package ++ go bodyExpr
      ESequence values -> Prelude.concatMap go values
      EBinding _ value -> go value
      EUnary _ value _ -> go value
      EBinary _ left right _ -> go left ++ go right
      EReprCast value _ _ -> go value
      ECoerce value _ _ -> go value
      ERecordConstruct _ fields _ -> Prelude.concatMap (go . snd) fields
      ERecordUpdate value fields _ -> go value ++ Prelude.concatMap (go . snd) fields
      ERecordPattern _ fields -> Prelude.concatMap (go . snd) fields
      EHandleWith value handlers _ -> go value
        ++ Prelude.concatMap (go . elabHandlerValue) handlers
      EActionBlock statements _ -> Prelude.concatMap goStatement statements
      ETargetSwitch branches _ -> Prelude.concatMap (go . snd) branches
      EOverrideCall headExpr overrides arguments _ _ ->
        go headExpr ++ Prelude.concatMap (go . snd) overrides
          ++ Prelude.concatMap (go . elabArgExpr) arguments
      _ -> []

    goAlternative alternative =
      Prelude.concatMap go (elabAltChecks alternative) ++ go (elabAltBody alternative)
    goStatement statement = case statement of
      EActionBind _ value -> go value
      EActionLet _ value -> go value
      EActionExpr value -> go value

collectUnresolvedCallsR :: Name -> Environment -> ElabLambda -> [Name]
collectUnresolvedCallsR targetName env lam = go (elabLamBody lam)
  where
    handlerOps = buildHandlerOpsMap targetName env
    targetProviderMap = Maybe.fromMaybe Map.empty
      (Map.lookup targetName (targetInstances env))
    semanticProviderExists obligation =
      let methodName = oblMethod obligation
          typeNames = oblTypeArgs obligation
          tag = oblTag obligation
          keys = nub
            [ mkInstanceKey methodName typeNames tag
            , mkInstanceKey methodName (nub typeNames) tag
            ]
      in Prelude.any (\key ->
          Map.member key targetProviderMap || Map.member key (instanceLambdas env)) keys
    go (EVar _) = []
    go (EGlobal _) = []
    go (EEvidenceMember _ _) = []
    go (ELit _) = []
    go (EType _) = []
    go (EAnn e _) = go e
    go (ELam _ body _) = go body
    go (EAction _ body _) = go body
    go (ELet binds bodyExpr) = concatMap (go . snd) binds ++ go bodyExpr
    go (EProject _ e _) = go e
    go (EIf c t f _) = go c ++ go t ++ go f
    go (ECase alts _) = concatMap
        (\alt -> concatMap go (elabAltChecks alt) ++ go (elabAltBody alt)) alts
    go (EPatternGuard _ e) = go e
    go (EArray es _) = concatMap go es
    go (EList es) = concatMap go es
    go (EVector es) = concatMap go es
    go (ETuple fields _ _) = concatMap (go . elabFieldValue) fields
    go (EConstructor _ fields _ _) = concatMap (go . elabFieldValue) fields
    go (EExistentialPack _ _ payload _ _) = go payload
    go (EExistentialUnpack _ _ package bodyExpr _ _) = go package ++ go bodyExpr
    go (ESequence es) = concatMap go es
    go (EBinding _ e) = go e
    go (EUnary _ e _) = go e
    go (EBinary _ l r _) = go l ++ go r
    go (EReprCast e _ _) = go e
    go (ECoerce e _ _) = go e
    go (ERecordConstruct _ fields _) = concatMap (go . snd) fields
    go (ERecordUpdate base fields _) = go base ++ concatMap (go . snd) fields
    go (ERecordPattern _ fields) = concatMap (go . snd) fields
    go (EHandleWith e handlers _) = go e
      ++ concatMap (go . elabHandlerValue) handlers
    go (EActionBlock stmts _) = concatMap goActionStmt stmts
    go (ETargetSwitch branches _) = concatMap (go . snd) branches
    go (EOverrideCall f overrides args _ _) =
        go f ++ concatMap (go . snd) overrides ++ concatMap (go . elabArgExpr) args
    go (EError _) = []
    go (EDeclaration _) = []
    go (EMarker _) = []
    go (ECall _ _ kind headExpr args _ _) =
        let self = case kind of
                SemanticCall obl ->
                  if semanticProviderExists obl then [] else [oblMethod obl]
                MethodCall _ -> []
                SuperCall _ -> []
                HandlerCall obl -> if Map.member (oblMethod obl) handlerOps then [] else [oblMethod obl]
                EffectCall _ -> []
                EvidenceCall _ -> []
                EvidenceFailureCall _ -> []
                DirectCall -> []
                IntrinsicCall _ -> []
        in self ++ go headExpr ++ concatMap (go . elabArgExpr) args
    goActionStmt (EActionExpr e) = go e
    goActionStmt (EActionBind _ e) = go e
    goActionStmt (EActionLet _ e) = go e
