{-# LANGUAGE OverloadedStrings #-}
-- | Type specialization pass: creates concrete copies of generic reachable
-- functions and instance functions.
--
-- Runs AFTER monomorphization (dispatch resolution) and BEFORE CLM conversion.
-- The monomorphizer resolves `show(42)` → `show\0Int(42)`, but generic instances
-- like `show\0List` still have unresolved inner calls (`show(head)` where `head:a`).
--
-- Specialization fixes this by:
--   1. Finding calls to generic instances (e.g., `show\0List(myIntList)`)
--   2. Extracting concrete type args from the call site (`a=Int`)
--   3. Cloning the instance body with type args substituted
--   4. Re-running dispatch resolution on the clone
--   5. Registering the specialized copy with a new key (`show\0List\0$Int`)
--   6. Repeating until fixed point
--
-- Architecture supports future SpecSmart (selective) and SpecNone (dispatch tables).
module Specialize
    ( specializeLambdas
    , parseInstanceKey
    , mkSpecKey
    ) where

import qualified Data.HashMap.Strict as Map
import Data.HashMap.Strict (HashMap)
import qualified Data.HashSet as HSet
import Data.HashSet (HashSet)
import Data.List (intercalate, isPrefixOf)
import Data.Maybe (mapMaybe, catMaybes, fromMaybe)

import Surface
import State
import Monomorphize (resolveImplicitCalls, inferExprTypeName)
import TypeCheck (substTyVar)

-- | Conditional debug trace (mirrors Monomorphize.dbg).
dbg :: Bool -> String -> a -> a
dbg _ _ x = x

-- ============================================================================
-- Public API
-- ============================================================================

-- | Specialize generic instance functions for concrete type arguments.
-- Returns updated (user functions, instance functions) with specialized copies added
-- and call sites rewritten to use them.
specializeLambdas :: Bool                    -- ^ Debug tracing
                  -> Name                    -- ^ Target name (e.g., "native")
                  -> Environment             -- ^ Full environment for lookups
                  -> HashMap Name Lambda     -- ^ Monomorphized user functions
                  -> HashMap Name Lambda     -- ^ Monomorphized instance functions
                  -> (HashMap Name Lambda, HashMap Name Lambda)
specializeLambdas debug targetName env userFuncs instFuncs =
    let tInstances = fromMaybe Map.empty (Map.lookup targetName (targetInstances env))
        handlerOps = buildHandlerOpsMapForSpec targetName env
        -- Merge all instances (env + monomorphized) for lookup.
        -- Prefer elaborated instances (with Typed wrappers) when available.
        allInstances = Map.union instFuncs (instanceLambdasByRep ElabLambdaRep env)
        initState = SpecState
            { ssSpecialized = Map.empty
            , ssSpecializedFunctions = Map.empty
            , ssVisited = HSet.empty
            , ssAllInstances = allInstances
            , ssAllFunctions = userFuncs
            , ssTInstances = tInstances
            , ssHandlerOps = handlerOps
            , ssEnv = env
            , ssDebug = debug
            , ssTargetName = targetName
            }
        -- Run fixed-point specialization
        finalState = fixpoint 0 50 initState (Map.union userFuncs instFuncs)
        -- Rewrite call sites: replace generic instance calls with specialized versions
        -- where the concrete type args match
        allFunctions = Map.union (ssSpecializedFunctions finalState) userFuncs
        rewriter = rewriteCallSitesWithSpec (ssDebug initState) (ssEnv initState)
                     (ssAllInstances finalState) allFunctions
        userFuncs' = Map.map rewriter userFuncs
        instFuncs' = Map.map rewriter instFuncs
        specFuncs = Map.map rewriter (ssSpecializedFunctions finalState)
        -- Also rewrite within the new specialized instances themselves
        specInsts = Map.map rewriter (ssSpecialized finalState)
        -- Merge specialized instances into the instance set
        allInsts = Map.union specInsts instFuncs'
    in (Map.union specFuncs userFuncs', allInsts)

-- ============================================================================
-- Specialization State
-- ============================================================================

data SpecState = SpecState
    { ssSpecialized  :: HashMap Name Lambda   -- newly created specialized instances
    , ssSpecializedFunctions :: HashMap Name Lambda
    , ssVisited      :: HashSet Name          -- spec keys already processed (cycle detection)
    , ssAllInstances :: HashMap Name Lambda   -- all instance lambdas for lookup
    , ssAllFunctions :: HashMap Name Lambda   -- reachable generic functions
    , ssTInstances   :: HashMap Name Lambda   -- target instances
    , ssHandlerOps   :: HashMap Name Lambda   -- handler ops
    , ssEnv          :: Environment
    , ssDebug        :: Bool
    , ssTargetName   :: Name
    }

data SpecializationKind
    = SpecializeInstance
    | SpecializeFunction
    deriving (Eq, Show)

data SpecCandidate = SpecCandidate
    { candidateKind :: SpecializationKind
    , candidateKey :: Name
    , candidateSource :: Name
    , candidateSubstitution :: HashMap Name Expr
    }

-- ============================================================================
-- Fixed-Point Loop
-- ============================================================================

-- | Run specialization rounds until no new specialized instances are produced,
-- or we hit the iteration limit.
fixpoint :: Int -> Int -> SpecState -> HashMap Name Lambda -> SpecState
fixpoint round maxRounds st allFuncs
    | round >= maxRounds =
        dbg (ssDebug st) ("WARNING: specialization hit iteration limit (" ++ show maxRounds ++ ")") st
    | otherwise =
        let -- Collect specialization candidates from all function bodies
            candidates = concatMap (collectSpecCandidates st) (Map.toList allFuncs)
            -- Filter out already-visited
            newCandidates = filter
                (not . (`HSet.member` ssVisited st) . candidateKey) candidates
        in if null newCandidates
            then dbg (ssDebug st) ("specialization complete after " ++ show round ++ " round(s), "
                     ++ show (Map.size (ssSpecialized st)) ++ " specialized instances") st
            else
                let st' = foldl specializeOne st newCandidates
                    -- Add newly created instances to the scan set for next round
                    newFuncs = Map.unions
                        [ ssSpecialized st'
                        , ssSpecializedFunctions st'
                        , allFuncs
                        ]
                in fixpoint (round + 1) maxRounds st' newFuncs

-- | Specialize one candidate: clone instance body, substitute type args, re-resolve.
specializeOne :: SpecState -> SpecCandidate -> SpecState
specializeOne st candidate =
    case sourceLambda of
        Nothing -> st
        Just source ->
            let debug = ssDebug st
                typeSubst = candidateSubstitution candidate
                substBody = substituteTypeVarsInExpr typeSubst (body source)
                substParams = map (substituteTypeVarsInVar typeSubst) (params source)
                substResult = applyTypeSubst typeSubst (lamType source)
                typeEnv = buildDispatchTypeEnvFromParams substParams
                resolved = resolveImplicitCalls debug MonoFull (ssEnv st)
                    (ssTInstances st) (ssHandlerOps st) typeEnv
                    (exprToTypeName' substResult) substBody
                -- Keep the canonical lambda name so CompileDriver can recover
                -- its checked Stage-R body; the map key owns specialization
                -- identity and specializeElabLambdaTypes closes its types.
                specialized = source
                    { body = resolved
                    , params = substParams
                    , lamType = substResult
                    , lamRequires = Prelude.map (applyTypeSubst typeSubst)
                        (lamRequires source)
                    }
                specKey = candidateKey candidate
                visited = HSet.insert specKey (ssVisited st)
            in dbg debug ("specialized " ++ candidateSource candidate ++ " → "
                    ++ specKey ++ " subst=" ++ show (Map.toList typeSubst)) $
                case candidateKind candidate of
                  SpecializeInstance -> st
                    { ssSpecialized = Map.insert specKey specialized
                        (ssSpecialized st)
                    , ssVisited = visited
                    , ssAllInstances = Map.insert specKey specialized
                        (ssAllInstances st)
                    }
                  SpecializeFunction -> st
                    { ssSpecializedFunctions = Map.insert specKey specialized
                        (ssSpecializedFunctions st)
                    , ssVisited = visited
                    , ssAllFunctions = Map.insert specKey specialized
                        (ssAllFunctions st)
                    }
  where
    sourceLambda = case candidateKind candidate of
      SpecializeInstance -> Map.lookup (candidateSource candidate)
        (ssAllInstances st)
      SpecializeFunction -> Map.lookup (candidateSource candidate)
        (ssAllFunctions st)

-- ============================================================================
-- Candidate Collection
-- ============================================================================

-- | Scan a function body for calls to instance keys that need specialization.
-- Returns (specKey, instanceKey, typeSubst) triples.
collectSpecCandidates :: SpecState -> (Name, Lambda) -> [SpecCandidate]
collectSpecCandidates st (funcName, lam) =
    let typeEnv = buildTypeEnvFromParams (params lam)
        result = collectFromExpr st typeEnv (body lam)
    in dbg (ssDebug st && not (null result)) ("scanning " ++ funcName ++ " found " ++ show (length result) ++ " candidates") result

type SpecializationTypeEnv = HashMap Name Expr

collectFromExpr :: SpecState -> SpecializationTypeEnv -> Expr -> [SpecCandidate]
collectFromExpr st typeEnv (Typed (App (Id funcName) args) resultType)
  | '\0' `notElem` funcName =
      checkFunctionCallSiteExpected st typeEnv funcName args (Just resultType)
        ++ concatMap (collectFromExpr st typeEnv) args
collectFromExpr st typeEnv (Typed (App function args) resultType)
  | Just funcName <- typedCalleeName function
  , '\0' `notElem` funcName =
      checkFunctionCallSiteExpected st typeEnv funcName args (Just resultType)
        ++ collectFromExpr st typeEnv function
        ++ concatMap (collectFromExpr st typeEnv) args
collectFromExpr st typeEnv expr = case expr of
    -- Instance calls and ordinary generic functions share the same fixed-point
    -- specialization engine but remain in distinct artifact namespaces.
    App (Id funcName) args ->
        let selfCandidates
              | '\0' `elem` funcName =
                  dbg (ssDebug st) ("scan instance call " ++ show funcName
                    ++ " (args=" ++ show (length args) ++ ")") $
                    checkCallSite st typeEnv funcName args
              | otherwise = checkFunctionCallSite st typeEnv funcName args
            childCandidates = concatMap (collectFromExpr st typeEnv) args
        in selfCandidates ++ childCandidates

    App function args | Just funcName <- typedCalleeName function ->
        let selfCandidates
              | '\0' `elem` funcName = checkCallSite st typeEnv funcName args
              | otherwise = checkFunctionCallSite st typeEnv funcName args
        in selfCandidates
          ++ collectFromExpr st typeEnv function
          ++ concatMap (collectFromExpr st typeEnv) args

    -- Desugared let-in: extend type env
    App (Function lam) args ->
        let paramEnv = buildTypeEnvFromParams (params lam)
            innerEnv = Map.union paramEnv typeEnv
        in concatMap (collectFromExpr st typeEnv) args
           ++ collectFromExpr st innerEnv (body lam)

    App f args -> collectFromExpr st typeEnv f ++ concatMap (collectFromExpr st typeEnv) args
    Function lam ->
        let innerEnv = Map.union (buildTypeEnvFromParams (params lam)) typeEnv
        in collectFromExpr st innerEnv (body lam)
    LetIn binds bodyExpr ->
        concatMap (collectFromExpr st typeEnv . snd) binds
        ++ collectFromExpr st typeEnv bodyExpr
    ExpandedCase checks bodyExpr _ ->
        concatMap (\c -> case c of PatternGuard _ e -> collectFromExpr st typeEnv e; _ -> []) checks
        ++ collectFromExpr st typeEnv bodyExpr
    CaseOf cv ex _ ->
        concatMap (collectFromExpr st typeEnv . val) cv ++ collectFromExpr st typeEnv ex
    PatternMatches cases -> concatMap (collectFromExpr st typeEnv) cases
    ConTuple _ args -> concatMap (collectFromExpr st typeEnv) args
    NTuple fields -> concatMap (collectFromExpr st typeEnv . snd) fields
    ActionBlock stmts -> concatMap (collectFromActionStmt st typeEnv) stmts
    IfThenElse c t e -> collectFromExpr st typeEnv c ++ collectFromExpr st typeEnv t ++ collectFromExpr st typeEnv e
    BinaryOp _ l r -> collectFromExpr st typeEnv l ++ collectFromExpr st typeEnv r
    Typed e _ -> collectFromExpr st typeEnv e
    RecFieldAccess _ e -> collectFromExpr st typeEnv e
    ReprCast e _ -> collectFromExpr st typeEnv e
    SubtypeCoerce e _ _ -> collectFromExpr st typeEnv e
    ArrayLit es -> concatMap (collectFromExpr st typeEnv) es
    _ -> []

collectFromActionStmt :: SpecState -> SpecializationTypeEnv -> ActionStmt -> [SpecCandidate]
collectFromActionStmt st typeEnv (ActionExpr e) = collectFromExpr st typeEnv e
collectFromActionStmt st typeEnv (ActionBind _ e) = collectFromExpr st typeEnv e
collectFromActionStmt st typeEnv (ActionLet _ e) = collectFromExpr st typeEnv e

-- | Check if a call site is a specialization candidate.
-- A call like `App (Id "show\0List") [arg]` is a candidate if:
--   1. The callee is an instance key (contains \0)
--   2. The instance Lambda has implicit (type) params
--   3. We can infer concrete type args from the actual arguments
checkCallSite :: SpecState -> SpecializationTypeEnv -> Name -> [Expr] -> [SpecCandidate]
checkCallSite st typeEnv funcName args
    | '\0' `notElem` funcName = []  -- not an instance key
    | otherwise =
        case Map.lookup funcName (ssAllInstances st) of
            Nothing ->
                dbg (ssDebug st) ("candidate " ++ show funcName ++ " — instance not found in allInstances ("
                    ++ show (length (Map.keys (ssAllInstances st))) ++ " keys)") []
            Just instLam ->
                let variables = genericTypeVariables instLam
                    valueParams = sourceValueParams instLam
                    valueArgs = sourceValueArgs instLam args
                    debug = ssDebug st
                in if null variables
                        then dbg debug ("candidate " ++ show funcName
                            ++ " — found but has no free type variables") []
                        else case inferFunctionTypeSubst (ssEnv st) typeEnv variables
                            valueParams valueArgs Nothing of
                        Nothing ->
                            dbg debug ("candidate " ++ funcName
                                ++ " — could not infer type substitution"
                                ++ ", variables=" ++ show variables
                                ++ ", valueParams="
                                ++ show (map (\v -> (name v, show (typ v))) valueParams)
                                ++ ", argCount=" ++ show (length args)) []
                        Just typeSubst ->
                            let specTypes =
                                  [ semanticTypeKey (fromMaybe (Id variable)
                                      (Map.lookup variable typeSubst))
                                  | variable <- variables
                                  ]
                                specKey = mkSpecKey funcName specTypes
                            in if HSet.member specKey (ssVisited st)
                                  || Map.member specKey (ssAllInstances st)
                                then dbg debug ("candidate " ++ funcName ++ " → "
                                    ++ specKey ++ " already exists") []
                                else [SpecCandidate SpecializeInstance specKey
                                    funcName typeSubst]

-- | Specialize an ordinary reachable function when its flat parameter
-- telescope contains free type variables that a concrete call site closes.
-- This is required for representation-sensitive polymorphism such as explicit
-- runtime type reflection, and is also the native provider's general
-- monomorphization path for mixed machine representations.
checkFunctionCallSite :: SpecState -> SpecializationTypeEnv -> Name -> [Expr]
                      -> [SpecCandidate]
checkFunctionCallSite st typeEnv functionName arguments =
    checkFunctionCallSiteExpected st typeEnv functionName arguments Nothing

-- Generic result variables are inferred from the checked call annotation just
-- as argument variables are inferred from checked operands. This is required
-- for functions such as `convert : a -> b`, where no argument can determine
-- `b` but the surrounding expected type already did.
checkFunctionCallSiteExpected :: SpecState -> SpecializationTypeEnv -> Name
                              -> [Expr] -> Maybe Expr -> [SpecCandidate]
checkFunctionCallSiteExpected st typeEnv functionName arguments expectedResult =
    case Map.lookup functionName (ssAllFunctions st) of
      Nothing -> []
      Just functionLambda ->
        let variables = genericTypeVariables functionLambda
            valueArguments = sourceValueArgs functionLambda arguments
        in if null variables
          then []
          else case inferFunctionTypeSubst (ssEnv st) typeEnv variables
                  (runtimeParams functionLambda) valueArguments
                  (fmap (\actualResult ->
                    (lamType functionLambda, actualResult)) expectedResult) of
            Nothing -> []
            Just substitution ->
              let labels =
                    [ semanticTypeKey (fromMaybe (Id variable)
                        (Map.lookup variable substitution))
                    | variable <- variables
                    ]
                  specKey = mkSpecKey functionName labels
              in if HSet.member specKey (ssVisited st)
                    || Map.member specKey (ssAllFunctions st)
                  then []
                  else [SpecCandidate SpecializeFunction specKey functionName
                    substitution]
  where
    runtimeParams = sourceValueParams

genericTypeVariables :: Lambda -> [Name]
genericTypeVariables lambda = stableNub
    (concatMap (typeVariablesIn . typ) (params lambda)
      ++ typeVariablesIn (lamType lambda))
  where
    stableNub = foldl (\seen item ->
      if item `elem` seen then seen else seen ++ [item]) []
    typeVariablesIn expression = case expression of
      Id variable | isTypeVariableName variable -> [variable]
      App function arguments -> typeVariablesIn function
        ++ concatMap typeVariablesIn arguments
      Pi binder domain codomain -> typeVariablesIn domain
        ++ filter (/= fromMaybe "" binder) (typeVariablesIn codomain)
      Sigma binder domain codomain -> typeVariablesIn domain
        ++ filter (/= fromMaybe "" binder) (typeVariablesIn codomain)
      Telescope fields -> concatMap (typeVariablesIn . snd) fields
      RecordType fields _ -> concatMap (typeVariablesIn . snd) fields
      EffType row resultType -> typeVariablesIn row ++ typeVariablesIn resultType
      RowExtend _ fieldType tailRow -> typeVariablesIn fieldType
        ++ typeVariablesIn tailRow
      Typed _ annotation -> typeVariablesIn annotation
      LevelConstrained _ inner -> typeVariablesIn inner
      _ -> []
    isTypeVariableName [] = False
    isTypeVariableName (first:_) = first >= 'a' && first <= 'z'

inferFunctionTypeSubst :: Environment -> SpecializationTypeEnv -> [Name] -> [Var]
                       -> [Expr] -> Maybe (Expr, Expr)
                       -> Maybe (HashMap Name Expr)
inferFunctionTypeSubst env typeEnv variables parameters arguments resultTypes = do
    let variableSet = HSet.fromList variables
        bindings = catMaybes
          [ inferExprTypeExpr env typeEnv argument >>=
              unifyTypes variableSet (typ parameter)
          | (parameter, argument) <- zip parameters arguments
          ]
        resultBinding = resultTypes >>= \(declaredResult, actualResult) ->
          unifyTypes variableSet declaredResult actualResult
        substitution = foldl (Map.unionWith const) Map.empty
          (bindings ++ maybe [] pure resultBinding)
    if all (`Map.member` substitution) variables
      && all closedType (Map.elems substitution)
      then Just substitution
      else Nothing
  where
    closedType expression = case expression of
      Meta _ -> False
      UNDEFINED -> False
      Id ('?':'t':_) -> False
      Id name -> not (isLowerName name)
      App function arguments -> closedType function && all closedType arguments
      Pi binder domain codomain -> closedType domain
        && closedTypeUnder binder codomain
      Sigma binder domain codomain -> closedType domain
        && closedTypeUnder binder codomain
      Telescope fields -> all (closedType . snd) fields
      RecordType fields _ -> all (closedType . snd) fields
      RowExtend _ fieldType rest -> closedType fieldType && closedType rest
      EffType row resultType -> closedType row && closedType resultType
      Exists binders payload -> all (closedType . typ) binders
        && closedType payload
      Typed _ annotation -> closedType annotation
      LevelConstrained _ inner -> closedType inner
      _ -> True
    closedTypeUnder Nothing = closedType
    closedTypeUnder (Just binder) = closedType . substTyVar binder (Id "Bound")
    isLowerName [] = False
    isLowerName (first:_) = first >= 'a' && first <= 'z'

-- ============================================================================
-- Type Inference at Call Sites
-- ============================================================================

-- | Infer the type substitution by matching actual args against instance param types.
-- Given implicit params [a:Type], value params [x:List(a)], and actual args [someList],
-- infers {a → Int} by matching List(a) against the inferred type of someList (List(Int)).
inferTypeSubst :: Environment -> SpecializationTypeEnv
               -> [Var]          -- implicit (type) params
               -> [Var]          -- value params
               -> [Expr]         -- actual arguments
               -> Maybe (HashMap Name Expr)
inferTypeSubst env typeEnv implicitParams valueParams args =
    let -- Get implicit param names (the type variables)
        typeVarNames = HSet.fromList (map name implicitParams)
        -- For each (value param, actual arg) pair, try to extract type info
        bindings = catMaybes
            [ matchType env typeEnv typeVarNames (typ vparam) arg
            | (vparam, arg) <- zip valueParams args
            ]
        merged = foldl (Map.unionWith const) Map.empty bindings
    in if Map.null merged then Nothing else Just merged

-- | Match a param type pattern against an actual argument to extract type variable bindings.
-- E.g., matching `List(a)` against an arg of type `List(Int)` yields {a → Id "Int"}.
matchType :: Environment -> SpecializationTypeEnv -> HashSet Name -> Expr -> Expr -> Maybe (HashMap Name Expr)
matchType env typeEnv typeVars paramType arg =
    case inferExprTypeExpr env typeEnv arg of
        Nothing -> Nothing
        Just argType -> unifyTypes typeVars paramType argType

-- | Infer the full type expression of a Surface expression.
-- After Pass 3.2 (type elaboration), most expressions have Typed wrappers.
-- Falls back to literal/variable lookup for un-elaborated cases.
inferExprTypeExpr :: Environment -> SpecializationTypeEnv -> Expr -> Maybe Expr
inferExprTypeExpr _ _ (Typed _ t) = Just t                     -- primary: read from elaboration
inferExprTypeExpr _ _ (Lit lit) = fmap Id (litTypeName lit)    -- fallback: literal
inferExprTypeExpr _ typeEnv (Id n) =
    Map.lookup n typeEnv
inferExprTypeExpr _ _ (ActionBlock _) = Just (Id "Unit")
-- Fallback for un-elaborated constructor/function applications
inferExprTypeExpr env typeEnv (App (Id n) args) =
    case lookupConstructor n env of
        Just (lam, _) ->
            let consType = lamType lam
                implParams = filter isImplicitVar (params lam)
                valParams = filter (not . isImplicitVar) (params lam)
                typeVarNames = HSet.fromList (map name implParams)
                bindings = catMaybes
                    [ case inferExprTypeExpr env typeEnv arg of
                        Just argTy -> unifyTypes typeVarNames (typ vp) argTy
                        Nothing -> Nothing
                    | (vp, arg) <- zip valParams args
                    ]
                subst = foldl (Map.unionWith const) Map.empty bindings
            in Just (applyTypeSubst subst consType)
        Nothing ->
            case lookupLambda n env of
                Just lam -> case lamType lam of
                    UNDEFINED -> Nothing
                    t -> Just t
                Nothing -> Nothing
inferExprTypeExpr _ _ _ = Nothing

-- | Structural matching for specialization variables. Unlike the type
-- checker's unifier, this is pure and only binds the declaration-owned
-- variables supplied by the caller. It still has to understand every compound
-- type that can carry such a variable because result-directed specialization
-- may inspect higher-order and dependent results.
unifyTypes :: HashSet Name -> Expr -> Expr -> Maybe (HashMap Name Expr)
unifyTypes typeVars (Id n) concrete
    | HSet.member n typeVars = Just (Map.singleton n concrete)
    | otherwise = case concrete of
        Id m | n == m -> Just Map.empty
        _ -> Nothing
unifyTypes typeVars (App patternHead patternArgs) (App concreteHead concreteArgs)
    | length patternArgs == length concreteArgs =
        mergeBindings (unifyTypes typeVars patternHead concreteHead :
          [ unifyTypes typeVars patternArg concreteArg
          | (patternArg, concreteArg) <- zip patternArgs concreteArgs
          ])
unifyTypes typeVars (Pi patternBinder patternDomain patternCodomain)
    (Pi concreteBinder concreteDomain concreteCodomain) =
      mergeBindings
        [ unifyTypes typeVars patternDomain concreteDomain
        , unifyTypes typeVars patternCodomain
            (alignBinder patternBinder concreteBinder concreteCodomain)
        ]
unifyTypes typeVars (Sigma patternBinder patternDomain patternCodomain)
    (Sigma concreteBinder concreteDomain concreteCodomain) =
      mergeBindings
        [ unifyTypes typeVars patternDomain concreteDomain
        , unifyTypes typeVars patternCodomain
            (alignBinder patternBinder concreteBinder concreteCodomain)
        ]
unifyTypes typeVars (Telescope patternFields) (Telescope concreteFields)
    | length patternFields == length concreteFields
    , and (zipWith compatibleLabel patternFields concreteFields) =
        mergeBindings
          [unifyTypes typeVars patternTy concreteTy
          | ((_, patternTy), (_, concreteTy)) <- zip patternFields concreteFields]
unifyTypes typeVars (RecordType patternFields patternOpen)
    (RecordType concreteFields concreteOpen)
    | patternOpen == concreteOpen
    , Prelude.map fst patternFields == Prelude.map fst concreteFields =
        mergeBindings
          [ unifyTypes typeVars patternType concreteType
          | ((_, patternType), (_, concreteType)) <-
              zip patternFields concreteFields
          ]
unifyTypes typeVars (RowExtend patternLabel patternType patternRest)
    (RowExtend concreteLabel concreteType concreteRest)
    | patternLabel == concreteLabel = mergeBindings
        [ unifyTypes typeVars patternType concreteType
        , unifyTypes typeVars patternRest concreteRest
        ]
unifyTypes typeVars (EffType patternRow patternResult)
    (EffType concreteRow concreteResult) = mergeBindings
      [ unifyTypes typeVars patternRow concreteRow
      , unifyTypes typeVars patternResult concreteResult
      ]
unifyTypes typeVars (Exists patternBinders patternPayload)
    (Exists concreteBinders concretePayload)
    | Prelude.length patternBinders == Prelude.length concreteBinders =
        unifyExistentialTypes typeVars patternBinders concreteBinders
          patternPayload concretePayload
unifyTypes typeVars (PropEq patternLeft patternRight)
    (PropEq concreteLeft concreteRight) = mergeBindings
      [ unifyTypes typeVars patternLeft concreteLeft
      , unifyTypes typeVars patternRight concreteRight
      ]
unifyTypes typeVars (Implies patternLeft patternRight)
    (Implies concreteLeft concreteRight) = mergeBindings
      [ unifyTypes typeVars patternLeft concreteLeft
      , unifyTypes typeVars patternRight concreteRight
      ]
unifyTypes typeVars (NamedRef patternType patternTag)
    (NamedRef concreteType concreteTag)
    | patternTag == concreteTag = unifyTypes typeVars patternType concreteType
unifyTypes typeVars (LevelConstrained _ patternType) concreteType =
    unifyTypes typeVars patternType concreteType
unifyTypes typeVars patternType (LevelConstrained _ concreteType) =
    unifyTypes typeVars patternType concreteType
unifyTypes _ patternType concreteType
    | patternType == concreteType = Just Map.empty
    | otherwise = Nothing

alignBinder :: Maybe Name -> Maybe Name -> Expr -> Expr
alignBinder (Just patternBinder) (Just concreteBinder) concreteCodomain
  | patternBinder /= concreteBinder =
      substTyVar concreteBinder (Id patternBinder) concreteCodomain
alignBinder _ _ concreteCodomain = concreteCodomain

unifyExistentialTypes :: HashSet Name -> [Var] -> [Var] -> Expr -> Expr
                      -> Maybe (HashMap Name Expr)
unifyExistentialTypes typeVars = go []
  where
    go renamings [] [] patternPayload concretePayload =
      unifyTypes typeVars patternPayload (applyRenamings renamings concretePayload)
    go renamings (patternBinder:patternRest) (concreteBinder:concreteRest)
        patternPayload concretePayload =
      mergeBindings
        [ unifyTypes typeVars (typ patternBinder)
            (applyRenamings renamings (typ concreteBinder))
        , go ((name concreteBinder, name patternBinder):renamings)
            patternRest concreteRest patternPayload concretePayload
        ]
    go _ _ _ _ _ = Nothing

    applyRenamings renamings expression = Prelude.foldl
      (\current (fromName, toName) -> substTyVar fromName (Id toName) current)
      expression renamings

compatibleLabel :: (Maybe Name, Expr) -> (Maybe Name, Expr) -> Bool
compatibleLabel (patternName, _) (concreteName, _) =
    concreteName == Nothing || patternName == concreteName

mergeBindings :: [Maybe (HashMap Name Expr)] -> Maybe (HashMap Name Expr)
mergeBindings candidates = do
    bindings <- sequence candidates
    Prelude.foldl mergeOne (Just Map.empty) bindings
  where
    mergeOne Nothing _ = Nothing
    mergeOne (Just accumulated) next =
      Prelude.foldl insertOne (Just accumulated) (Map.toList next)
    insertOne Nothing _ = Nothing
    insertOne (Just accumulated) (variable, concrete) =
      case Map.lookup variable accumulated of
        Nothing -> Just (Map.insert variable concrete accumulated)
        Just existing
          | existing == concrete -> Just accumulated
          | otherwise -> Nothing

-- | Apply a type substitution to a type expression.
applyTypeSubst :: HashMap Name Expr -> Expr -> Expr
applyTypeSubst subst ty = Map.foldlWithKey' substitute ty subst
  where
    substitute current name replacement = substTyVar name replacement current

-- ============================================================================
-- Type Variable Substitution in Lambda Bodies
-- ============================================================================

-- | Substitute type variables in a Var's type field.
substituteTypeVarsInVar :: HashMap Name Expr -> Var -> Var
substituteTypeVarsInVar subst v = v { typ = applyTypeSubst subst (typ v) }

-- | Substitute type variables in expression type positions.
-- This replaces type variable references in Typed annotations and constructor type args.
substituteTypeVarsInExpr :: HashMap Name Expr -> Expr -> Expr
substituteTypeVarsInExpr subst = go
  where
    go (Typed e t) = Typed (go e) (applyTypeSubst subst t)
    go (App f args) = App (go f) (map go args)
    go (Function lam) = Function $ lam
        { body = go (body lam)
        , params = map (substituteTypeVarsInVar subst) (params lam)
        , lamType = applyTypeSubst subst (lamType lam)
        }
    go (LetIn binds bodyExpr) =
        LetIn (map (\(v, e) -> (substituteTypeVarsInVar subst v, go e)) binds) (go bodyExpr)
    go (ExpandedCase checks bodyExpr si) =
        ExpandedCase (map goPC checks) (go bodyExpr) si
    go (CaseOf cv ex si) =
        CaseOf (map (\v -> v { typ = applyTypeSubst subst (typ v), val = go (val v) }) cv) (go ex) si
    go (PatternMatches cases) = PatternMatches (map go cases)
    go (ConTuple ct args) = ConTuple ct (map go args)
    go (NTuple fields) = NTuple (map (\(mn, e) -> (mn, go e)) fields)
    go (ActionBlock stmts) = ActionBlock (map goAS stmts)
    go (IfThenElse c t e) = IfThenElse (go c) (go t) (go e)
    go (BinaryOp op l r) = BinaryOp op (go l) (go r)
    go (RecFieldAccess ac e) = RecFieldAccess ac (go e)
    go (ReprCast e t) = ReprCast (go e) (applyTypeSubst subst t)
    go (SubtypeCoerce e fromTy toTy) =
        SubtypeCoerce (go e) (applyTypeSubst subst fromTy) (applyTypeSubst subst toTy)
    go (ArrayLit es) = ArrayLit (map go es)
    go e = e

    goPC (PatternGuard pc e) = PatternGuard pc (go e)
    goPC other = other

    goAS (ActionExpr e) = ActionExpr (go e)
    goAS (ActionBind n e) = ActionBind n (go e)
    goAS (ActionLet n e) = ActionLet n (go e)

-- ============================================================================
-- Call Site Rewriting
-- ============================================================================

-- | Rewrite call sites in a Lambda to use specialized instances.
-- For each call like `App (Id "show\0List") [arg]`, checks if a specialized
-- version exists for the concrete arg types and rewrites to use it.
rewriteCallSitesWithSpec :: Bool -> Environment -> HashMap Name Lambda
                         -> HashMap Name Lambda -> Lambda -> Lambda
rewriteCallSitesWithSpec debug env allInstances allFunctions lam =
    let typeEnv = buildTypeEnvFromParams (params lam)
    in lam { body = rewriteExpr debug env allInstances allFunctions typeEnv
        (body lam) }

rewriteExpr :: Bool -> Environment -> HashMap Name Lambda -> HashMap Name Lambda
            -> SpecializationTypeEnv -> Expr -> Expr
rewriteExpr debug env allInstances allFunctions typeEnv = go
  where
    go expr = case expr of
        Typed (App (Id funcName) args) resultType ->
            let args' = map go args
                rewritten
                  | '\0' `elem` funcName = tryRewrite funcName args'
                  | otherwise = tryRewriteFunction funcName args' (Just resultType)
            in Typed (fromMaybe (App (Id funcName) args') rewritten) resultType
        Typed (App function args) resultType
          | Just funcName <- typedCalleeName function ->
              let args' = map go args
                  rewritten = if '\0' `elem` funcName
                    then tryRewrite funcName args'
                    else tryRewriteFunction funcName args' (Just resultType)
              in Typed (fromMaybe (App (go function) args') rewritten) resultType
        App (Id funcName) args ->
            let args' = map go args
                rewritten
                  | '\0' `elem` funcName = tryRewrite funcName args'
                  | otherwise = tryRewriteFunction funcName args' Nothing
            in case rewritten of
                Just newExpr -> newExpr
                Nothing -> App (Id funcName) args'
        App function args | Just funcName <- typedCalleeName function ->
            let args' = map go args
            in case if '\0' `elem` funcName
                then tryRewrite funcName args'
                else tryRewriteFunction funcName args' Nothing of
              Just newExpr -> newExpr
              Nothing -> App (go function) args'
        App (Function lam) args ->
            let args' = map go args
                paramEnv = buildTypeEnvFromParams (params lam)
                innerEnv = Map.union paramEnv typeEnv
                body' = rewriteExpr debug env allInstances allFunctions innerEnv
                    (body lam)
            in App (Function (lam { body = body' })) args'
        App f args -> App (go f) (map go args)
        Function lam ->
            let innerEnv = Map.union (buildTypeEnvFromParams (params lam)) typeEnv
                body' = rewriteExpr debug env allInstances allFunctions innerEnv
                    (body lam)
            in Function (lam { body = body' })
        LetIn binds bodyExpr -> LetIn (map (\(v, e) -> (v, go e)) binds) (go bodyExpr)
        ExpandedCase checks bodyExpr si ->
            ExpandedCase (map (\c -> case c of PatternGuard pc e -> PatternGuard pc (go e); o -> o) checks) (go bodyExpr) si
        CaseOf cv ex si ->
            CaseOf (map (\v -> v { val = go (val v) }) cv) (go ex) si
        PatternMatches cases -> PatternMatches (map go cases)
        ConTuple ct args -> ConTuple ct (map go args)
        NTuple fields -> NTuple (map (\(mn, e) -> (mn, go e)) fields)
        ActionBlock stmts -> ActionBlock (map goAS stmts)
        IfThenElse c t e -> IfThenElse (go c) (go t) (go e)
        BinaryOp op l r -> BinaryOp op (go l) (go r)
        Typed e t -> Typed (go e) t
        RecFieldAccess ac e -> RecFieldAccess ac (go e)
        ReprCast e t -> ReprCast (go e) t
        SubtypeCoerce e fromTy toTy -> SubtypeCoerce (go e) fromTy toTy
        ArrayLit es -> ArrayLit (map go es)
        _ -> expr

    goAS (ActionExpr e) = ActionExpr (go e)
    goAS (ActionBind n e) = ActionBind n (go e)
    goAS (ActionLet n e) = ActionLet n (go e)

    tryRewrite funcName args' =
        case Map.lookup funcName allInstances of
            Nothing -> Nothing
            Just instLam ->
                let variables = genericTypeVariables instLam
                    valParams = sourceValueParams instLam
                    valueArgs = sourceValueArgs instLam args'
                in if null variables then Nothing
                   else case inferFunctionTypeSubst env typeEnv variables
                            valParams valueArgs Nothing of
                       Nothing -> Nothing
                       Just typeSubst ->
                           let specTypes =
                                 [ semanticTypeKey (fromMaybe (Id variable)
                                     (Map.lookup variable typeSubst))
                                 | variable <- variables
                                 ]
                               specKey = mkSpecKey funcName specTypes
                           in if Map.member specKey allInstances
                               then dbg debug ("rewrite " ++ funcName ++ " → " ++ specKey) $
                                    Just (App (Id specKey) args')
                               else Nothing

    tryRewriteFunction functionName arguments expectedResult =
      case Map.lookup functionName allFunctions of
        Nothing -> Nothing
        Just functionLambda ->
          let variables = genericTypeVariables functionLambda
              valueParams = sourceValueParams functionLambda
              valueArguments = sourceValueArgs functionLambda arguments
          in if null variables
            then Nothing
            else case inferFunctionTypeSubst env typeEnv variables valueParams
                    valueArguments (fmap (\actualResult ->
                      (lamType functionLambda, actualResult)) expectedResult) of
              Nothing -> Nothing
              Just substitution ->
                let labels =
                      [ semanticTypeKey (fromMaybe (Id variable)
                          (Map.lookup variable substitution))
                      | variable <- variables
                      ]
                    specKey = mkSpecKey functionName labels
                in if Map.member specKey allFunctions
                  then dbg debug ("rewrite " ++ functionName ++ " → " ++ specKey) $
                    Just (App (Id specKey) arguments)
                  else Nothing

-- ============================================================================
-- Instance Key Parsing and Construction
-- ============================================================================

-- | Parse an instance key into its components.
-- "show\0List" → ("show", ["List"], Nothing)
-- "combine\0Int\0@Additive" → ("combine", ["Int"], Just "Additive")
-- "show\0List\0$Int" → ("show", ["List"], Nothing) with spec suffix stripped
parseInstanceKey :: Name -> Maybe (Name, [Name], Maybe Name)
parseInstanceKey key =
    case splitOn '\0' key of
        [] -> Nothing
        [_] -> Nothing  -- no \0 separator
        (funcName:rest) ->
            let (typeNames, mTag) = extractTag rest
            in Just (funcName, typeNames, mTag)
  where
    extractTag parts =
        case break (\p -> take 1 p == "@") parts of
            (types, []) -> (types, Nothing)
            (types, (tagPart:_)) -> (types, Just (drop 1 tagPart))

-- | Create a specialization key by appending $-prefixed type args.
-- mkSpecKey "show\0List" ["Int"] → "show\0List\0$Int"
-- mkSpecKey "combine\0List\0@Additive" ["Int"] → "combine\0List\0@Additive\0$Int"
mkSpecKey :: Name -> [Name] -> Name
mkSpecKey baseKey specTypes = baseKey ++ concatMap (\t -> "\0$" ++ t) specTypes

-- ============================================================================
-- Utilities
-- ============================================================================

splitOn :: Char -> String -> [String]
splitOn _ [] = []
splitOn sep s =
    let (part, rest) = break (== sep) s
    in part : case rest of
        [] -> []
        (_:rs) -> splitOn sep rs

-- | Build type env from params (same as Monomorphize.buildTypeEnv but local).
buildTypeEnvFromParams :: [Var] -> SpecializationTypeEnv
buildTypeEnvFromParams = Map.fromList . mapMaybe extract
  where
    extract (Var _ (Implicit _) _) = Nothing
    extract (Var _ UNDEFINED _) = Nothing
    extract (Var n t _) = Just (n, stripTypeAnnotation t)

    stripTypeAnnotation (Typed _ annotation) = stripTypeAnnotation annotation
    stripTypeAnnotation (LevelConstrained _ inner) = stripTypeAnnotation inner
    stripTypeAnnotation other = other

-- Legacy semantic-dispatch resolution needs only the nominal head. Keep that
-- lossy view local; specialization itself must preserve complete type terms so
-- List(String), Array(Byte), and other parameterized carriers remain distinct.
buildDispatchTypeEnvFromParams :: [Var] -> HashMap Name Name
buildDispatchTypeEnvFromParams = Map.fromList . mapMaybe extract
  where
    extract (Var _ (Implicit _) _) = Nothing
    extract (Var n t _) = case exprToTypeName' t of
      Just typeName -> Just (n, typeName)
      Nothing -> Nothing

-- | Extract concrete type name from type expr.
exprToTypeName' :: Expr -> Maybe Name
exprToTypeName' (Id n)
    | not (null n) && head n >= 'A' && head n <= 'Z' = Just n
exprToTypeName' (App (Id n) _)
    | not (null n) && head n >= 'A' && head n <= 'Z' = Just n
exprToTypeName' _ = Nothing

typedCalleeName :: Expr -> Maybe Name
typedCalleeName expression = case expression of
  Id name -> Just name
  Typed inner _ -> typedCalleeName inner
  LevelConstrained _ inner -> typedCalleeName inner
  _ -> Nothing

-- Checked `requires` constraints are represented by leading evidence
-- parameters in planning lambdas. They are not source call arguments and must
-- not participate in concrete type inference or specialization matching.
sourceValueParams :: Lambda -> [Var]
sourceValueParams lambda = Prelude.drop (Prelude.length (lamRequires lambda))
  (filter (not . isImplicitVar) (params lambda))

-- Checked planning calls may already carry one leading evidence argument for
-- each `requires` clause. Earlier Surface forms do not. Match against the
-- user-visible argument telescope in either representation while retaining
-- the original argument list in the rewritten call.
sourceValueArgs :: Lambda -> [Expr] -> [Expr]
sourceValueArgs lambda arguments
  | Prelude.length arguments ==
      Prelude.length valueParameters + evidenceCount =
      Prelude.drop evidenceCount arguments
  | otherwise = arguments
  where
    evidenceCount = Prelude.length (lamRequires lambda)
    valueParameters = sourceValueParams lambda

-- | Build handler ops map (mirrors Monomorphize.buildHandlerOpsMap).
buildHandlerOpsMapForSpec :: Name -> Environment -> HashMap Name Lambda
buildHandlerOpsMapForSpec targetName env =
    case Map.lookup targetName (targetHandlers env) of
        Nothing -> Map.empty
        Just handlers ->
            Map.fromList
                [ (lamName lam, lam)
                | (_handlerName, (_effectName, _params, impls)) <- Map.toList handlers
                , Function lam <- impls
                ]

-- isImplicitVar is imported from Surface
