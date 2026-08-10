{-# LANGUAGE RankNTypes, TypeSynonymInstances, FlexibleInstances, OverloadedStrings #-}

-- | Pass 2: Case Optimization
-- Expands PatternMatches into ExpandedCase with flattened constructor tag
-- and literal checks. Handles nested constructor patterns via double-recursive
-- descent (caseTransformApp1/App2).
module CaseOptimization
    ( caseOptimizationPass
    , checkSealedExhaustiveness
    , positivityCheckPass
    , terminationCheckPass
    , coverageCheckPass
    ) where

import State
import Surface
import Logs hiding (mkLogPayload)

import Control.Monad (when)
import Control.Monad.Trans.State.Strict
import Util.PrettyPrinting as TC

import Data.HashMap.Strict as Map
import qualified Data.List
import qualified Data.Set as Set
import Data.Graph (SCC(..), stronglyConnComp)
import Compiler.TypeTraversal (typeChildren, typeTree)

mkLogPayload :: SourceInfo -> String -> LogPayload
mkLogPayload origin body = mkDiagnostic "TLC-SAFE-0001" stageSafety
  SeverityError SafetyDiagnostic origin "structural safety check failed" body

--------------------------------------------------------------------------------
-- PASS 2: Preliminary Optimizations and basic sanity checks
-- now that we have built the environment (so top level lambda and types bidnings)
-- we can start the optimizations
-- This pass includes proper formation of the Case pattern matches inside
-- functions
--------------------------------------------------------------------------------
caseOptimizationPass :: IntState()
caseOptimizationPass = do
    s <- get
    let env = currentEnvironment s
    let lambdas = topLambdas env
    lambdas' <- traverseWithKey f lambdas
    -- also optimize instance lambdas
    let instLambdas = instanceLambdas env
    instLambdas' <- traverseWithKey f instLambdas
    -- Target overlays are source declarations too. They must cross the same
    -- pattern-expansion boundary before Stage-R construction; otherwise a
    -- target method containing `match` loses its checks when compiled.
    targetLambdas' <- traverse (traverseWithKey f) (targetInstances env)
    effectHandlers' <- traverse optimizeHandler (effectHandlers env)
    targetHandlers' <- traverse (traverse optimizeTargetHandler)
      (targetHandlers env)
    put s{currentEnvironment = env
      { topLambdas = lambdas'
      , instanceLambdas = instLambdas'
      , targetInstances = targetLambdas'
      , effectHandlers = effectHandlers'
      , targetHandlers = targetHandlers'
      } }
    verboseLog $ "  Pass 2: optimized " ++ show (Map.size lambdas') ++ " lambdas, "
        ++ show (Map.size instLambdas') ++ " instances, "
        ++ show (sum (Prelude.map Map.size (Map.elems targetLambdas')))
        ++ " target overlays"
    where f k lam@(Lambda nm args (PatternMatches exs) tp _ _) = do
                exs' <- mapM (expandCase lam) exs
                exs'' <- mapM (expandNestedPMWith lam) exs'
                return lam {body = PatternMatches exs''}
          f k lam = do
                body' <- expandNestedPMWith lam (body lam)
                return lam {body = body'}
          optimizeMember (Function lam) = Function <$> f (lamName lam) lam
          optimizeMember expression = expandNestedPM expression
          optimizeHandler handler = do
            members' <- mapM optimizeMember (handlerMembers handler)
            pure handler { handlerMembers = members' }
          optimizeTargetHandler (effectName, parameters, members) = do
            members' <- mapM optimizeMember members
            pure (effectName, parameters, members')

-- | Traverse an expression looking for nested Function nodes with PatternMatches
-- bodies, and expand their CaseOf nodes. This handles the inline match pattern:
--   match expr | pat -> body
-- which desugars to App (Function (Lambda "__m" [] (PatternMatches [CaseOf ...]))) [expr]
-- The case optimization pass only processes top-level lambda bodies, missing these.
expandNestedPM :: Expr -> IntState Expr
expandNestedPM = expandNestedPMWith (mkLambda "#$nested_match" [] UNDEFINED UNDEFINED)

expandNestedPMWith :: Lambda -> Expr -> IntState Expr
expandNestedPMWith _ (Function lam@(Lambda _ _ (PatternMatches exs) _ _ _)) = do
    exs' <- mapM (expandCase lam) exs
    exs'' <- mapM (expandNestedPMWith lam) exs'
    return $ Function (lam {body = PatternMatches exs''})
expandNestedPMWith _ (Function lam) = do
    body' <- expandNestedPMWith lam (body lam)
    return $ Function (lam {body = body'})
expandNestedPMWith owner (App f args) = do
    f' <- expandNestedPMWith owner f
    args' <- mapM (expandNestedPMWith owner) args
    return $ App f' args'
expandNestedPMWith owner (PatternMatches exs) = do
    exs' <- mapM (expandCase owner) exs
    exs'' <- mapM (expandNestedPMWith owner) exs'
    return $ PatternMatches exs''
expandNestedPMWith owner (CaseOf vs ex si) = do
    ex' <- expandNestedPMWith owner ex
    return $ CaseOf vs ex' si
expandNestedPMWith owner (ExpandedCase checks ex si) = do
    checks' <- mapM (expandNestedPMWith owner) checks
    ex' <- expandNestedPMWith owner ex
    return $ ExpandedCase checks' ex' si
expandNestedPMWith owner (Binding v) = do
    val' <- expandNestedPMWith owner (val v)
    return $ Binding (v {val = val'})
expandNestedPMWith owner (Statements exs) = do
    exs' <- mapM (expandNestedPMWith owner) exs
    return $ Statements exs'
expandNestedPMWith owner (BinaryOp op l r) = do
    l' <- expandNestedPMWith owner l
    r' <- expandNestedPMWith owner r
    return $ BinaryOp op l' r'
expandNestedPMWith owner (NTuple fields) = do
    fields' <- mapM (\(n,e) -> do
      e' <- expandNestedPMWith owner e
      return (n, e')) fields
    return $ NTuple fields'
expandNestedPMWith owner (ConTuple ct exs) = do
    exs' <- mapM (expandNestedPMWith owner) exs
    return $ ConTuple ct exs'
expandNestedPMWith owner (Typed e ty) = do
    e' <- expandNestedPMWith owner e
    return $ Typed e' ty
expandNestedPMWith _ e = return e

-- choose which function to run
localMaybeAlt :: Maybe a -> IntState b -> (a -> IntState b) -> IntState b
localMaybeAlt Nothing  f g = f
localMaybeAlt (Just x) f g = g x


maybeEither :: Maybe a -> b -> (a -> b) -> b
maybeEither Nothing  d f = d
maybeEither (Just x) d f = f x

-- this one checks for ids that maybe arg=0 constructor applications
-- and fixes the expression properly
fixEmptyConstructor :: Environment -> Expr -> Expr
fixEmptyConstructor env ex@(Id name) =
    let mcons = lookupAnyConstructor name env in
    case mcons of
        Nothing -> ex
        Just (cons,i) -> ConTuple (ConsTag name i) []
fixEmptyConstructor env e = e

fixEmptyConstructors ex = do
    s <- get
    let env = currentEnvironment s
    pure $ traverseExpr (fixEmptyConstructor env) ex

-- this function is a mouthful and needs to be refactored A LOT
expandCase :: Lambda -> Expr -> IntState Expr
-- First, we expand nested Constructor applications in the pattern
-- matches into the flat list, left to right
-- Then, we map over all of the case x of val statements,
-- check if val has a top level binding and if yes - keep it,
-- if not - means it's a variable substitution and we need to do a
-- beta reduction
expandCase lam cs@(CaseOf recs ex si) = do
    -- liftIO $ putStrLn $ "Analyzing: " ++ ppr cs
    -- ex111 <- fixEmptyConstructors ex
    (cases, ex') <- (t recs ex ([]))
    return $ ExpandedCase cases ex' si
    where
        t [] expr cases = return (cases, expr)
        -- case nm of val
        t (v@(Var nm tp val):xs) expr cases = do
            -- liftIO $ putStrLn $ "Processing case of: " ++ ppVarCaseOf v
            -- liftIO $ putStrLn $ "Current expr is: " ++ ppr expr
            s <- get
            let env = currentEnvironment s
            case val of
                (Id name) -> do
                    res <- caseTransformIdTop env (Id nm) name expr
                    case res of
                        -- errors are terminating!
                        Left er -> do
                                    let lpl = mkLogPayload si (er ++ (ppr v) ++ "\n")
                                    logError lpl
                                    return (cases, expr)
                        Right (cases', expr') -> do t xs expr' (Prelude.concat[cases',cases])


                -- case nm of vval, first level constructor application:
                -- case x of Succ(n) -> App (Id Succ) [Id n]
                -- here we need to go deep and beta reduce
                -- n = tupleField(0,x)
                vval@(App (Id cons) ex5) -> do
                    -- (liftIO $ putStrLn $ "App case in t: \n")
                    -- liftIO $ pPrint vval

                    res1 <- caseTransformApp1 env (Id nm) cons ex5
                    case res1 of
                        -- error case is terminating!!!
                        Left er -> do
                                        let lpl = mkLogPayload si (er ++ (ppr v) ++ "\n")
                                        logError lpl
                                        return (cases, expr)
                        Right cs -> do
                            let newBoundVarExpr = (Id nm)
                            -- liftIO $ putStrLn $ "Created field access on top: " ++ ppr newBoundVarExpr
                            -- launching next level of recursion:
                            (cases',expr', errs') <- caseTransformApp2 0 False env newBoundVarExpr cons ex5 expr [] []

                            mapM_ (\er -> do
                                            let lpl = mkLogPayload si (er ++ (ppr v) ++ "\n")
                                            logError lpl)
                                errs'
                            t xs expr' (Prelude.concat[cases,cs,cases'])
                            -- t (i+1) xs expr' (Prelude.concat[cases,cases'])

                -- Canonical tuple patterns have no constructor tag. Their
                -- fields bind directly to stable positional projections.
                NTuple tupleFields -> do
                    let patterns = Prelude.map snd tupleFields
                    (cases', expr', errs') <-
                        caseTransformApp2 0 False env (Id nm) "<tuple>" patterns expr [] []
                    mapM_ (\er -> logError (mkLogPayload si (er ++ ppr v ++ "\n"))) errs'
                    t xs expr' (Prelude.concat [cases, cases'])

                -- case nm of literal value
                (Lit lit) -> do
                    let checkCase = ExprLiteralCheck lit (Id nm)
                    t xs expr (cases ++ [checkCase])


expandCase lam e = pure e

-- Case conversion for the pattern match is a sort of "double-recursive"
-- function that does the following:
-- when top-level pattern match check finds a constructor application
-- Con (a1, a2, Con2(b1, b2...)) it takes its arguments, existing cases
-- array, and iterates from left to right doing:
-- 1) beta-reduce when encountering Id n
-- 2) when encountering App (so a new cons application) -
--    - add a new case analysis into that array
--    - call itself to go down the tree

-- In all of these functions we are working with 2 arguments:
-- 1) list of consTag checks or equality checks that must be
--    folded in order with logical "and" and produce True in order for
-- 2) the right hand expression to be executed

-- First, helper pure functions:
-- case boundVarName of Id name -- difference between top level
-- and next level is only in how we make the beta-reduce, so
-- this one gets passed different functions as the first argument and that's it
caseTransformId :: (Expr->Expr) -> Environment -> Expr -> Name -> Expr -> IntState (Either String ([Expr],Expr))
caseTransformId f env boundVarExpr name expr = do
    -- liftIO $ putStrLn $ "Inside caseTransformId: name = " ++ name ++ " boundVar = " ++ ppr boundVarExpr
    maybeEither (lookupAnyConstructor name env)
            (let vt = Var name UNDEFINED (f boundVarExpr)
                 expr' = betaReduce vt expr
             in  do
                    -- liftIO $ putStrLn $ "after beta reduce: " ++ ppr expr'
                    return $ Right ([], expr'))
            -- ^^^ nothing found in the environment, making beta-reduce
            -- and returning NOTHING in place of the old case
            -- otherwise checking if it's a constructor and if it is,
            -- returning a correct new "case" expression
            (\(lambda, i) -> pure $ Right ([ExprConsTagCheck (ConsTag name i) (f boundVarExpr) ],expr))


-- for top level id, we are passing id as a function
caseTransformIdTop = caseTransformId id
-- for next level, we need to build a proper field access:
caseTransformIdInternal i = caseTransformId (mkTupleFieldAccessExpr i)
-- case boundVarName of Id name -- processing id inside constructor applications
-- example:
-- { Cons(a1,a2) } -> g(a1,a2)
-- once we are inside Cons we process a1 as tupleField(0,boundExpr)
-- where boundExpr in our case will be simply Id boundVarName
-- but as we go deeper it will build up as corresponding calls

-- now for the more complicated case of App ...
-- it is recursive in itself + requires some additional error checks
-- env: environment, boundVarName -
-- case boundVar name of (App (Id name) ex) -> expr
-- so name is a constructor name. We need to also do an error check
-- if it's not found in the environment!!!

-- so, this first function simply transforms the case statement to the
-- constructor check, plus checks for errors if there's no such constructor
-- in the environment. Thus we don't need to deal with the RHS of this case here.
caseTransformApp1 :: Environment -> Expr -> Name -> [Expr] -> IntState (Either String [Expr])
caseTransformApp1 env boundVarExpr name ex = do
    -- liftIO $ putStrLn $ "Inside caseTransformApp1m name: " ++ name
    -- liftIO $ putStrLn $ "Bound var: " ++ ppr boundVarExpr
    maybeEither (lookupAnyConstructor name env)
            (return $ Left ("Error: constructor " ++ name ++ " is not found in the environment"))
            -- ^^^ nothing found in the environment (neither constructors nor classDecls), it's an ERROR!
            -- otherwise
            (\(lambda, i) ->
                if (arity lambda == Prelude.length ex)
                then return $ Right [ExprConsTagCheck (ConsTag name i) boundVarExpr ]
                else return $ Left ("Error: constructor " ++ name ++ " application expects " ++ show (arity lambda) ++ " arguments and was given " ++ show (Prelude.length ex)))


-- case boundVar name of (App (Id name) ex) -> exp)r
-- this one falls inside the "ex" (e.g., Con (a1,a2,...) )
-- and iterates through it while building
caseTransformApp2 :: Int -> Bool -> Environment -> Expr -> Name -> [Expr] -> Expr -> [Expr] -> [String] -> IntState ([Expr], Expr, [String])
caseTransformApp2 i isTop env boundVarExpr name []          expr cases errs = return (cases,expr, errs)
-- Compiler-generated structural derivation preserves the checked field type
-- on each pattern binder. Keep that annotation on the projection introduced
-- by pattern expansion so Stage-R evidence closure never has to guess a field
-- type from an overloaded operation name.
caseTransformApp2 i isTop env boundVarExpr name ((Typed (Id x) fieldType):xs) expr cases errs = do
    let projected = if isTop
            then boundVarExpr
            else mkTupleFieldAccessExpr i boundVarExpr
        replacement = Typed projected fieldType
        binder = Var x fieldType replacement
        expr' = betaReduce binder expr
    caseTransformApp2 (i+1) isTop env boundVarExpr name xs expr' cases errs
-- case with ids is pretty straightforward
caseTransformApp2 i isTop env boundVarExpr name ((Id x):xs) expr cases errs = do
    -- (liftIO $ putStrLn $ "Id case in caseTransformApp2: " ++ x ++ " name: " ++ name)
    -- (liftIO $ putStrLn $ "Bound var expr: " ++ ppr boundVarExpr)
    res <- if isTop then caseTransformIdTop env boundVarExpr x expr
           else caseTransformIdInternal i env boundVarExpr x expr
    case (res) of
            -- error case is terminating!!!
            Left er -> return (cases, expr, er:errs)
            Right (cs, ex) -> caseTransformApp2 (i+1) isTop env boundVarExpr name xs ex (Prelude.concat[cases,cs]) errs
-- case with App is complex
caseTransformApp2 i isTop env boundVarExpr name ((App (Id cons) exs):xs) expr cases errs = do
    -- liftIO $ putStrLn $ "App case in caseTransformApp2: " ++ cons
    -- liftIO $ putStrLn $ "Bound var expr: " ++ ppr boundVarExpr
    -- first, run basic sanity check plus optional cases array expansion:
    let bv = if isTop then boundVarExpr else mkTupleFieldAccessExpr i boundVarExpr
    res1 <- caseTransformApp1 env bv cons exs
    case res1 of
            -- error case is terminating!!!
            Left er -> return (cases, expr, er:errs)
            -- in case all seems good and we got additional case expressions
            -- things get trickier - now we need to launch NEW
            -- caseTransformApp2 and go down a level, gather all
            -- expression changes and additional cases, and only then move on
            -- so it's a recursion inside a recursion. Will it even work???
            -- for example, we have a case:
            -- {case x of Cons (a1, Cell (b1, b2) )}
            -- we moved past a1 and encountered Cell application
            Right cs -> do
                let newBoundVarExpr = mkTupleFieldAccessExpr i boundVarExpr
                -- liftIO $ putStrLn $ "Case #: " ++ show i ++ ", Created field access: " ++ ppr newBoundVarExpr
                -- launching next level of recursion:
                (cases',expr', errs') <- caseTransformApp2 0 False env newBoundVarExpr cons exs expr [] []
                -- once we got results of the next level of recursion in ' vars, continue our current recursion:
                caseTransformApp2 (i+1) isTop env boundVarExpr name xs expr' (Prelude.concat[cases,cs,cases']) (Prelude.concat[errs',errs])
-- Nested tuple pattern: recurse into the projected tuple without a tag check.
caseTransformApp2 i isTop env boundVarExpr name ((NTuple fields):xs) expr cases errs = do
    let tupleBase = if isTop then boundVarExpr else mkTupleFieldAccessExpr i boundVarExpr
    (nestedCases, expr', nestedErrs) <-
        caseTransformApp2 0 False env tupleBase "<tuple>" (Prelude.map snd fields) expr [] []
    caseTransformApp2 (i+1) isTop env boundVarExpr name xs expr'
      (Prelude.concat [cases, nestedCases]) (Prelude.concat [nestedErrs, errs])
-- literal pattern inside constructor application
caseTransformApp2 i isTop env boundVarExpr name ((Lit lit):xs) expr cases errs = do
    let bv = if isTop then boundVarExpr else mkTupleFieldAccessExpr i boundVarExpr
    let checkCase = ExprLiteralCheck lit bv
    caseTransformApp2 (i+1) isTop env boundVarExpr name xs expr (cases ++ [checkCase]) errs
-- the rest is errors, so terminating
caseTransformApp2 i isTop env boundVarExpr name eee expr cases errs =
    return (cases,expr, ("Error: only constructor applications, literals, or ids are allowed inside pattern matches on the left side, and we encountered " ++ ppr eee):errs)

-- | Check sealed class exhaustiveness in pattern matches.
-- After case optimization, traverse all lambdas and warn if a PatternMatches
-- over a sealed class hierarchy is missing branches.
checkSealedExhaustiveness :: IntState ()
checkSealedExhaustiveness = do
    s <- get
    let env = currentEnvironment s
    let lambdas = topLambdas env
    mapM_ (checkLambda env) (Map.elems lambdas)
    let instLambdas = instanceLambdas env
    mapM_ (checkLambda env) (Map.elems instLambdas)
  where
    checkLambda env lam = case body lam of
        PatternMatches cases -> checkCases env lam cases
        _ -> pure ()

    checkCases env lam cases = do
        let funcName = lamName lam
        -- Extract ConsTag names from ExpandedCase patterns
        let matchedNames = Data.List.nub [nm | ExpandedCase checks _ _ <- cases
                                              , ExprConsTagCheck (ConsTag nm _) _ <- checks]
        -- Check if any matched name belongs to a sealed class hierarchy
        let sealedParents = Data.List.nub [pn | nm <- matchedNames
                                               , Just cm <- [lookupClass nm env]
                                               , Just pn <- [cmParent cm]
                                               , isSealedClass pn env]
        -- For each sealed parent, check exhaustiveness
        mapM_ (checkSealed env lam matchedNames cases) sealedParents

    checkSealed env lam matchedNames cases parentName = do
        let funcName = lamName lam
        let allChildren = Prelude.filter (/= parentName) (getAllSubclasses parentName env)
        let hasWildcard = Prelude.any isWildcard cases
        let missing = Prelude.filter (`Prelude.notElem` matchedNames) allChildren
        when (not hasWildcard && not (Prelude.null missing)) $ do
            pol <- safeCoverage . currentFlags <$> get
            emitSafety pol (mkLogPayload (lamSrcInfo lam) ("[sealed] non-exhaustive match in " ++ funcName
                ++ ": missing " ++ Data.List.intercalate ", " missing
                ++ " from sealed class " ++ parentName ++ "\n"))

    -- A case with empty checks is a wildcard/default case
    isWildcard (ExpandedCase [] _ _) = True
    isWildcard (CaseOf [] _ _)       = True
    isWildcard _                     = False

-- ============================================================================
-- POSITIVITY CHECKING (Pass 2.1)
-- ============================================================================
-- Ensures inductive type definitions are well-founded: the type being defined
-- only appears in strictly positive positions in constructor arguments.
-- Negative occurrence (e.g., type Bad = MkBad(f: Bad -> Int)) would allow
-- non-termination and logical inconsistency.

data Polarity = Positive | Negative deriving (Eq, Show)

flipPolarity :: Polarity -> Polarity
flipPolarity Positive = Negative
flipPolarity Negative = Positive

-- | Check all sum types in the environment for strict positivity.
positivityCheckPass :: IntState ()
positivityCheckPass = do
    s <- get
    let flags = currentFlags s
    when (safePositivity flags /= PolicyOff) $ do
        let env = currentEnvironment s
            declarations = inductiveDeclarations env
            signatures = inferPositivitySignatures env declarations
        mapM_ (checkPositivityComponent signatures)
          (inductiveComponents declarations)

type PositivitySignatures = Map.HashMap Name [Bool]

inductiveDeclarations :: Environment -> Map.HashMap Name Lambda
inductiveDeclarations env = Map.fromList
  [ (typeName, lambda)
  | (typeName, SumType lambda) <- Map.toList (types env)
  , case body lambda of Constructors _ -> True; _ -> False
  ]

inductiveComponents :: Map.HashMap Name Lambda -> [SCC (Name, Lambda)]
inductiveComponents declarations = stronglyConnComp
  [ ((typeName, lambda), typeName, dependencies lambda)
  | (typeName, lambda) <- Map.toList declarations
  ]
  where
    knownNames = Set.fromList (Map.keys declarations)
    dependencies lambda = Data.List.nub
      [ referenced
      | constructor <- constructorsOf lambda
      , field <- params constructor
      , node <- typeTree (typ field)
      , referenced <- case node of
          Id name -> [name]
          App (Id name) _ -> [name]
          _ -> []
      , Set.member referenced knownNames
      ]

inferPositivitySignatures :: Environment -> Map.HashMap Name Lambda
                          -> PositivitySignatures
inferPositivitySignatures _ declarations = fixedPoint seed
  where
    seed = Map.union trustedPrimitivePositivity $ Map.fromList
      [(name, replicate (length (params lambda)) False)
      | (name, lambda) <- Map.toList declarations]
    fixedPoint signatures =
      let next = Map.union trustedPrimitivePositivity $ Map.mapWithKey
            (inferDeclarationSignature signatures) declarations
      in if next == signatures then next else fixedPoint next
    inferDeclarationSignature signatures owner lambda =
      [ all (parameterStrictlyPositive signatures owner index (name parameter))
          [typ field | constructor <- constructorsOf lambda, field <- params constructor]
      | (index, parameter) <- zip [0..] (params lambda)
      ]
    -- Positivity certificates for opaque standard primitives are part of the
    -- trusted language kernel. User-defined primitive constructors receive no
    -- certificate merely from being opaque.
    trustedPrimitivePositivity = Map.fromList
      [ (name, replicate arity True)
      | (name, arity) <-
          [ ("Array", 1), ("Ref", 1), ("MutArray", 1)
          , ("TypeRep", 1), ("RuntimeTypeRep", 1)
          , ("TypeCode", 2), ("DataCode", 2), ("TypeView", 2), ("DataShape", 2)
          , ("Vec2", 1), ("Vec4", 1), ("Vec8", 1), ("Vec16", 1)
          ]
      ]

constructorsOf :: Lambda -> [Lambda]
constructorsOf lambda = case body lambda of
  Constructors constructors -> constructors
  _ -> []

parameterStrictlyPositive :: PositivitySignatures -> Name -> Int -> Name
                          -> Expr -> Bool
parameterStrictlyPositive signatures owner ownerIndex parameter = go Positive
  where
    go polarity expression = case expression of
      Id name
        | name == parameter -> polarity == Positive
        | otherwise -> True
      Pi _ domain codomain -> go (flipPolarity polarity) domain && go polarity codomain
      App (Id headName) arguments -> and
        [ checkArgument headName argumentIndex argument
        | (argumentIndex, argument) <- zip [0..] arguments
        , containsParameter argument
        ]
        where
          checkArgument headName argumentIndex argument
            | headName == owner && argumentIndex == ownerIndex
                && argument == Id parameter = polarity == Positive
            | parameterSlotPositive signatures headName argumentIndex = go polarity argument
            | otherwise = False
      App callee arguments
        | any containsParameter (callee : arguments) -> False
        | otherwise -> True
      _ -> all (go polarity) (typeChildren expression)
    containsParameter = any isParameter . typeTree
    isParameter (Id name) = name == parameter
    isParameter _ = False

parameterSlotPositive :: PositivitySignatures -> Name -> Int -> Bool
parameterSlotPositive signatures typeName index =
  case Map.lookup typeName signatures of
    Just slots | index < length slots -> slots !! index
    _ -> False

checkPositivityComponent :: PositivitySignatures -> SCC (Name, Lambda)
                         -> IntState ()
checkPositivityComponent signatures component =
  let declarations = case component of
        AcyclicSCC declaration -> [declaration]
        CyclicSCC recursiveDeclarations -> recursiveDeclarations
      members = Set.fromList (Prelude.map fst declarations)
  in mapM_ (checkTypePositivity signatures members) declarations

checkTypePositivity :: PositivitySignatures -> Set.Set Name -> (Name, Lambda)
                    -> IntState ()
checkTypePositivity signatures members (typeName, lambda) =
  mapM_ (checkConstructorPositivity signatures members typeName)
    (constructorsOf lambda)

checkConstructorPositivity :: PositivitySignatures -> Set.Set Name -> Name
                           -> Lambda -> IntState ()
checkConstructorPositivity signatures members typName conLam = do
    let conName = lamName conLam
        paramTypes = Prelude.map typ (params conLam)
    mapM_ (\paramTy ->
        case checkStrictPositive signatures members Positive paramTy of
            Just path -> do
                pol <- safePositivity . currentFlags <$> get
                emitSafety pol (mkLogPayload (lamSrcInfo conLam)
                    ("[positivity] recursive component containing " ++ typName
                     ++ " is not strictly positive in constructor "
                     ++ conName ++ ": " ++ path ++ "\n"))
            Nothing -> pure ()
        ) paramTypes

checkStrictPositive :: PositivitySignatures -> Set.Set Name -> Polarity
                    -> Expr -> Maybe String
checkStrictPositive signatures component = go
  where
    go polarity expression = case expression of
      Id name
        | Set.member name component && polarity == Negative ->
            Just (name ++ " occurs in a function-negative position")
        | otherwise -> Nothing
      Pi _ domain codomain ->
        firstProblem "in function domain: " (go (flipPolarity polarity) domain)
          (go polarity codomain)
      App (Id headName) arguments
        | Set.member headName component ->
            if polarity == Negative
              then Just (headName ++ " is applied in a function-negative position")
              else checkAppliedArguments polarity headName arguments
        | otherwise -> checkAppliedArguments polarity headName arguments
      App callee arguments
        | containsComponent (callee : arguments) ->
            Just "recursive occurrence appears under an unknown applied type constructor"
        | otherwise -> Nothing
      _ -> firstIn (Prelude.map (go polarity) (typeChildren expression))

    checkAppliedArguments polarity headName arguments = firstIn
      [ if containsComponent [argument]
          then if parameterSlotPositive signatures headName index
            then go polarity argument
            else Just ("recursive occurrence appears in uncertified parameter "
              ++ show index ++ " of " ++ headName)
          else Nothing
      | (index, argument) <- zip [0..] arguments
      ]

    containsComponent expressions = any isComponent
      [node | expression <- expressions, node <- typeTree expression]
    isComponent (Id name) = Set.member name component
    isComponent _ = False

    firstProblem prefix (Just problem) _ = Just (prefix ++ problem)
    firstProblem _ Nothing alternative = alternative
    firstIn [] = Nothing
    firstIn (Just problem : _) = Just problem
    firstIn (Nothing : rest) = firstIn rest

-- ============================================================================
-- TERMINATION CHECKING (Pass 2.2)
-- ============================================================================
-- Checks that recursive functions make structurally decreasing calls.
-- A call is structurally decreasing if at least one argument is a strict
-- subterm of the corresponding parameter (obtained by pattern matching).

-- | Check top-level functions for termination, scoped to current module only.
-- Extracts function names from parsedModule and only checks those lambdas,
-- preventing duplicate warnings when multiple modules share the environment.
terminationCheckPass :: IntState ()
terminationCheckPass = do
    s <- get
    let flags = currentFlags s
        env = currentEnvironment s
        md = parsedModule s
        lambdas = topLambdas env
        -- Scope diagnostics and transparency updates to declarations from this
        -- module. Imported declarations retain metadata loaded from their cache.
        moduleNames = Set.fromList (extractModuleFuncNames md)
        moduleLambdas = Map.filterWithKey (\k _ -> k `Set.member` moduleNames) lambdas
        topEntries =
            [ (n, n, lam, maybe (body lam) id (lookupPreOptBody n md))
            | (n, lam) <- Map.toList moduleLambdas
            ]
        instanceEntries = extractModuleInstanceEntries env md
        update table (key, recursiveName, lam, sourceBody) =
            if conversionEligible env recursiveName lam sourceBody
            then Map.insert key True table
            else Map.delete key table
        transparency = Prelude.foldl update (conversionTransparent env)
            (topEntries ++ instanceEntries)
    put s { currentEnvironment = env { conversionTransparent = transparency } }
    when (safeTermination flags /= PolicyOff) $
        mapM_ (checkFuncTerminationBody env) topEntries

-- | Extract function names from parsedModule expressions.
-- Only includes top-level functions — NOT instance methods (which live in
-- instanceLambdas, not topLambdas) and NOT algebra/structure defaults.
-- Including instance method names would match the algebra's default body
-- in topLambdas (e.g., combine, !=), causing false positives.
extractModuleFuncNames :: [(Expr, SourceInfo)] -> [Name]
extractModuleFuncNames = concatMap (go . fst)
  where
    go (Function lam) = [lamName lam]
    go _ = []

checkFuncTermination :: Environment -> (Name, Lambda) -> IntState ()
checkFuncTermination env (funcName, lam) = do
    s <- get
    let preOptBody = lookupPreOptBody funcName (parsedModule s)
        bodyForCheck = maybe (body lam) id preOptBody
    checkFuncTerminationBody env (funcName, funcName, lam, bodyForCheck)

checkFuncTerminationBody :: Environment -> (Name, Name, Lambda, Expr) -> IntState ()
checkFuncTerminationBody _ (_, funcName, lam, bodyForCheck) = do
    -- Skip type-level lambdas (type constructors like Maybe, List, etc.)
    -- Their return type is U _ (a universe level), not a value type.
    let isTypeLevelLam = case lamType lam of
            U _ -> True
            _   -> False
    when (not isTypeLevelLam) $ do
      -- Use the PRE-optimization body from parsedModule for subterm collection.
      -- After case optimization (Pass 2), CaseOf nodes become ExpandedCase which
      -- loses the original constructor pattern bindings. The pre-optimization body
      -- still has CaseOf with Succ(k), Z, Cons(h,t) etc. — needed for structural
      -- subterm detection.
      -- Debug: uncomment to trace termination analysis
      -- when (funcName == "plus") $ do
      --     let paramNames2 = Set.fromList (Prelude.map name (params lam))
      --     compilerMsg Normal $ "  [DBG] plus: subterms = " ++ show (collectSubterms bodyForCheck paramNames2)
      --     compilerMsg Normal $ "  [DBG] plus: callArgs = " ++ show (Prelude.map (Prelude.map ppr) (collectRecursiveCallArgs funcName bodyForCheck))
      -- Collect all names referenced in the body
      let refs = Set.fromList (collectIdRefs bodyForCheck)
      -- Check if function is self-recursive
      when (funcName `Set.member` refs) $ do
        -- Get the function's parameter names
        let paramNames = Set.fromList (Prelude.map name (params lam))
        -- Find all pattern-destructured bindings (constructor subterms)
        let subterms = collectSubterms bodyForCheck paramNames
        -- Find all recursive call sites
        let callArgs = collectRecursiveCallArgs funcName bodyForCheck
        -- Check that at least one recursive call has a structurally smaller argument
        let allSafe = Prelude.all (hasDecreasingArg subterms) callArgs
        when (not allSafe && not (Prelude.null callArgs)) $ do
            pol <- safeTermination . currentFlags <$> get
            emitSafety pol (mkLogPayload (lamSrcInfo lam)
                ("[termination] function " ++ funcName
                 ++ " may not terminate: no structurally decreasing argument detected in recursive call(s)\n"))

-- | Exact instance entries declared by the current module. Generated defaults
-- remain opaque unless their own declaration is checked in its defining module.
extractModuleInstanceEntries :: Environment -> [(Expr, SourceInfo)]
                             -> [(Name, Name, Lambda, Expr)]
extractModuleInstanceEntries env = concatMap fromDecl
  where
    fromDecl (Instance _ mTag typeArgs impls _, _) =
      let typeNames = Prelude.map typeName typeArgs
      in [ (key, lamName lam, stored, body lam)
         | Function lam <- impls
         , let key = mkInstanceKey (lamName lam) typeNames mTag
         , Just stored <- [Map.lookup key (instanceLambdas env)]
         ]
    fromDecl _ = []

    typeName = semanticTypeKey

-- | Conversion may unfold only declarations whose source body is pure and
-- whose direct recursion is structurally decreasing. Calls reached while
-- evaluating the body are independently filtered through the same metadata.
conversionEligible :: Environment -> Name -> Lambda -> Expr -> Bool
conversionEligible env recursiveName lam sourceBody =
    body lam /= Intrinsic
    && body lam /= Derive
    && not (containsForbiddenConversion sourceBody)
    && not (Prelude.any (`Map.member` effectOps env) (collectIdRefs sourceBody))
    && structurallyTerminates recursiveName lam sourceBody

structurallyTerminates :: Name -> Lambda -> Expr -> Bool
structurallyTerminates funcName lam sourceBody =
    let refs = Set.fromList (collectIdRefs sourceBody)
        callArgs = collectRecursiveCallArgs funcName sourceBody
        paramNames = Set.fromList (Prelude.map name (params lam))
        subterms = collectSubterms sourceBody paramNames
    in if funcName `Set.notMember` refs
       then True
       else not (Prelude.null callArgs)
            && Prelude.all (hasDecreasingArg subterms) callArgs

-- Keep the conversion evaluator independent of effects, placement, foreign
-- calls, mutable actions, and runtime class/record machinery.
containsForbiddenConversion :: Expr -> Bool
containsForbiddenConversion e = case e of
    Intrinsic -> True
    Derive -> True
    Action _ -> True
    ActionBlock _ -> True
    HandleWith _ _ -> True
    EffectDecl _ _ _ _ -> True
    HandlerDecl _ _ _ _ _ -> True
    TargetBlock _ _ -> True
    TargetSwitch _ -> True
    ExternFunc _ _ _ _ -> True
    ReprCast _ _ -> True
    RecordUpdate _ _ -> True
    OverrideApp _ _ _ -> True
    _ -> Prelude.any containsForbiddenConversion (conversionChildren e)

conversionChildren :: Expr -> [Expr]
conversionChildren (App f xs) = f : xs
conversionChildren (NTuple fs) = Prelude.map snd fs
conversionChildren (ConTuple _ xs) = xs
conversionChildren (UnaryOp _ x) = [x]
conversionChildren (BinaryOp _ x y) = [x, y]
conversionChildren (Function l) = [body l]
conversionChildren (PatternMatches xs) = xs
conversionChildren (CaseOf vs x _) = Prelude.map val vs ++ [x]
conversionChildren (ExpandedCase checks x _) = checks ++ [x]
conversionChildren (PatternGuard _ x) = [x]
conversionChildren (Typed x t) = [x, t]
conversionChildren (RecFieldAccess _ x) = [x]
conversionChildren (IfThenElse c t f) = [c, t, f]
conversionChildren (LetIn bs x) = Prelude.map snd bs ++ [x]
conversionChildren (Pi _ a b) = [a, b]
conversionChildren (Sigma _ a b) = [a, b]
conversionChildren (Telescope fs) = Prelude.map snd fs
conversionChildren (RowExtend _ t r) = [t, r]
conversionChildren (EffType r t) = [r, t]
conversionChildren (Implicit x) = [x]
conversionChildren (NamedRef x _) = [x]
conversionChildren (ArrayLit xs) = xs
conversionChildren (RecordConstruct _ fs) = Prelude.map snd fs
conversionChildren (SubtypeCoerce x a b) = [x, a, b]
conversionChildren (LevelConstrained _ x) = [x]
conversionChildren (Lit (LList xs)) = xs
conversionChildren (Lit (LVec xs)) = xs
conversionChildren (Lit (LNTuple fs)) = Prelude.map snd fs
conversionChildren _ = []

-- | Look up a function's pre-optimization body from parsedModule.
lookupPreOptBody :: Name -> [(Expr, SourceInfo)] -> Maybe Expr
lookupPreOptBody fn [] = Nothing
lookupPreOptBody fn ((Function lam, _):rest)
    | lamName lam == fn = Just (body lam)
    | otherwise = lookupPreOptBody fn rest
lookupPreOptBody fn ((Instance _ _ _ impls _, _):rest) =
    case [body l | Function l <- impls, lamName l == fn] of
        (b:_) -> Just b
        []    -> lookupPreOptBody fn rest
lookupPreOptBody fn (_:rest) = lookupPreOptBody fn rest

-- | Collect names that are structural subterms of function parameters.
-- When we see a pattern like | Succ(n) -> ..., then n is a subterm of the
-- matched parameter.
collectSubterms :: Expr -> Set.Set Name -> Set.Set Name
collectSubterms (PatternMatches cases) paramNames =
    Set.unions (Prelude.map (`collectSubtermsCase` paramNames) cases)
-- Inline `match value | ...` is represented as an immediately applied
-- anonymous matcher. Carry structural provenance from each accepted argument
-- to the corresponding generated lambda parameter.
collectSubterms (App (Function lam) args) paramNames =
    let aliases = Set.fromList
            [ name param
            | (param, Id argumentName) <- Prelude.zip (params lam) args
            , argumentName `Set.member` paramNames
            ]
        nested = collectSubterms (body lam) aliases
        argumentSubterms = Set.unions (Prelude.map (`collectSubterms` paramNames) args)
    in nested `Set.union` argumentSubterms
collectSubterms expr paramNames =
    Set.unions (Prelude.map (`collectSubterms` paramNames) (conversionChildren expr))

collectSubtermsCase :: Expr -> Set.Set Name -> Set.Set Name
-- CaseOf: patterns bind subterms when matching constructors
collectSubtermsCase (CaseOf pats bodyExpr _) paramNames =
    let matchedPatterns =
            [ v
            | v <- pats
            , name v `Set.member` paramNames
            , isConstructorPattern (val v)
            ]
        innerSubterms = Set.fromList (Prelude.concatMap extractInnerBindings matchedPatterns)
        bodySubterms = collectSubterms bodyExpr (paramNames `Set.union` innerSubterms)
    in innerSubterms `Set.union` bodySubterms
-- ExpandedCase: the expanded form after pass 2
collectSubtermsCase (ExpandedCase _ bodyExpr _) paramNames =
    collectSubterms bodyExpr paramNames
collectSubtermsCase _ _ = Set.empty

-- | Check if a value is a constructor application pattern
isConstructorPattern :: Expr -> Bool
isConstructorPattern (App (Id n) _) = isUpperName n
isConstructorPattern (ConTuple _ _) = True
isConstructorPattern _ = False

-- | Extract variable names bound inside constructor pattern applications
extractInnerBindings :: Var -> [Name]
extractInnerBindings (Var _ _ (App (Id _) args)) =
    [n | Id n <- args, not (isUpperName n)]
extractInnerBindings (Var _ _ (ConTuple _ args)) =
    [n | Id n <- args, not (isUpperName n)]
extractInnerBindings _ = []

-- | Collect argument lists from recursive calls: f(arg1, arg2, ...)
collectRecursiveCallArgs :: Name -> Expr -> [[Expr]]
collectRecursiveCallArgs funcName = go
  where
    go (App (Id n) args) | n == funcName = [args] ++ concatMap go args
    go (App f args) = go f ++ concatMap go args
    go (NTuple fields) = concatMap (go . snd) fields
    go (ConTuple _ es) = concatMap go es
    go (BinaryOp _ e1 e2) = go e1 ++ go e2
    go (UnaryOp _ e) = go e
    go (Function lam) = go (body lam)
    go (PatternMatches cases) = concatMap go cases
    go (CaseOf _ e _) = go e
    go (ExpandedCase _ e _) = go e
    go (Typed e _) = go e
    go _ = []

-- | Check if at least one argument is a known structural subterm
hasDecreasingArg :: Set.Set Name -> [Expr] -> Bool
hasDecreasingArg subterms args =
    Prelude.any isSubtermArg args
  where
    isSubtermArg (Id n) = n `Set.member` subterms
    isSubtermArg _ = False

isUpperName :: Name -> Bool
isUpperName [] = False
isUpperName (c:_) = c >= 'A' && c <= 'Z'

-- ============================================================================
-- PATTERN MATCH COVERAGE CHECKING (Pass 2.3)
-- ============================================================================
-- Checks that pattern matches over algebraic data types are exhaustive:
-- all constructors of the matched type are covered, or a wildcard/default
-- case is present.

-- | Check all functions for pattern match coverage.
coverageCheckPass :: IntState ()
coverageCheckPass = do
    s <- get
    let flags = currentFlags s
    when (safeCoverage flags /= PolicyOff) $ do
        let env = currentEnvironment s
        let lambdas = topLambdas env
        mapM_ (checkLambdaCoverage env) (Map.elems lambdas)
        let instLambdas = instanceLambdas env
        mapM_ (checkLambdaCoverage env) (Map.elems instLambdas)

checkLambdaCoverage :: Environment -> Lambda -> IntState ()
checkLambdaCoverage env lam = case body lam of
    PatternMatches cases -> checkCasesCoverage env lam cases
    _ -> pure ()

checkCasesCoverage :: Environment -> Lambda -> [Expr] -> IntState ()
checkCasesCoverage env lam cases = do
    -- Check if there's a wildcard/default case
    let hasWildcard = Prelude.any isCoverageWildcard cases
    if hasWildcard
        then pure ()  -- wildcard covers everything
        else do
            -- Extract matched constructor names from all cases
            let matchedCons = Data.List.nub [nm | ExpandedCase checks _ _ <- cases
                                                , ExprConsTagCheck (ConsTag nm _) _ <- checks]
            -- For each matched constructor, find its parent type
            let parentTypes = Data.List.nub [pn | nm <- matchedCons
                                                , Just pn <- [lookupTypeOfConstructor nm env]]
            -- For each parent type, check exhaustiveness
            mapM_ (checkTypeCoverage env lam matchedCons) parentTypes

checkTypeCoverage :: Environment -> Lambda -> [Name] -> Name -> IntState ()
checkTypeCoverage env lam matchedCons typName = do
    let funcName = lamName lam
    -- Get all constructors of this type
    case lookupType typName env of
        Just (SumType typLam) -> case body typLam of
            Constructors cons -> do
                let allConsNames = Prelude.map lamName cons
                    missing = Prelude.filter (`Prelude.notElem` matchedCons) allConsNames
                when (not (Prelude.null missing)) $ do
                    pol <- safeCoverage . currentFlags <$> get
                    emitSafety pol (mkLogPayload (lamSrcInfo lam)
                        ("[coverage] non-exhaustive pattern match in " ++ funcName
                         ++ ": missing " ++ Data.List.intercalate ", " missing
                         ++ " from type " ++ typName ++ "\n"))
            _ -> pure ()
        _ -> pure ()

-- A case with empty checks is a wildcard/default case
isCoverageWildcard :: Expr -> Bool
isCoverageWildcard (ExpandedCase [] _ _) = True
isCoverageWildcard (CaseOf [] _ _)       = True
isCoverageWildcard _                     = False
