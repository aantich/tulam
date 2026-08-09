{-# LANGUAGE OverloadedStrings #-}

-- | CLM Core-to-Core optimization pass framework.
-- Each pass is a named, individually-toggleable transformation on CLM expressions.
-- Passes run after CLM conversion (Pass 4) and before interpretation/codegen.
module CLMOptimize
    ( optimizeCLMProgram
    , optimizeCLMPass
    , enabledCLMPasses
    , CLMOptResult(..)
    , CLMOptPass(..)
    , allCLMPasses
    -- Utilities
    , freeVarsCLM
    , clmSize
    , isPureCLM
    , isValueCLM
    ) where

import CLM
import Surface (Name, Literal(..), ConsTag(..))
import Logs (SourceInfo(..))
import State (OptFlags(..))
import Intrinsics (lookupIntrinsic, boolToCLM)

import qualified Control.Monad.State.Strict as MState
import Data.HashMap.Strict as Map
import qualified Data.Set as Set

--------------------------------------------------------------------------------
-- Pass framework
--------------------------------------------------------------------------------

-- | A named, self-contained optimization pass
data CLMOptPass = CLMOptPass
    { passName  :: String                              -- e.g. "constant-fold"
    , passDescr :: String                              -- human description
    , passRun   :: Map.HashMap Name CLMLam -> CLMExpr -> CLMExpr
      -- ^ Pure transformation.  The map is the current closed artifact, not
      -- the mutable compiler environment.
    }

-- | Result of one pure artifact-local optimization pass.
data CLMOptResult = CLMOptResult
    { optPassName :: String
    , optPassDescription :: String
    , optChangedFunctions :: Int
    , optNodesBefore :: Int
    , optNodesAfter :: Int
    } deriving (Show, Eq)

-- | Master registry of all available passes (in execution order)
allCLMPasses :: [CLMOptPass]
allCLMPasses =
    [ etaReducePass
    , inlineSmallPass
    , constantFoldPass
    , knownConstructorPass
    , deadCodeElimPass
    ]

-- | Optimize exactly the closed program that will be handed to a backend.
-- This API is deliberately pure so compiled artifacts cannot accidentally
-- consume a different CLM snapshot from the one reported by optimization.
optimizeCLMProgram :: OptFlags -> Map.HashMap Name CLMLam
                   -> (Map.HashMap Name CLMLam, [CLMOptResult])
optimizeCLMProgram flags initial
    | not (optimizeEnabled flags) = (initial, [])
    | otherwise = Prelude.foldl runOne (initial, []) (enabledCLMPasses flags)
  where
    runOne (program, reports) pass =
        let (optimized, report) = optimizeCLMPass pass program
        in (optimized, reports ++ [report])

enabledCLMPasses :: OptFlags -> [CLMOptPass]
enabledCLMPasses flags
  | not (optimizeEnabled flags) = []
  | otherwise = Prelude.filter
      (\pass -> isPassEnabled (passName pass) flags) allCLMPasses

-- | Run one registered optimization strategy over one immutable function map.
optimizeCLMPass :: CLMOptPass -> Map.HashMap Name CLMLam
                -> (Map.HashMap Name CLMLam, CLMOptResult)
optimizeCLMPass pass program =
    let transform = passRun pass program
        optimized = Map.map (applyToLam transform) program
        beforeSize = totalMapSize program
        afterSize = totalMapSize optimized
        changed = changedCount program optimized
    in (optimized, CLMOptResult
      { optPassName = passName pass
      , optPassDescription = passDescr pass
      , optChangedFunctions = changed
      , optNodesBefore = beforeSize
      , optNodesAfter = afterSize
      })
  where
    applyToLam transform (CLMLam variables expression) =
      CLMLam variables (transform expression)
    applyToLam transform (CLMLamCases variables expressions) =
      CLMLamCases variables (Prelude.map transform expressions)

    totalMapSize = sum . Prelude.map lamSize . Map.elems
    lamSize (CLMLam _ expression) = clmSize expression
    lamSize (CLMLamCases _ expressions) = sum (Prelude.map clmSize expressions)
    changedCount before after = Prelude.length
      [ name
      | (name, old) <- Map.toList before
      , Just new <- [Map.lookup name after]
      , old /= new
      ]

-- | Check if a specific pass is enabled
isPassEnabled :: String -> OptFlags -> Bool
isPassEnabled nm flags = case nm of
    "eta-reduce"        -> optEtaReduce flags
    "constant-fold"     -> optConstantFold flags
    "known-constructor" -> optKnownConstructor flags
    "dead-code-elim"    -> optDeadCodeElim flags
    "inline-small"      -> optInlineSmall flags
    _                   -> True  -- unknown passes enabled by default

--------------------------------------------------------------------------------
-- Utility functions
--------------------------------------------------------------------------------

-- | Compute the set of free variables in a CLM expression
freeVarsCLM :: CLMExpr -> Set.Set Name
freeVarsCLM (CLMID nm)     = Set.singleton nm
freeVarsCLM (CLMLIT _)     = Set.empty
freeVarsCLM CLMEMPTY        = Set.empty
freeVarsCLM CLMPRIMCALL     = Set.empty
freeVarsCLM (CLMU _)        = Set.empty
freeVarsCLM (CLMERR _ _)    = Set.empty
freeVarsCLM (CLMREF _)      = Set.empty
freeVarsCLM (CLMMUTARRAY _) = Set.empty
freeVarsCLM (CLMMCALL obj _ args) = Set.union (freeVarsCLM obj) (Set.unions (Prelude.map freeVarsCLM args))
freeVarsCLM (CLMSCALL obj _ args) = Set.union (freeVarsCLM obj) (Set.unions (Prelude.map freeVarsCLM args))
freeVarsCLM (CLMNEW _ args)       = Set.unions (Prelude.map freeVarsCLM args)
freeVarsCLM (CLMCON _ exs)  = Set.unions (Prelude.map freeVarsCLM exs)
freeVarsCLM (CLMTUPLE fields) = Set.unions (Prelude.map (freeVarsCLM . snd) fields)
freeVarsCLM (CLMARRAY exs)  = Set.unions (Prelude.map freeVarsCLM exs)
freeVarsCLM (CLMVECTOR exs) = Set.unions (Prelude.map freeVarsCLM exs)
freeVarsCLM (CLMAPP f exs)  = Set.union (freeVarsCLM f) (Set.unions (Prelude.map freeVarsCLM exs))
freeVarsCLM (CLMIAP f exs)  = Set.union (freeVarsCLM f) (Set.unions (Prelude.map freeVarsCLM exs))
freeVarsCLM (CLMPAP f exs)  = Set.union (freeVarsCLM f) (Set.unions (Prelude.map freeVarsCLM exs))
freeVarsCLM (CLMBIND _ ex) = freeVarsCLM ex
freeVarsCLM (CLMFieldAccess _ ex) = freeVarsCLM ex
freeVarsCLM (CLMPROG exs)   = freeVarsProgram exs
  where
    freeVarsProgram [] = Set.empty
    freeVarsProgram (CLMBIND name value:rest) = Set.union
      (freeVarsCLM value) (Set.delete name (freeVarsProgram rest))
    freeVarsProgram (value:rest) = Set.union
      (freeVarsCLM value) (freeVarsProgram rest)
freeVarsCLM (CLMTYPED e1 _) = freeVarsCLM e1
freeVarsCLM (CLMCASE checks body) =
    Set.union (Set.unions (Prelude.map freeVarsCheck checks)) (freeVarsCLM body)
  where
    freeVarsCheck (CLMCheckTag _ e) = freeVarsCLM e
    freeVarsCheck (CLMCheckLit _ e) = freeVarsCLM e
freeVarsCLM (CLMEFFECT _ args) = Set.unions (Prelude.map freeVarsCLM args)
freeVarsCLM (CLMREQUEST _ args continuation) = Set.union
  (Set.unions (Prelude.map freeVarsCLM args)) (freeVarsLam continuation)
  where
    freeVarsLam (CLMLam vars body) =
      Set.difference (freeVarsCLM body) (Set.fromList (Prelude.map fst vars))
    freeVarsLam (CLMLamCases vars bodies) =
      Set.difference (Set.unions (Prelude.map freeVarsCLM bodies))
        (Set.fromList (Prelude.map fst vars))
freeVarsCLM (CLMRESUME value) = freeVarsCLM value
freeVarsCLM (CLMHANDLE bdy handler) = Set.unions
  [ freeVarsCLM bdy
  , Set.unions (Prelude.map (freeVarsCLM . snd) (clmHandlerLets handler))
  , Set.unions (Prelude.map (freeVarsCLM . snd) (clmHandlerOperations handler))
  , maybe Set.empty (freeVarsCLM . snd) (clmHandlerReturn handler)
  , maybe Set.empty freeVarsCLM (clmHandlerFinally handler)
  ]
freeVarsCLM (CLMENSURE bdy finalizer) =
  Set.union (freeVarsCLM bdy) (freeVarsCLM finalizer)
freeVarsCLM (CLMLAM lam) = freeVarsLam lam
  where
    freeVarsLam (CLMLam vars body) =
        Set.difference (freeVarsCLM body) (Set.fromList (Prelude.map fst vars))
    freeVarsLam (CLMLamCases vars bodies) =
        Set.difference (Set.unions (Prelude.map freeVarsCLM bodies)) (Set.fromList (Prelude.map fst vars))

-- | Count the number of AST nodes in a CLM expression
clmSize :: CLMExpr -> Int
clmSize (CLMID _)     = 1
clmSize (CLMLIT _)    = 1
clmSize CLMEMPTY       = 1
clmSize CLMPRIMCALL    = 1
clmSize (CLMU _)       = 1
clmSize (CLMERR _ _)   = 1
clmSize (CLMREF _)     = 1
clmSize (CLMMUTARRAY _) = 1
clmSize (CLMMCALL obj _ args) = 1 + clmSize obj + sum (Prelude.map clmSize args)
clmSize (CLMSCALL obj _ args) = 1 + clmSize obj + sum (Prelude.map clmSize args)
clmSize (CLMNEW _ args)       = 1 + sum (Prelude.map clmSize args)
clmSize (CLMCON _ exs) = 1 + sum (Prelude.map clmSize exs)
clmSize (CLMTUPLE fields) = 1 + sum (Prelude.map (clmSize . snd) fields)
clmSize (CLMARRAY exs) = 1 + sum (Prelude.map clmSize exs)
clmSize (CLMVECTOR exs) = 1 + sum (Prelude.map clmSize exs)
clmSize (CLMAPP f exs) = 1 + clmSize f + sum (Prelude.map clmSize exs)
clmSize (CLMIAP f exs) = 1 + clmSize f + sum (Prelude.map clmSize exs)
clmSize (CLMPAP f exs) = 1 + clmSize f + sum (Prelude.map clmSize exs)
clmSize (CLMBIND _ ex) = 1 + clmSize ex
clmSize (CLMFieldAccess _ ex) = 1 + clmSize ex
clmSize (CLMPROG exs)  = 1 + sum (Prelude.map clmSize exs)
clmSize (CLMTYPED e1 e2) = 1 + clmSize e1 + clmSize e2
clmSize (CLMCASE checks body) = 1 + sum (Prelude.map checkSize checks) + clmSize body
  where checkSize (CLMCheckTag _ e) = 1 + clmSize e
        checkSize (CLMCheckLit _ e) = 1 + clmSize e
clmSize (CLMLAM (CLMLam vars body)) = 1 + clmSize body
clmSize (CLMLAM (CLMLamCases vars bodies)) = 1 + sum (Prelude.map clmSize bodies)
clmSize (CLMEFFECT _ args) = 1 + sum (Prelude.map clmSize args)
clmSize (CLMREQUEST _ args continuation) = 1 + sum (Prelude.map clmSize args)
  + case continuation of
      CLMLam _ body -> clmSize body
      CLMLamCases _ bodies -> sum (Prelude.map clmSize bodies)
clmSize (CLMRESUME value) = 1 + clmSize value
clmSize (CLMHANDLE body handler) = 1 + clmSize body
  + sum (Prelude.map (clmSize . snd) (clmHandlerLets handler))
  + sum (Prelude.map (clmSize . snd) (clmHandlerOperations handler))
  + maybe 0 (clmSize . snd) (clmHandlerReturn handler)
  + maybe 0 clmSize (clmHandlerFinally handler)
clmSize (CLMENSURE body finalizer) = 1 + clmSize body + clmSize finalizer

-- | Check if a CLM expression is pure (no IO/effects)
isPureCLM :: CLMExpr -> Bool
isPureCLM (CLMIAP _ _)  = False  -- may dispatch to IO
isPureCLM (CLMPROG _)   = False  -- sequential effects
isPureCLM (CLMERR _ _)  = False  -- errors
isPureCLM (CLMMCALL _ _ _) = False  -- dynamic dispatch (may have side effects)
isPureCLM (CLMSCALL _ _ _) = False  -- super dispatch (may have side effects)
isPureCLM (CLMNEW _ _)  = False  -- construction (may have side effects)
isPureCLM (CLMEFFECT _ _) = False
isPureCLM (CLMREQUEST _ _ _) = False
isPureCLM (CLMRESUME _) = False
isPureCLM (CLMHANDLE _ _) = False  -- effect handler (inherently effectful)
isPureCLM (CLMENSURE _ _) = False
isPureCLM (CLMAPP f exs) = isPureCLM f && Prelude.all isPureCLM exs
isPureCLM (CLMCON _ exs) = Prelude.all isPureCLM exs
isPureCLM (CLMTUPLE fields) = Prelude.all (isPureCLM . snd) fields
isPureCLM (CLMARRAY exs) = Prelude.all isPureCLM exs
isPureCLM (CLMVECTOR exs) = Prelude.all isPureCLM exs
isPureCLM (CLMCASE checks body) = isPureCLM body
isPureCLM (CLMLAM _)    = True  -- lambdas are values
isPureCLM (CLMLIT _)    = True
isPureCLM (CLMID _)     = True
isPureCLM CLMEMPTY       = True
isPureCLM (CLMU _)       = True
isPureCLM CLMPRIMCALL    = True
isPureCLM (CLMFieldAccess _ ex) = isPureCLM ex
isPureCLM (CLMTYPED e _) = isPureCLM e
isPureCLM (CLMBIND _ ex) = isPureCLM ex
isPureCLM (CLMPAP f exs) = isPureCLM f && Prelude.all isPureCLM exs
isPureCLM (CLMREF _)    = True   -- ref handle is a value
isPureCLM (CLMMUTARRAY _) = True -- mut array handle is a value

-- | Check if a CLM expression is a fully evaluated value
isValueCLM :: CLMExpr -> Bool
isValueCLM (CLMLIT _)    = True
isValueCLM (CLMCON _ exs) = Prelude.all isValueCLM exs
isValueCLM (CLMTUPLE fields) = Prelude.all (isValueCLM . snd) fields
isValueCLM (CLMLAM _)    = True
isValueCLM (CLMARRAY exs) = Prelude.all isValueCLM exs
isValueCLM (CLMVECTOR exs) = Prelude.all isValueCLM exs
isValueCLM CLMEMPTY       = True
isValueCLM (CLMREF _)     = True
isValueCLM (CLMMUTARRAY _) = True
isValueCLM _              = False

--------------------------------------------------------------------------------
-- Safe recursive descent (unlike traverseCLMExpr, returns atoms unchanged)
--------------------------------------------------------------------------------

-- | Descend into CLM children, applying f to each child.
-- Unlike traverseCLMExpr, this does NOT apply f to atomic nodes (CLMID, CLMLIT, etc.)
-- which avoids infinite recursion when f itself calls descendCLM.
descendCLM :: (CLMExpr -> CLMExpr) -> CLMExpr -> CLMExpr
descendCLM f (CLMLAM (CLMLam args ex)) = CLMLAM (CLMLam args (f ex))
descendCLM f (CLMLAM (CLMLamCases args exs)) = CLMLAM (CLMLamCases args (Prelude.map f exs))
descendCLM f (CLMBIND nm ex) = CLMBIND nm (f ex)
descendCLM f (CLMAPP ex exs) = CLMAPP (f ex) (Prelude.map f exs)
descendCLM f (CLMIAP ex exs) = CLMIAP (f ex) (Prelude.map f exs)
descendCLM f (CLMPAP ex exs) = CLMPAP (f ex) (Prelude.map f exs)
descendCLM f (CLMCON ct exs) = CLMCON ct (Prelude.map f exs)
descendCLM f (CLMTUPLE fields) = CLMTUPLE (Prelude.map (\(mn, ex) -> (mn, f ex)) fields)
descendCLM f (CLMFieldAccess ac ex) = CLMFieldAccess ac (f ex)
descendCLM f (CLMCASE cts ex) = CLMCASE (Prelude.map goCheck cts) (f ex)
  where goCheck (CLMCheckTag ct e) = CLMCheckTag ct (f e)
        goCheck (CLMCheckLit lit e) = CLMCheckLit lit (f e)
descendCLM f (CLMPROG exs) = CLMPROG (Prelude.map f exs)
descendCLM f (CLMTYPED e1 e2) = CLMTYPED (f e1) (f e2)
descendCLM f (CLMARRAY exs) = CLMARRAY (Prelude.map f exs)
descendCLM f (CLMVECTOR exs) = CLMVECTOR (Prelude.map f exs)
descendCLM f (CLMMCALL obj meth args) = CLMMCALL (f obj) meth (Prelude.map f args)
descendCLM f (CLMSCALL obj meth args) = CLMSCALL (f obj) meth (Prelude.map f args)
descendCLM f (CLMNEW nm args) = CLMNEW nm (Prelude.map f args)
descendCLM f (CLMEFFECT request args) = CLMEFFECT request (Prelude.map f args)
descendCLM f (CLMREQUEST request args continuation) = CLMREQUEST request
  (Prelude.map f args) (mapCLMLam f continuation)
descendCLM f (CLMRESUME value) = CLMRESUME (f value)
descendCLM f (CLMHANDLE bdy handler) = CLMHANDLE (f bdy) (mapHandler f handler)
descendCLM f (CLMENSURE bdy finalizer) = CLMENSURE (f bdy) (f finalizer)
-- Atomic nodes: return unchanged
descendCLM _ e = e

mapCLMLam :: (CLMExpr -> CLMExpr) -> CLMLam -> CLMLam
mapCLMLam f (CLMLam variables body) = CLMLam variables (f body)
mapCLMLam f (CLMLamCases variables bodies) =
  CLMLamCases variables (Prelude.map f bodies)

mapHandler :: (CLMExpr -> CLMExpr) -> CLMHandler -> CLMHandler
mapHandler f handler = handler
  { clmHandlerLets = [(name, f value) | (name, value) <- clmHandlerLets handler]
  , clmHandlerOperations = [(operation, f value) |
      (operation, value) <- clmHandlerOperations handler]
  , clmHandlerReturn = fmap (\(name, value) -> (name, f value))
      (clmHandlerReturn handler)
  , clmHandlerFinally = fmap f (clmHandlerFinally handler)
  }

--------------------------------------------------------------------------------
-- Pass 1: Eta Reduction
--------------------------------------------------------------------------------

etaReducePass :: CLMOptPass
etaReducePass = CLMOptPass
    { passName  = "eta-reduce"
    , passDescr = "Simplify \\x -> f(x) to f when x is not free in f"
    , passRun   = \_ -> etaReduce
    }

-- | Eta-reduce: \x -> f(x) => f, \x,y -> f(x,y) => f
-- Only when params appear exactly in order as the application args
-- and none are free in the function position.
etaReduce :: CLMExpr -> CLMExpr
etaReduce = go
  where
    go expr = case expr of
        -- Lambda wrapping a simple application
        CLMLAM (CLMLam vars body) | not (Prelude.null vars) ->
            case body of
                CLMAPP (CLMID f) args -> tryEta vars f args (CLMID f)
                -- Never eta-reduce CLMIAP: implicit-param dispatch needs all args present
                -- Recurse into body if no eta opportunity at this level
                _ -> CLMLAM (CLMLam vars (go body))
        -- Recurse into composite subexpressions (NOT using traverseCLMExpr to avoid infinite loop)
        _ -> descendCLM go expr

    tryEta vars f args origFn
        | Prelude.length vars == Prelude.length args
        , argsMatchParams vars args
        , not (Set.member f (Set.fromList (Prelude.map fst vars)))
        = origFn
        | otherwise = CLMLAM (CLMLam vars (go (CLMAPP origFn args)))

    argsMatchParams [] [] = True
    argsMatchParams ((nm,_):vs) (CLMID arg:as) = nm == arg && argsMatchParams vs as
    argsMatchParams _ _ = False

--------------------------------------------------------------------------------
-- Pass 2: Constant Folding
--------------------------------------------------------------------------------

constantFoldPass :: CLMOptPass
constantFoldPass = CLMOptPass
    { passName  = "constant-fold"
    , passDescr = "Evaluate intrinsic functions on literal arguments at compile time"
    , passRun   = \_ -> constantFold
    }

-- | Fold intrinsic calls on literals: (+)(3, 4) => 7
constantFold :: CLMExpr -> CLMExpr
constantFold = go
  where
    go expr = case expr of
        -- Don't fold inside type-directed dispatch annotations;
        -- the inner CLMIAP must survive to runtime for dispatch
        CLMTYPED inner hint -> CLMTYPED inner hint
        -- Binary intrinsic on two literals (CLMIAP dispatch)
        CLMIAP (CLMID funcNm) [CLMLIT a, CLMLIT b] ->
            tryFoldBinary funcNm a b (CLMIAP (CLMID funcNm) [CLMLIT a, CLMLIT b])
        -- Unary intrinsic on one literal (CLMIAP dispatch)
        CLMIAP (CLMID funcNm) [CLMLIT a] ->
            tryFoldUnary funcNm a (CLMIAP (CLMID funcNm) [CLMLIT a])
        -- Binary intrinsic on two literals (CLMAPP direct call)
        CLMAPP (CLMID funcNm) [CLMLIT a, CLMLIT b] ->
            tryFoldBinary funcNm a b (CLMAPP (CLMID funcNm) [CLMLIT a, CLMLIT b])
        -- Unary intrinsic on one literal (CLMAPP direct call)
        CLMAPP (CLMID funcNm) [CLMLIT a] ->
            tryFoldUnary funcNm a (CLMAPP (CLMID funcNm) [CLMLIT a])
        -- Recurse
        _ -> descendCLM go expr

    tryFoldBinary funcNm a b fallback =
        let typeName = literalTypeName a
        in case typeName of
            Just tn -> case lookupIntrinsic funcNm tn of
                Just intrFn -> case intrFn [CLMLIT a, CLMLIT b] of
                    Just result -> result
                    Nothing -> fallback
                Nothing -> fallback
            Nothing -> fallback

    tryFoldUnary funcNm a fallback =
        let typeName = literalTypeName a
        in case typeName of
            Just tn -> case lookupIntrinsic funcNm tn of
                Just intrFn -> case intrFn [CLMLIT a] of
                    Just result -> result
                    Nothing -> fallback
                Nothing -> fallback
            Nothing -> fallback

-- | Determine the type name for a literal (for intrinsic lookup)
literalTypeName :: Literal -> Maybe Name
literalTypeName (LInt _)     = Just "Int"
literalTypeName (LFloat _)   = Just "Float64"
literalTypeName (LString _)  = Just "String"
literalTypeName (LChar _)    = Just "Char"
literalTypeName (LInt8 _)    = Just "Int8"
literalTypeName (LInt16 _)   = Just "Int16"
literalTypeName (LInt32 _)   = Just "Int32"
literalTypeName (LInt64 _)   = Just "Int64"
literalTypeName (LWord8 _)   = Just "Word8"
literalTypeName (LWord16 _)  = Just "Word16"
literalTypeName (LWord32 _)  = Just "Word32"
literalTypeName (LWord64 _)  = Just "Word64"
literalTypeName (LFloat32 _) = Just "Float32"
literalTypeName _            = Nothing

--------------------------------------------------------------------------------
-- Pass 3: Known-Constructor Optimization
--------------------------------------------------------------------------------

knownConstructorPass :: CLMOptPass
knownConstructorPass = CLMOptPass
    { passName  = "known-constructor"
    , passDescr = "Resolve pattern matches on known constructors/literals at compile time"
    , passRun   = \_ -> knownConstructor
    }

-- | When CLMCASE checks a known CLMCON/CLMLIT scrutinee, resolve statically
knownConstructor :: CLMExpr -> CLMExpr
knownConstructor = go
  where
    go expr = case expr of
        -- Single case with all-known checks
        CLMCASE checks body
            | Prelude.null checks -> CLMCASE [] (go body)  -- always-match: preserve wrapper for CLMLamCases invariant
            | allChecksKnown checks ->
                if evalPatternChecks checks
                    then go body  -- match succeeded, continue optimizing body
                    else CLMEMPTY -- match failed, dead code
            | otherwise -> CLMCASE checks (go body)
        -- CLMLamCases: resolve known branches
        CLMLAM (CLMLamCases vars bodies) ->
            let bodies' = Prelude.map go bodies
            in CLMLAM (CLMLamCases vars bodies')
        -- Recurse
        _ -> descendCLM go expr

    -- Check if all scrutinees in pattern checks are known values
    allChecksKnown [] = True
    allChecksKnown (CLMCheckTag _ e : cs) = isKnownScrutinee e && allChecksKnown cs
    allChecksKnown (CLMCheckLit _ e : cs) = isKnownScrutinee e && allChecksKnown cs

    isKnownScrutinee (CLMCON _ _) = True
    isKnownScrutinee (CLMTUPLE _) = True
    isKnownScrutinee (CLMLIT _) = True
    -- Field access on known constructor
    isKnownScrutinee (CLMFieldAccess (_, n) (CLMCON _ tuple)) = n >= 0 && n < Prelude.length tuple
    isKnownScrutinee (CLMFieldAccess (_, n) (CLMTUPLE fields)) = n >= 0 && n < Prelude.length fields
    isKnownScrutinee _ = False

--------------------------------------------------------------------------------
-- Pass 4: Dead Code Elimination
--------------------------------------------------------------------------------

deadCodeElimPass :: CLMOptPass
deadCodeElimPass = CLMOptPass
    { passName  = "dead-code-elim"
    , passDescr = "Remove unreachable case branches and simplify single-branch functions"
    , passRun   = \_ -> deadCodeElim
    }

-- | Remove dead case branches and simplify CLMLamCases with single remaining case
deadCodeElim :: CLMExpr -> CLMExpr
deadCodeElim = go
  where
    go expr = case expr of
        -- CLMLamCases: filter out dead branches
        CLMLAM (CLMLamCases vars bodies) ->
            let bodies' = Prelude.filter (not . isDeadCase) (Prelude.map go bodies)
            in case bodies' of
                []  -> CLMERR "All cases eliminated (dead code)" SourceInteractive
                [b] -> CLMLAM (CLMLam vars b)  -- single case: simplify to CLMLam
                bs  -> CLMLAM (CLMLamCases vars bs)
        -- Remove CLMEMPTY from case results (generated by known-constructor)
        _ -> descendCLM go expr

    -- CLMEMPTY is the internal marker emitted for a statically failed pattern.
    -- CLMERR is observable failure and must never be discarded as dead code.
    isDeadCase CLMEMPTY     = True
    isDeadCase _            = False

--------------------------------------------------------------------------------
-- Pass 5: Small Function Inlining
--------------------------------------------------------------------------------

inlineSmallPass :: CLMOptPass
inlineSmallPass = CLMOptPass
    { passName  = "inline-small"
    , passDescr = "Inline small non-recursive functions at call sites"
    , passRun   = inlineSmall
    }

-- | Inline small non-recursive CLMLam functions at CLMAPP call sites.
-- Only inlines direct calls (CLMAPP), never implicit-param dispatch (CLMIAP).
-- The cost model ignores checked type wrappers because they erase before
-- execution. Local binders are freshened before beta reduction, so inlining
-- remains capture-safe even when the caller and callee use the same names.
inlineSmall :: Map.HashMap Name CLMLam -> CLMExpr -> CLMExpr
inlineSmall lamMap = go Set.empty
  where
    recursiveFunctions = Set.fromList
      [ name
      | name <- Map.keys lamMap
      , reaches name Set.empty (Set.toList (directCallees name))
      ]
    directCallees name = maybe Set.empty callsInLambda (Map.lookup name lamMap)
    reaches sought visited pending = case pending of
      [] -> False
      current:rest
        | current == sought -> True
        | Set.member current visited -> reaches sought visited rest
        | otherwise -> reaches sought (Set.insert current visited)
            (Set.toList (directCallees current) ++ rest)

    go active expr = case expr of
        CLMAPP (CLMID f) args ->
            let optimizedArgs = Prelude.map (go active) args
            in case Map.lookup f lamMap of
                Just lam@(CLMLam vars body)
                    | Prelude.length vars == Prelude.length optimizedArgs
                    , runtimeInlineCost body <= 32
                    , not (Set.member f recursiveFunctions)
                    , not (Set.member f active)
                    , Prelude.all isSafeInlineArgument optimizedArgs
                    -> go (Set.insert f active)
                        (applyCLMLam (freshenNestedBinders lam) optimizedArgs)
                _ -> CLMAPP (CLMID f) optimizedArgs
        _ -> descendCLM (go active) expr

    -- Native CLM is strict.  Substituting an arbitrary expression could
    -- duplicate or erase effects that a call would evaluate exactly once.
    -- Variables and scalar constants, including their checked wrappers, are
    -- already evaluated, so substitution preserves call-by-value ordering.
    isSafeInlineArgument argument = case argument of
      CLMID _ -> True
      CLMLIT _ -> True
      CLMEMPTY -> True
      CLMU _ -> True
      CLMTYPED value _ -> isSafeInlineArgument value
      _ -> False

-- | Estimate emitted runtime work. Checked types are compile-time metadata;
-- counting their often-large trees made tiny helpers look too expensive to
-- inline and hid ownership opportunities from the native provider.
runtimeInlineCost :: CLMExpr -> Int
runtimeInlineCost expression = case expression of
  CLMTYPED value _ -> runtimeInlineCost value
  CLMLAM (CLMLam _ body) -> runtimeInlineCost body
  CLMLAM (CLMLamCases _ bodies) -> sum (Prelude.map runtimeInlineCost bodies)
  CLMBIND _ value -> 1 + runtimeInlineCost value
  CLMAPP callee arguments -> children (callee:arguments)
  CLMIAP callee arguments -> children (callee:arguments)
  CLMPAP callee arguments -> children (callee:arguments)
  CLMCON _ fields -> children fields
  CLMTUPLE fields -> children (Prelude.map snd fields)
  CLMFieldAccess _ value -> 1 + runtimeInlineCost value
  CLMCASE checks body -> 1 + sum (Prelude.map checkCost checks)
    + runtimeInlineCost body
  CLMPROG values -> children values
  CLMARRAY values -> children values
  CLMVECTOR values -> children values
  CLMMCALL receiver _ arguments -> children (receiver:arguments)
  CLMSCALL receiver _ arguments -> children (receiver:arguments)
  CLMNEW _ arguments -> children arguments
  CLMEFFECT _ arguments -> children arguments
  CLMREQUEST _ arguments continuation -> children arguments
    + lambdaCost continuation
  CLMRESUME value -> 1 + runtimeInlineCost value
  CLMHANDLE body handler -> 1 + runtimeInlineCost body
    + sum (Prelude.map (runtimeInlineCost . snd) (clmHandlerLets handler))
    + sum (Prelude.map (runtimeInlineCost . snd)
        (clmHandlerOperations handler))
    + maybe 0 (runtimeInlineCost . snd) (clmHandlerReturn handler)
    + maybe 0 runtimeInlineCost (clmHandlerFinally handler)
  CLMENSURE body finalizer -> children [body, finalizer]
  _ -> 1
  where
    children values = 1 + sum (Prelude.map runtimeInlineCost values)
    checkCost (CLMCheckTag _ value) = 1 + runtimeInlineCost value
    checkCost (CLMCheckLit _ value) = 1 + runtimeInlineCost value
    lambdaCost (CLMLam _ body) = runtimeInlineCost body
    lambdaCost (CLMLamCases _ bodies) =
      sum (Prelude.map runtimeInlineCost bodies)

callsInLambda :: CLMLam -> Set.Set Name
callsInLambda (CLMLam _ body) = callsInExpr body
callsInLambda (CLMLamCases _ bodies) =
  Set.unions (Prelude.map callsInExpr bodies)

callsInExpr :: CLMExpr -> Set.Set Name
callsInExpr expression = case expression of
  CLMAPP (CLMID name) arguments -> Set.insert name
    (Set.unions (Prelude.map callsInExpr arguments))
  CLMAPP callee arguments -> descend (callee:arguments)
  CLMIAP callee arguments -> descend (callee:arguments)
  CLMPAP callee arguments -> descend (callee:arguments)
  CLMLAM lambda -> callsInLambda lambda
  CLMBIND _ value -> callsInExpr value
  CLMCON _ fields -> descend fields
  CLMTUPLE fields -> descend (Prelude.map snd fields)
  CLMFieldAccess _ value -> callsInExpr value
  CLMCASE checks body -> Set.unions
    (callsInExpr body : Prelude.map callsInCheck checks)
  CLMPROG values -> descend values
  CLMTYPED value _ -> callsInExpr value
  CLMARRAY values -> descend values
  CLMVECTOR values -> descend values
  CLMMCALL receiver _ arguments -> descend (receiver:arguments)
  CLMSCALL receiver _ arguments -> descend (receiver:arguments)
  CLMNEW _ arguments -> descend arguments
  CLMEFFECT _ arguments -> descend arguments
  CLMREQUEST _ arguments continuation -> Set.union
    (descend arguments) (callsInLambda continuation)
  CLMRESUME value -> callsInExpr value
  CLMHANDLE body handler -> Set.unions
    [ callsInExpr body
    , descend (Prelude.map snd (clmHandlerLets handler))
    , descend (Prelude.map snd (clmHandlerOperations handler))
    , maybe Set.empty (callsInExpr . snd) (clmHandlerReturn handler)
    , maybe Set.empty callsInExpr (clmHandlerFinally handler)
    ]
  CLMENSURE body finalizer -> descend [body, finalizer]
  _ -> Set.empty
  where
    descend = Set.unions . Prelude.map callsInExpr
    callsInCheck (CLMCheckTag _ value) = callsInExpr value
    callsInCheck (CLMCheckLit _ value) = callsInExpr value

-- | Give every binder inside an inlined body a compiler-private identity.
-- Top-level parameters are substituted immediately and therefore stay put.
freshenNestedBinders :: CLMLam -> CLMLam
freshenNestedBinders (CLMLam variables body) = CLMLam variables
  (MState.evalState (freshenExpr Map.empty body) (0 :: Int))
freshenNestedBinders (CLMLamCases variables bodies) = CLMLamCases variables
  (MState.evalState (mapM (freshenExpr Map.empty) bodies) (0 :: Int))

freshenExpr :: Map.HashMap Name Name -> CLMExpr
            -> MState.State Int CLMExpr
freshenExpr environment expression = case expression of
  CLMID name -> pure (CLMID (Map.lookupDefault name name environment))
  CLMLAM lambda -> CLMLAM <$> freshenLambda environment lambda
  CLMBIND name value -> CLMBIND name <$> freshenExpr environment value
  CLMAPP callee arguments -> CLMAPP <$> freshenExpr environment callee
    <*> mapM (freshenExpr environment) arguments
  CLMIAP callee arguments -> CLMIAP <$> freshenExpr environment callee
    <*> mapM (freshenExpr environment) arguments
  CLMPAP callee arguments -> CLMPAP <$> freshenExpr environment callee
    <*> mapM (freshenExpr environment) arguments
  CLMCON tag fields -> CLMCON tag <$> mapM (freshenExpr environment) fields
  CLMTUPLE fields -> CLMTUPLE <$> mapM
    (\(name, value) -> (,) name <$> freshenExpr environment value) fields
  CLMFieldAccess field value ->
    CLMFieldAccess field <$> freshenExpr environment value
  CLMCASE checks body -> CLMCASE <$> mapM freshenCheck checks
    <*> freshenExpr environment body
  CLMPROG values -> CLMPROG <$> freshenProgram environment values
  CLMTYPED value valueType -> CLMTYPED <$> freshenExpr environment value
    <*> freshenExpr environment valueType
  CLMARRAY values -> CLMARRAY <$> mapM (freshenExpr environment) values
  CLMVECTOR values -> CLMVECTOR <$> mapM (freshenExpr environment) values
  CLMMCALL receiver method arguments ->
    CLMMCALL <$> freshenExpr environment receiver <*> pure method
      <*> mapM (freshenExpr environment) arguments
  CLMSCALL receiver method arguments ->
    CLMSCALL <$> freshenExpr environment receiver <*> pure method
      <*> mapM (freshenExpr environment) arguments
  CLMNEW name arguments ->
    CLMNEW name <$> mapM (freshenExpr environment) arguments
  CLMEFFECT request arguments ->
    CLMEFFECT request <$> mapM (freshenExpr environment) arguments
  CLMREQUEST request arguments continuation ->
    CLMREQUEST request <$> mapM (freshenExpr environment) arguments
      <*> freshenLambda environment continuation
  CLMRESUME value -> CLMRESUME <$> freshenExpr environment value
  CLMHANDLE body handler -> CLMHANDLE <$> freshenExpr environment body
    <*> freshenHandler environment handler
  CLMENSURE body finalizer -> CLMENSURE <$> freshenExpr environment body
    <*> freshenExpr environment finalizer
  other -> pure other
  where
    freshenCheck (CLMCheckTag tag value) =
      CLMCheckTag tag <$> freshenExpr environment value
    freshenCheck (CLMCheckLit literal value) =
      CLMCheckLit literal <$> freshenExpr environment value

freshenLambda :: Map.HashMap Name Name -> CLMLam
              -> MState.State Int CLMLam
freshenLambda environment (CLMLam variables body) = do
  (variables', environment') <- freshenVariables environment variables
  CLMLam variables' <$> freshenExpr environment' body
freshenLambda environment (CLMLamCases variables bodies) = do
  (variables', environment') <- freshenVariables environment variables
  CLMLamCases variables' <$> mapM (freshenExpr environment') bodies

freshenVariables
  :: Map.HashMap Name Name
  -> [CLMVar]
  -> MState.State Int ([CLMVar], Map.HashMap Name Name)
freshenVariables environment [] = pure ([], environment)
freshenVariables environment ((name, valueType):rest) = do
  valueType' <- freshenExpr environment valueType
  name' <- freshBinder name
  (rest', environment') <- freshenVariables
    (Map.insert name name' environment) rest
  pure ((name', valueType'):rest', environment')

freshenProgram :: Map.HashMap Name Name -> [CLMExpr]
               -> MState.State Int [CLMExpr]
freshenProgram _ [] = pure []
freshenProgram environment (CLMBIND name value:rest) = do
  value' <- freshenExpr environment value
  name' <- freshBinder name
  rest' <- freshenProgram (Map.insert name name' environment) rest
  pure (CLMBIND name' value':rest')
freshenProgram environment (value:rest) = (:) <$> freshenExpr environment value
  <*> freshenProgram environment rest

freshenHandler :: Map.HashMap Name Name -> CLMHandler
               -> MState.State Int CLMHandler
freshenHandler environment handler = do
  lets' <- mapM (\(name, value) ->
    (,) name <$> freshenExpr environment value) (clmHandlerLets handler)
  operations' <- mapM (\(operation, value) ->
    (,) operation <$> freshenExpr environment value)
    (clmHandlerOperations handler)
  return' <- case clmHandlerReturn handler of
    Nothing -> pure Nothing
    Just (name, value) -> do
      name' <- freshBinder name
      value' <- freshenExpr (Map.insert name name' environment) value
      pure (Just (name', value'))
  finally' <- mapM (freshenExpr environment) (clmHandlerFinally handler)
  pure handler
    { clmHandlerLets = lets'
    , clmHandlerOperations = operations'
    , clmHandlerReturn = return'
    , clmHandlerFinally = finally'
    }

freshBinder :: Name -> MState.State Int Name
freshBinder name = do
  unique <- MState.get
  MState.put (unique + 1)
  pure ("#$inline$" ++ show unique ++ "$" ++ name)
