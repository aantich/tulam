{-# LANGUAGE OverloadedStrings, NamedFieldPuns, TypeSynonymInstances, FlexibleInstances, DeriveGeneric #-}

-- This is our PRIMARY CORE LANGUAGE, "Core List Machine",
-- where we use n-lists for tuples explicitly instead of lambda-applications.
-- NO TYPES, as they must be typechecked by this point fully.

module CLM
where

import Util.PrettyPrinting
import Logs
import Surface
import EffectCore
import qualified Data.Char
import qualified Data.HashMap.Strict as Map
import qualified Data.Set as Set
import GHC.Generics (Generic)
import Data.Binary (Binary)

type CLMVar = (Name, CLMExpr) 

-- simple lambda:
-- lambda with cases:
-- Expr on the right side may ONLY be CLMCASE!!!
data CLMLam = CLMLam [CLMVar] CLMExpr | CLMLamCases [CLMVar] [CLMExpr]
    deriving (Show, Eq, Generic)
instance Binary CLMLam

type CLMConsTagCheck = (ConsTag, CLMExpr) -- legacy alias, kept for compatibility

data CLMPatternCheck = CLMCheckTag ConsTag CLMExpr | CLMCheckLit Literal CLMExpr
    deriving (Show, Eq, Generic)
instance Binary CLMPatternCheck

-- | Target-independent handler contract retained until effect lowering.
-- Backends never rediscover operation identity or lifecycle from source names.
data CLMHandler = CLMHandler
  { clmHandlerName :: Name
  , clmHandlerSlot :: EffectSlotId
  , clmHandlerEffect :: Expr
  , clmHandlerMode :: ResumptionMode
  , clmHandlerLets :: [(Name, CLMExpr)]
  , clmHandlerOperations :: [(EffectOperationId, CLMExpr)]
  , clmHandlerReturn :: Maybe (Name, CLMExpr)
  , clmHandlerFinally :: Maybe CLMExpr
  } deriving (Show, Eq, Generic)

instance Binary CLMHandler

data CLMExpr = 
    CLMEMPTY
  | CLMERR String SourceInfo
  | CLMID Name
  | CLMLAM CLMLam
  | CLMBIND Name CLMExpr
  | CLMAPP CLMExpr [CLMExpr] -- direct function application (no dispatch needed)
  | CLMPAP CLMExpr [CLMExpr] -- partial application (type-known, no dispatch)
  | CLMCON ConsTag [CLMExpr] -- saturated constructor application (value)
  | CLMTUPLE [(Maybe Name, CLMExpr)] -- canonical flat n-tuple value
  | CLMIAP CLMExpr [CLMExpr] -- implicit-param application: dispatches at runtime via
  -- type inference on args → intrinsic/instance lookup. Used for structure functions.
  | CLMFieldAccess (Name, Int) CLMExpr -- accessing a field of an expr by name or number
  | CLMCASE [CLMPatternCheck] CLMExpr -- list of pattern checks that must all fold to True bound to an expr
  | CLMPROG [CLMExpr] -- list of expressions, for now used for Action but needs to change
  | CLMTYPED CLMExpr CLMExpr -- in case we want to give a type to an expression
  | CLMPRIMCALL -- body of the function that is a primitive call
  | CLMLIT Literal
  | CLMU Level -- Universe hierarchy: CLMU (LConst 0) = Type, CLMU (LConst 1) = Kind, etc.
  | CLMARRAY [CLMExpr] -- array of CLM expressions
  | CLMVECTOR [CLMExpr] -- fixed-lane portable vector value
  | CLMREF Int -- opaque mutable reference handle (backed by IORef at runtime)
  | CLMMUTARRAY Int -- opaque mutable array handle (backed by IORef [CLMExpr] at runtime)
  -- Class system nodes
  | CLMMCALL CLMExpr Name [CLMExpr]  -- object.method(args) — dynamic dispatch
  | CLMSCALL CLMExpr Name [CLMExpr]  -- super.method(args) — parent dispatch
  | CLMNEW Name [CLMExpr]            -- ClassName.new(args) — construction
  | CLMEFFECT EffectRequest [CLMExpr]
    -- Checked operation request before continuation reification.
  | CLMREQUEST EffectRequest [CLMExpr] CLMLam
    -- Request plus its explicit one-argument delimited continuation.
  | CLMRESUME CLMExpr
    -- Handler-local resumption marker, eliminated by effect lowering.
  | CLMHANDLE CLMExpr CLMHandler
    -- Deep handler installation with target-independent operation identities.
  | CLMENSURE CLMExpr CLMExpr
    -- Run finalizer exactly once when the enclosed dynamic scope exits.
    deriving (Show, Eq, Generic)

instance Binary CLMExpr

-- helper function that goes inside all pattern checks and
-- checks if they all evaluate to true
evalPatternChecks :: [CLMPatternCheck] -> Bool
evalPatternChecks [] = True
evalPatternChecks (ct:cts) = if runPatternCheck ct then evalPatternChecks cts else False

runPatternCheck :: CLMPatternCheck -> Bool
runPatternCheck (CLMCheckTag ct (CLMTYPED value _)) =
    runPatternCheck (CLMCheckTag ct value)
runPatternCheck (CLMCheckLit lit (CLMTYPED value _)) =
    runPatternCheck (CLMCheckLit lit value)
runPatternCheck (CLMCheckTag (ConsTag _ i) (CLMCON (ConsTag _ i1) _)) = (i == i1)
runPatternCheck (CLMCheckTag (ConsTag expected _) (CLMNEW actual _)) =
    expected == actual
runPatternCheck (CLMCheckLit lit (CLMLIT lit2)) = (lit == lit2)
-- Handle field access in pattern checks: evaluate the access inline
runPatternCheck (CLMCheckTag ct (CLMFieldAccess ("", n) (CLMCON tag tuple)))
    | n >= 0 && n < length tuple = runPatternCheck (CLMCheckTag ct (tuple !! n))
runPatternCheck (CLMCheckLit lit (CLMFieldAccess ("", n) (CLMCON _ tuple)))
    | n >= 0 && n < length tuple = runPatternCheck (CLMCheckLit lit (tuple !! n))
runPatternCheck (CLMCheckTag ct (CLMFieldAccess (nm, n) (CLMCON tag tuple)))
    | n >= 0 && n < length tuple = runPatternCheck (CLMCheckTag ct (tuple !! n))
runPatternCheck (CLMCheckLit lit (CLMFieldAccess (nm, n) (CLMCON _ tuple)))
    | n >= 0 && n < length tuple = runPatternCheck (CLMCheckLit lit (tuple !! n))
runPatternCheck (CLMCheckTag ct (CLMFieldAccess (_, n) (CLMNEW _ fields)))
    | n >= 0 && n < length fields = runPatternCheck (CLMCheckTag ct (fields !! n))
runPatternCheck (CLMCheckLit lit (CLMFieldAccess (_, n) (CLMNEW _ fields)))
    | n >= 0 && n < length fields = runPatternCheck (CLMCheckLit lit (fields !! n))
runPatternCheck (CLMCheckTag ct (CLMFieldAccess (_, n) (CLMTUPLE fields)))
    | n >= 0 && n < length fields = runPatternCheck (CLMCheckTag ct (snd (fields !! n)))
runPatternCheck (CLMCheckLit lit (CLMFieldAccess (_, n) (CLMTUPLE fields)))
    | n >= 0 && n < length fields = runPatternCheck (CLMCheckLit lit (snd (fields !! n)))
runPatternCheck _ = False


resolveCase :: CLMExpr -> Maybe CLMExpr
resolveCase (CLMCASE cts ex) = if evalPatternChecks cts then Just ex else Nothing
resolveCase e = Nothing

-- this goes through all the cases in a function body and finds the first
-- one that evaluates fully
resolveCases :: CLMLam -> Either String CLMExpr
resolveCases lam@(CLMLamCases vars []) = Left $ "ERROR: No case resolved to an expression in " ++ ppr lam
resolveCases (CLMLamCases vars ((cs@(CLMCASE ctc ex)):cases) ) = 
    case resolveCase cs of
        Nothing -> resolveCases (CLMLamCases vars cases)
        Just e  -> Right e
resolveCases l = Left $ "ERROR: Unexpected expression among the cases in a function " ++ ppr l

-- this function applies a lambda to an array of arguments
-- full application returns body with substituted elements
-- partial application returns new function with new vars and partially substituted body
-- if there are more arguments than vars - return the body applied to the remaining vars
-- do we allow it???
applyCLMLam :: CLMLam -> [CLMExpr] -> CLMExpr
-- CLMLam: use simultaneous beta reduction (single tree walk for all params)
applyCLMLam (CLMLam vars body) args
    | nv == 0, na == 0 = body
    | nv > 0,  na == 0 = CLMLAM (CLMLam vars body)
    | nv == 0           = CLMAPP body args
    | nv == na          = simultBetaReduce (mkSubst vars args) body
    | nv > na           = -- partial application
        let (bound, free) = splitAt na vars
        in CLMLAM (CLMLam free (simultBetaReduce (mkSubst bound args) body))
    | otherwise         = -- over-application
        let (used, extra) = splitAt nv args
        in CLMAPP (simultBetaReduce (mkSubst vars used) body) extra
  where nv = length vars; na = length args
-- CLMLamCases: same approach but for case-based lambdas
applyCLMLam l@(CLMLamCases [] bodies) [] =
    case (resolveCases l) of
        Left err -> CLMERR err SourceInteractive
        Right ex -> ex
applyCLMLam (CLMLamCases vars bodies) args
    | nv > 0,  na == 0 = CLMLAM (CLMLamCases vars bodies)
    | nv == 0           = CLMAPP (CLMLAM (CLMLamCases [] bodies)) args
    | nv == na          = -- full application: substitute all at once
        let subst = mkSubst vars args
            bodies' = map (simultBetaReduce subst) bodies
        in case resolveCases (CLMLamCases [] bodies') of
            Left err -> CLMERR err SourceInteractive
            Right ex -> ex
    | nv > na           = -- partial: substitute what we can
        let (bound, free) = splitAt na vars
            subst = mkSubst bound args
        in CLMLAM (CLMLamCases free (map (simultBetaReduce subst) bodies))
    | otherwise         = -- over-application
        let (used, extra) = splitAt nv args
            subst = mkSubst vars used
            bodies' = map (simultBetaReduce subst) bodies
        in CLMAPP (CLMLAM (CLMLamCases [] bodies')) extra
  where nv = length vars; na = length args

-- Build substitution map from vars and args
mkSubst :: [CLMVar] -> [CLMExpr] -> Map.HashMap Name CLMExpr
mkSubst vars args = Map.fromList (zip (map fst vars) args)

-- | Free term names under CLM's lexical scoping rules. Lambda parameters are
-- an ordered telescope, 'CLMBIND' scopes over the remainder of a 'CLMPROG',
-- and handler-local lets scope over later lets and every handler clause.
freeVariablesCLM :: CLMExpr -> Set.Set Name
freeVariablesCLM = freeExpr
  where
    freeExpr expression = case expression of
      CLMID name -> Set.singleton name
      CLMLAM lambda -> freeLambda lambda
      CLMBIND _ value -> freeExpr value
      CLMAPP callee arguments -> unions (callee : arguments)
      CLMIAP callee arguments -> unions (callee : arguments)
      CLMPAP callee arguments -> unions (callee : arguments)
      CLMCON _ fields -> unions fields
      CLMTUPLE fields -> unions (map snd fields)
      CLMFieldAccess _ value -> freeExpr value
      CLMCASE checks value -> Set.union (unionsChecks checks) (freeExpr value)
      CLMPROG values -> freeProgram Set.empty values
      CLMTYPED value valueType -> unions [value, valueType]
      CLMARRAY values -> unions values
      CLMVECTOR values -> unions values
      CLMMCALL receiver _ arguments -> unions (receiver : arguments)
      CLMSCALL receiver _ arguments -> unions (receiver : arguments)
      CLMNEW _ arguments -> unions arguments
      CLMEFFECT _ arguments -> unions arguments
      CLMREQUEST _ arguments continuation ->
        Set.union (unions arguments) (freeLambda continuation)
      CLMRESUME value -> freeExpr value
      CLMHANDLE value handler -> Set.union (freeExpr value) (freeHandler handler)
      CLMENSURE value finalizer -> unions [value, finalizer]
      _ -> Set.empty

    freeLambda (CLMLam variables body) = freeTelescope variables [body]
    freeLambda (CLMLamCases variables bodies) = freeTelescope variables bodies

    freeTelescope variables bodies = go Set.empty variables
      where
        go bound [] = Set.difference (unions bodies) bound
        go bound ((name, valueType):rest) = Set.union
          (Set.difference (freeExpr valueType) bound)
          (go (Set.insert name bound) rest)

    freeProgram _ [] = Set.empty
    freeProgram bound (CLMBIND name value : rest) = Set.union
      (Set.difference (freeExpr value) bound)
      (freeProgram (Set.insert name bound) rest)
    freeProgram bound (value : rest) = Set.union
      (Set.difference (freeExpr value) bound)
      (freeProgram bound rest)

    freeHandler handler = goLets Set.empty (clmHandlerLets handler)
      where
        goLets bound [] = Set.unions
          [ Set.difference (unions (map snd (clmHandlerOperations handler))) bound
          , case clmHandlerReturn handler of
              Nothing -> Set.empty
              Just (name, value) -> Set.difference (freeExpr value)
                (Set.insert name bound)
          , maybe Set.empty
              (\value -> Set.difference (freeExpr value) bound)
              (clmHandlerFinally handler)
          ]
        goLets bound ((name, value):rest) = Set.union
          (Set.difference (freeExpr value) bound)
          (goLets (Set.insert name bound) rest)

    unions = Set.unions . map freeExpr
    unionsChecks = Set.unions . map freeCheck
    freeCheck (CLMCheckTag _ value) = freeExpr value
    freeCheck (CLMCheckLit _ value) = freeExpr value

-- | Every textual name in an expression, including binders. This is used only
-- to choose deterministic alpha-renaming names that cannot collide with the
-- source tree or a substitution range.
allNamesCLM :: CLMExpr -> Set.Set Name
allNamesCLM expression = case expression of
  CLMID name -> Set.singleton name
  CLMLAM lambda -> allNamesLambda lambda
  CLMBIND name value -> Set.insert name (allNamesCLM value)
  CLMAPP callee arguments -> names (callee : arguments)
  CLMIAP callee arguments -> names (callee : arguments)
  CLMPAP callee arguments -> names (callee : arguments)
  CLMCON _ fields -> names fields
  CLMTUPLE fields -> names (map snd fields)
  CLMFieldAccess _ value -> allNamesCLM value
  CLMCASE checks value -> Set.union (Set.unions (map allNamesCheck checks))
    (allNamesCLM value)
  CLMPROG values -> names values
  CLMTYPED value valueType -> names [value, valueType]
  CLMARRAY values -> names values
  CLMVECTOR values -> names values
  CLMMCALL receiver _ arguments -> names (receiver : arguments)
  CLMSCALL receiver _ arguments -> names (receiver : arguments)
  CLMNEW _ arguments -> names arguments
  CLMEFFECT _ arguments -> names arguments
  CLMREQUEST _ arguments continuation -> Set.union (names arguments)
    (allNamesLambda continuation)
  CLMRESUME value -> allNamesCLM value
  CLMHANDLE value handler -> Set.union (allNamesCLM value) (allNamesHandler handler)
  CLMENSURE value finalizer -> names [value, finalizer]
  _ -> Set.empty
  where
    names = Set.unions . map allNamesCLM
    allNamesCheck (CLMCheckTag _ value) = allNamesCLM value
    allNamesCheck (CLMCheckLit _ value) = allNamesCLM value

allNamesLambda :: CLMLam -> Set.Set Name
allNamesLambda (CLMLam variables body) = Set.unions
  (allNamesCLM body : [Set.insert name (allNamesCLM valueType)
                     | (name, valueType) <- variables])
allNamesLambda (CLMLamCases variables bodies) = Set.unions
  (map allNamesCLM bodies ++
    [Set.insert name (allNamesCLM valueType) | (name, valueType) <- variables])

allNamesHandler :: CLMHandler -> Set.Set Name
allNamesHandler handler = Set.unions
  [ Set.unions [Set.insert name (allNamesCLM value)
               | (name, value) <- clmHandlerLets handler]
  , Set.unions [allNamesCLM value
               | (_, value) <- clmHandlerOperations handler]
  , maybe Set.empty (\(name, value) -> Set.insert name (allNamesCLM value))
      (clmHandlerReturn handler)
  , maybe Set.empty allNamesCLM (clmHandlerFinally handler)
  ]

substitutionFreeNames :: Map.HashMap Name CLMExpr -> Set.Set Name
substitutionFreeNames = Set.unions . map freeVariablesCLM . Map.elems

freshSubstitutionName :: Name -> Set.Set Name -> Name
freshSubstitutionName original unavailable = head
  [ candidate
  | index <- [(0 :: Int)..]
  , let candidate = "#$subst$" ++ show index ++ "$" ++ original
  , not (Set.member candidate unavailable)
  ]

-- | Capture-avoiding simultaneous substitution over the complete CLM binding
-- grammar. Replacement expressions are inserted verbatim, so substitutions
-- are simultaneous rather than recursively composed.
simultBetaReduce :: Map.HashMap Name CLMExpr -> CLMExpr -> CLMExpr
simultBetaReduce subst expression
    | Map.null subst = expression
    | otherwise = go subst expression
  where
    go replacements (CLMID name) = case Map.lookup name replacements of
        Just val -> val
        Nothing  -> CLMID name
    go replacements (CLMLAM lambda) = CLMLAM (goLambda replacements lambda)
    go replacements (CLMBIND name value) = CLMBIND name (go replacements value)
    go replacements (CLMAPP callee arguments) =
      CLMAPP (go replacements callee) (map (go replacements) arguments)
    go replacements (CLMIAP callee arguments) =
      CLMIAP (go replacements callee) (map (go replacements) arguments)
    go replacements (CLMPAP callee arguments) =
      CLMPAP (go replacements callee) (map (go replacements) arguments)
    go replacements (CLMCON tag fields) = CLMCON tag (map (go replacements) fields)
    go replacements (CLMTUPLE fields) = CLMTUPLE
      [(label, go replacements value) | (label, value) <- fields]
    go replacements (CLMFieldAccess field value) =
      CLMFieldAccess field (go replacements value)
    go replacements (CLMCASE checks value) =
      CLMCASE (map (goCheck replacements) checks) (go replacements value)
    go replacements (CLMPROG values) = CLMPROG (goProgram replacements values)
    go replacements (CLMTYPED value valueType) =
      CLMTYPED (go replacements value) (go replacements valueType)
    go replacements (CLMARRAY values) = CLMARRAY (map (go replacements) values)
    go replacements (CLMVECTOR values) = CLMVECTOR (map (go replacements) values)
    go replacements (CLMMCALL receiver method arguments) =
      CLMMCALL (go replacements receiver) method (map (go replacements) arguments)
    go replacements (CLMSCALL receiver method arguments) =
      CLMSCALL (go replacements receiver) method (map (go replacements) arguments)
    go replacements (CLMNEW name arguments) =
      CLMNEW name (map (go replacements) arguments)
    go replacements (CLMEFFECT request arguments) =
      CLMEFFECT request (map (go replacements) arguments)
    go replacements (CLMREQUEST request arguments continuation) = CLMREQUEST request
      (map (go replacements) arguments) (goLambda replacements continuation)
    go replacements (CLMRESUME value) = CLMRESUME (go replacements value)
    go replacements (CLMHANDLE body handler) =
      CLMHANDLE (go replacements body) (goHandler replacements handler)
    go replacements (CLMENSURE body finalizer) =
      CLMENSURE (go replacements body) (go replacements finalizer)
    go _ value = value

    goCheck replacements (CLMCheckTag tag value) =
      CLMCheckTag tag (go replacements value)
    goCheck replacements (CLMCheckLit literal value) =
      CLMCheckLit literal (go replacements value)

    goLambda replacements (CLMLam variables body) =
      let (variables', bodies') = goTelescope replacements variables [body]
          body' = case bodies' of
            [onlyBody] -> onlyBody
            _ -> body
      in CLMLam variables' body'
    goLambda replacements (CLMLamCases variables bodies) =
      let (variables', bodies') = goTelescope replacements variables bodies
      in CLMLamCases variables' bodies'

    goTelescope replacements [] bodies =
      ([], map (go replacements) bodies)
    goTelescope replacements ((binder, valueType):rest) bodies =
      let valueType' = go replacements valueType
          rangeNames = substitutionFreeNames replacements
          scope = CLMLAM (CLMLamCases rest bodies)
          unavailable = Set.unions
            [ allNamesCLM scope
            , rangeNames
            , Set.fromList (Map.keys replacements)
            ]
          (binder', rest', bodies') =
            if Set.member binder rangeNames
              then let fresh = freshSubstitutionName binder unavailable
                       renamed = simultBetaReduce
                         (Map.singleton binder (CLMID fresh)) scope
                   in case renamed of
                        CLMLAM (CLMLamCases renamedRest renamedBodies) ->
                          (fresh, renamedRest, renamedBodies)
                        _ -> (fresh, rest, bodies)
              else (binder, rest, bodies)
          replacements' = Map.delete binder replacements
          (rest'', bodies'') = goTelescope replacements' rest' bodies'
      in ((binder', valueType') : rest'', bodies'')

    goProgram _ [] = []
    goProgram replacements (CLMBIND binder value : rest) =
      let value' = go replacements value
          rangeNames = substitutionFreeNames replacements
          scope = CLMPROG rest
          unavailable = Set.unions
            [ allNamesCLM scope
            , rangeNames
            , Set.fromList (Map.keys replacements)
            ]
          (binder', rest') =
            if Set.member binder rangeNames
              then let fresh = freshSubstitutionName binder unavailable
                   in case simultBetaReduce
                        (Map.singleton binder (CLMID fresh)) scope of
                        CLMPROG renamedRest -> (fresh, renamedRest)
                        _ -> (fresh, rest)
              else (binder, rest)
      in CLMBIND binder' value' : goProgram (Map.delete binder replacements) rest'
    goProgram replacements (value : rest) =
      go replacements value : goProgram replacements rest

    goHandler replacements handler = goLets replacements
      (clmHandlerLets handler) handler

    goLets replacements [] handler = handler
      { clmHandlerLets = []
      , clmHandlerOperations =
          [(operation, go replacements value)
          | (operation, value) <- clmHandlerOperations handler]
      , clmHandlerReturn = goReturn replacements <$> clmHandlerReturn handler
      , clmHandlerFinally = go replacements <$> clmHandlerFinally handler
      }
    goLets replacements ((binder, value):rest) handler =
      let value' = go replacements value
          rangeNames = substitutionFreeNames replacements
          tailHandler = handler { clmHandlerLets = rest }
          unavailable = Set.unions
            [ allNamesHandler tailHandler
            , rangeNames
            , Set.fromList (Map.keys replacements)
            ]
          (binder', renamedTail) =
            if Set.member binder rangeNames
              then let fresh = freshSubstitutionName binder unavailable
                   in (fresh, goHandler
                        (Map.singleton binder (CLMID fresh)) tailHandler)
              else (binder, tailHandler)
          processedTail = goHandler (Map.delete binder replacements) renamedTail
      in processedTail
          { clmHandlerLets = (binder', value') : clmHandlerLets processedTail }

    goReturn replacements (binder, value) =
      let rangeNames = substitutionFreeNames replacements
          unavailable = Set.unions
            [ allNamesCLM value
            , rangeNames
            , Set.fromList (Map.keys replacements)
            ]
          (binder', value') =
            if Set.member binder rangeNames
              then let fresh = freshSubstitutionName binder unavailable
                   in (fresh, simultBetaReduce
                        (Map.singleton binder (CLMID fresh)) value)
              else (binder, value)
      in (binder', go (Map.delete binder replacements) value')

-- f(x) = expr, x = val, substituting all x appearances in expr for val
betaReduceCLM :: CLMVar -> CLMExpr -> CLMExpr
betaReduceCLM (name, value) = simultBetaReduce (Map.singleton name value)

-- (map f (map (traverseCLMExpr f) exs) )
-- (f $ traverseCLMExpr f ex)
-- we DO NOT traverse left parts of lambda arguments
traverseCLMExpr :: (CLMExpr -> CLMExpr) -> CLMExpr -> CLMExpr
traverseCLMExpr f (CLMLAM (CLMLam args ex)) = (CLMLAM (CLMLam args (f $ traverseCLMExpr f ex)))
traverseCLMExpr f (CLMLAM (CLMLamCases arg exs)) = CLMLAM (CLMLamCases arg (map f (map (traverseCLMExpr f) exs) ))
traverseCLMExpr f (CLMBIND nm ex) = CLMBIND nm (f $ traverseCLMExpr f ex)
traverseCLMExpr f (CLMAPP ex exs) = CLMAPP (f $ traverseCLMExpr f ex) (map f (map (traverseCLMExpr f) exs) )
traverseCLMExpr f (CLMIAP ex exs) = CLMIAP (f $ traverseCLMExpr f ex) (map f (map (traverseCLMExpr f) exs) )
traverseCLMExpr f (CLMPAP ex exs) = CLMPAP (f $ traverseCLMExpr f ex) (map f (map (traverseCLMExpr f) exs) )
traverseCLMExpr f (CLMCON ct exs) = CLMCON ct (map f (map (traverseCLMExpr f) exs) )
traverseCLMExpr f (CLMTUPLE fields) = CLMTUPLE (map (\(mn, ex) -> (mn, f $ traverseCLMExpr f ex)) fields)
traverseCLMExpr f (CLMFieldAccess ac ex) = CLMFieldAccess ac (f $ traverseCLMExpr f ex)
traverseCLMExpr f (CLMCASE cts ex) = CLMCASE (map traverseCheck cts) (f $ traverseCLMExpr f ex)
  where traverseCheck (CLMCheckTag ct e) = CLMCheckTag ct (f $ traverseCLMExpr f e)
        traverseCheck (CLMCheckLit lit e) = CLMCheckLit lit (f $ traverseCLMExpr f e)
traverseCLMExpr f (CLMPROG exs) = CLMPROG (map f (map (traverseCLMExpr f) exs) )
traverseCLMExpr f (CLMTYPED ex1 ex2) = CLMTYPED (f $ traverseCLMExpr f ex1) (f $ traverseCLMExpr f ex2)
traverseCLMExpr f (CLMARRAY exs) = CLMARRAY (map f (map (traverseCLMExpr f) exs))
traverseCLMExpr f (CLMVECTOR exs) = CLMVECTOR (map f (map (traverseCLMExpr f) exs))
traverseCLMExpr f (CLMMCALL obj meth args) = CLMMCALL (f $ traverseCLMExpr f obj) meth (map f (map (traverseCLMExpr f) args))
traverseCLMExpr f (CLMSCALL obj meth args) = CLMSCALL (f $ traverseCLMExpr f obj) meth (map f (map (traverseCLMExpr f) args))
traverseCLMExpr f (CLMNEW nm args) = CLMNEW nm (map f (map (traverseCLMExpr f) args))
traverseCLMExpr f (CLMEFFECT request args) = CLMEFFECT request
  (map (f . traverseCLMExpr f) args)
traverseCLMExpr f (CLMREQUEST request args continuation) = CLMREQUEST request
  (map (f . traverseCLMExpr f) args) (traverseLam continuation)
  where
    traverseLam (CLMLam vars body) = CLMLam vars (f $ traverseCLMExpr f body)
    traverseLam (CLMLamCases vars bodies) = CLMLamCases vars
      (map (f . traverseCLMExpr f) bodies)
traverseCLMExpr f (CLMRESUME value) = CLMRESUME (f $ traverseCLMExpr f value)
traverseCLMExpr f (CLMHANDLE bdy handler) = CLMHANDLE
  (f $ traverseCLMExpr f bdy) (traverseHandler handler)
  where
    apply value = f $ traverseCLMExpr f value
    traverseHandler current = current
      { clmHandlerLets = map (\(n, value) -> (n, apply value)) (clmHandlerLets current)
      , clmHandlerOperations = map (\(operation, value) -> (operation, apply value))
          (clmHandlerOperations current)
      , clmHandlerReturn = fmap (\(n, value) -> (n, apply value))
          (clmHandlerReturn current)
      , clmHandlerFinally = fmap apply (clmHandlerFinally current)
      }
traverseCLMExpr f (CLMENSURE bdy finalizer) = CLMENSURE
  (f $ traverseCLMExpr f bdy) (f $ traverseCLMExpr f finalizer)
traverseCLMExpr f e = f e

-- | T1.4: count all CLMIAP nodes in an expression. Non-zero count after
-- monomorphization + CLM opt means instance dispatch wasn't fully resolved —
-- a soundness issue for LLVM native (which has no runtime dispatch).
countCLMIAP :: CLMExpr -> Int
countCLMIAP = go
  where
    go (CLMIAP f args) = 1 + go f + sum (map go args)
    go (CLMLAM (CLMLam _ b)) = go b
    go (CLMLAM (CLMLamCases _ bs)) = sum (map go bs)
    go (CLMBIND _ e) = go e
    go (CLMAPP f xs) = go f + sum (map go xs)
    go (CLMPAP f xs) = go f + sum (map go xs)
    go (CLMCON _ xs) = sum (map go xs)
    go (CLMTUPLE fields) = sum (map (go . snd) fields)
    go (CLMFieldAccess _ e) = go e
    go (CLMCASE cs scrut) = go scrut + sum (map goCheck cs)
    go (CLMPROG es) = sum (map go es)
    go (CLMTYPED a b) = go a + go b
    go (CLMARRAY es) = sum (map go es)
    go (CLMVECTOR es) = sum (map go es)
    go (CLMMCALL obj _ args) = go obj + sum (map go args)
    go (CLMSCALL obj _ args) = go obj + sum (map go args)
    go (CLMNEW _ args) = sum (map go args)
    go (CLMEFFECT _ args) = sum (map go args)
    go (CLMREQUEST _ args continuation) = sum (map go args) + goLam continuation
    go (CLMRESUME value) = go value
    go (CLMHANDLE bdy handler) = go bdy + goHandler handler
    go (CLMENSURE bdy finalizer) = go bdy + go finalizer
    go _ = 0
    goCheck (CLMCheckTag _ e) = go e
    goCheck (CLMCheckLit _ e) = go e
    goLam (CLMLam _ body) = go body
    goLam (CLMLamCases _ bodies) = sum (map go bodies)
    goHandler handler = sum (map (go . snd) (clmHandlerLets handler))
      + sum (map (go . snd) (clmHandlerOperations handler))
      + maybe 0 (go . snd) (clmHandlerReturn handler)
      + maybe 0 go (clmHandlerFinally handler)

-- | Count residual CLMIAP nodes across one artifact-local runtime-core map.
-- Returns per-lambda counts for lambdas that have at least one CLMIAP.
findResidualCLMIAP :: Map.HashMap Name CLMLam -> [(Name, Int)]
findResidualCLMIAP lams =
    [ (nm, c) | (nm, lam) <- Map.toList lams
              , let c = countInLam lam
              , c > 0 ]
  where
    countInLam (CLMLam _ body) = countCLMIAP body
    countInLam (CLMLamCases _ bs) = sum (map countCLMIAP bs)

-- | Stable callee names for residual implicit applications. This keeps the
-- CLM boundary diagnostic useful without dumping an entire lowered function.
residualCLMIAPCallees :: CLMLam -> [Name]
residualCLMIAPCallees = Set.toList . Set.fromList . inLambda
  where
    inLambda (CLMLam _ body) = go body
    inLambda (CLMLamCases _ bodies) = Prelude.concatMap go bodies

    go expression = case expression of
      CLMIAP headExpr arguments -> headName headExpr
        ++ go headExpr ++ Prelude.concatMap go arguments
      CLMLAM lambda -> inLambda lambda
      CLMBIND _ value -> go value
      CLMAPP headExpr arguments -> go headExpr ++ Prelude.concatMap go arguments
      CLMPAP headExpr arguments -> go headExpr ++ Prelude.concatMap go arguments
      CLMCON _ values -> Prelude.concatMap go values
      CLMTUPLE fields -> Prelude.concatMap (go . snd) fields
      CLMFieldAccess _ value -> go value
      CLMCASE checks body -> Prelude.concatMap inCheck checks ++ go body
      CLMPROG values -> Prelude.concatMap go values
      CLMTYPED value valueType -> go value ++ go valueType
      CLMARRAY values -> Prelude.concatMap go values
      CLMVECTOR values -> Prelude.concatMap go values
      CLMMCALL receiver _ arguments -> go receiver ++ Prelude.concatMap go arguments
      CLMSCALL receiver _ arguments -> go receiver ++ Prelude.concatMap go arguments
      CLMNEW _ arguments -> Prelude.concatMap go arguments
      CLMEFFECT _ arguments -> Prelude.concatMap go arguments
      CLMREQUEST _ arguments continuation ->
        Prelude.concatMap go arguments ++ inLambda continuation
      CLMRESUME value -> go value
      CLMHANDLE body handler -> go body ++ inHandler handler
      CLMENSURE body finalizer -> go body ++ go finalizer
      _ -> []

    headName (CLMID name) = [name]
    headName (CLMTYPED value _) = headName value
    headName _ = ["<computed>"]

    inCheck (CLMCheckTag _ value) = go value
    inCheck (CLMCheckLit _ value) = go value
    inHandler handler =
      Prelude.concatMap (go . snd) (clmHandlerLets handler)
        ++ Prelude.concatMap (go . snd) (clmHandlerOperations handler)
        ++ maybe [] (go . snd) (clmHandlerReturn handler)
        ++ maybe [] go (clmHandlerFinally handler)

-- | Truncate ppr output to N chars, appending "..." if truncated
pprSummary :: Int -> CLMExpr -> String
pprSummary n e =
    let s = ppr e
    in if length s <= n then s else Prelude.take n s ++ "..."

instance PrettyPrint CLMExpr where
    ppr (CLMERR err si) = (as [bold,red] "ERROR: ") ++ err ++ case si of { SourceInteractive -> ""; _ -> " " ++ show si }
    ppr (CLMID nm) = nm
    ppr (CLMLAM lam) = ppr lam
    ppr (CLMCASE cschecks ex) = showListWFormat ppr "{" "}" " && " "{}" cschecks ++ " -> " ++ ppr ex
    ppr (CLMCON (ConsTag nm i) exs) = as [bold,red] nm ++ " "
        ++ showListCuBr ppr exs
    ppr (CLMTUPLE fields) = "{" ++ showListPlainSep pprField ", " fields ++ "}"
      where
        pprField (Nothing, ex) = ppr ex
        pprField (Just nm, ex) = nm ++ "=" ++ ppr ex
    ppr (CLMAPP ex exs) = as [bold] (ppr ex) ++ " " 
        ++ showListRoBr ppr exs
    ppr (CLMIAP ex exs) = as [bold,yellow] (ppr ex) ++ " [?] " 
        ++ showListRoBr ppr exs
    ppr (CLMFieldAccess ("", i) ex) = ppr ex ++ "." ++ show i
    ppr (CLMFieldAccess (nm, _) ex) = ppr ex ++ "." ++ nm
    ppr (CLMPROG exs) = showListWFormat ppr "{\n" "\n}" ",\n" "{}" exs
    ppr (CLMBIND nm ex) = (as [bold] nm) ++ " = " ++ (ppr ex)
    ppr (CLMU (LConst 0)) = "Type"
    ppr (CLMU (LConst n)) = "Type" ++ show n
    ppr (CLMU l) = "U(" ++ showLevel l ++ ")"
    ppr (CLMLIT (LInt n)) = show n
    ppr (CLMLIT (LFloat f)) = show f
    ppr (CLMLIT (LString s)) = show s
    ppr (CLMLIT (LChar c)) = show c
    ppr (CLMLIT (LList exs)) = "[" ++ showListPlainSep ppr ", " exs ++ "]"
    ppr (CLMLIT (LInt8 n)) = show n ++ "i8"
    ppr (CLMLIT (LInt16 n)) = show n ++ "i16"
    ppr (CLMLIT (LInt32 n)) = show n ++ "i32"
    ppr (CLMLIT (LInt64 n)) = show n ++ "i64"
    ppr (CLMLIT (LWord8 n)) = show n ++ "u8"
    ppr (CLMLIT (LWord16 n)) = show n ++ "u16"
    ppr (CLMLIT (LWord32 n)) = show n ++ "u32"
    ppr (CLMLIT (LWord64 n)) = show n ++ "u64"
    ppr (CLMLIT (LFloat32 f)) = show f ++ "f32"
    ppr (CLMLIT l) = show l
    ppr (CLMARRAY exs) = "[" ++ showListPlainSep ppr ", " exs ++ "]"
    ppr (CLMVECTOR exs) = "<" ++ showListPlainSep ppr ", " exs ++ ">"
    ppr (CLMREF n) = "<ref:" ++ show n ++ ">"
    ppr (CLMMUTARRAY n) = "<mutarray:" ++ show n ++ ">"
    ppr (CLMMCALL obj meth args) = ppr obj ++ "." ++ as [bold,cyan] meth ++ showListRoBr ppr args
    ppr (CLMSCALL obj meth args) = as [bold,cyan] "super" ++ "." ++ meth ++ showListRoBr ppr args
    ppr (CLMNEW nm args) = as [bold,cyan] nm ++ ".new" ++ showListRoBr ppr args
    ppr (CLMEFFECT request args) = effectOperationKey (requestOperation request)
      ++ showListRoBr ppr args
    ppr (CLMREQUEST request args continuation) = "request "
      ++ effectOperationKey (requestOperation request) ++ showListRoBr ppr args
      ++ " then " ++ ppr continuation
    ppr (CLMRESUME value) = "resume(" ++ ppr value ++ ")"
    ppr (CLMHANDLE bdy handler) = "handle " ++ ppr bdy ++ " with "
      ++ clmHandlerName handler ++ ":" ++ ppr (clmHandlerEffect handler)
    ppr (CLMENSURE bdy finalizer) = "ensure " ++ ppr bdy
      ++ " finally " ++ ppr finalizer
    ppr e = show e

instance PrettyPrint CLMConsTagCheck where
    ppr (ConsTag nm i, e) = ppr e ++ (as [bold,yellow] " cons is ") ++ nm ++ "(" ++ show i ++ ")"

instance PrettyPrint CLMPatternCheck where
    ppr (CLMCheckTag (ConsTag nm i) e) = ppr e ++ (as [bold,yellow] " cons is ") ++ nm ++ "(" ++ show i ++ ")"
    ppr (CLMCheckLit lit e) = ppr e ++ (as [bold,yellow] " == ") ++ show lit

pprVar1 (nm,ex) = nm

instance PrettyPrint CLMVar where
    ppr (nm,ex) = nm

instance PrettyPrint CLMLam where
    ppr (CLMLam args ex) = "λ " ++ (showListRoBr ppr args) ++ ". " ++ ppr ex
    ppr (CLMLamCases args exs) = "λ " ++ (showListRoBr ppr args) ++ ". "
        ++ (showListWFormat ppr "{\n" "\n}" ",\n" "{}" exs)

-- | Pure CLM evaluator for type-level normalization.
-- Reuses applyCLMLam/resolveCases — no code duplication with the runtime evaluator.
-- Handles: function application, pattern matching, constructor evaluation, field access,
-- and instance dispatch (via lookupInstanceFn for algebra method resolution).
-- Does NOT handle: IO intrinsics, mutable refs, effect handlers.
-- The lookupFn parameter abstracts over where function definitions come from
-- (checked declarations during type normalization, artifact maps at runtime).
-- The lookupInstanceFn parameter resolves algebra instances given a function name
-- and evaluated arguments (infers types from constructor tags/literals).
evalCLMPure :: (Name -> Maybe CLMLam)              -- ^ lookup top-level/clm lambda by name
            -> (Name -> [CLMExpr] -> Maybe CLMLam)  -- ^ lookup instance lambda by name + args
            -> Int -> CLMExpr -> CLMExpr
evalCLMPure lookupFn lookupInstanceFn = go
  where
    maxDepth = 1000
    go d _ | d > maxDepth = CLMERR "type-level evaluation depth exceeded" SourceInteractive
    -- Direct application to lambda value
    go d (CLMAPP (CLMLAM lam) args) =
        let args' = Prelude.map (go (d+1)) args
        in go (d+1) (applyCLMLam lam args')
    -- Named function application: try instance dispatch first (more specific),
    -- then fall back to top-level lookup (which may contain generic algebra defaults).
    go d (CLMAPP (CLMID name) args) =
        let args' = Prelude.map (go (d+1)) args
        in case lookupInstanceFn name args' of
            Just clmLam -> go (d+1) (applyCLMLam clmLam args')
            Nothing     -> case lookupFn name of
                Just clmLam -> go (d+1) (applyCLMLam clmLam args')
                Nothing     -> CLMAPP (CLMID name) args'
    -- Nested application: evaluate the function part first
    go d (CLMAPP f args) =
        let f' = go (d+1) f
            args' = Prelude.map (go (d+1)) args
        in case f' of
            CLMLAM lam -> go (d+1) (applyCLMLam lam args')
            _          -> CLMAPP f' args'
    -- Implicit-param application: dispatch like named CLMAPP (instance-first)
    go d (CLMIAP (CLMID name) args) =
        let args' = Prelude.map (go (d+1)) args
        in case lookupInstanceFn name args' of
            Just clmLam -> go (d+1) (applyCLMLam clmLam args')
            Nothing     -> case lookupFn name of
                Just clmLam -> go (d+1) (applyCLMLam clmLam args')
                Nothing     -> CLMIAP (CLMID name) args'
    go d (CLMIAP f args) =
        let f' = go (d+1) f
            args' = Prelude.map (go (d+1)) args
        in case f' of
            CLMLAM lam -> go (d+1) (applyCLMLam lam args')
            _          -> CLMIAP f' args'
    -- Constructor: evaluate fields
    go d (CLMCON ct fields) = CLMCON ct (Prelude.map (go (d+1)) fields)
    -- Tuple: preserve one flat n-ary value while evaluating every component.
    go d (CLMTUPLE fields) = CLMTUPLE (Prelude.map (\(mn, ex) -> (mn, go (d+1) ex)) fields)
    -- Field access on known constructor
    go d (CLMFieldAccess (_, i) inner) =
        case go (d+1) inner of
            CLMCON _ fs | i >= 0 && i < Prelude.length fs -> go (d+1) (fs !! i)
            CLMTUPLE fs | i >= 0 && i < Prelude.length fs -> go (d+1) (snd (fs !! i))
            inner' -> CLMFieldAccess ("", i) inner'
    -- Let binding: substitute value into body
    go d (CLMBIND nm ex) =
        let val = go (d+1) ex
        in CLMBIND nm val  -- can't reduce further without knowing the continuation
    -- Universe: normalize level
    go _ (CLMU l) = CLMU (normalizeLevel l)
    -- Everything else: already a value or can't reduce purely
    go _ e = e

-- | Infer a type name from a CLMExpr purely (no Environment needed for literals).
-- For constructors, requires a lookup function to map constructor name → type name.
inferTypePure :: (Name -> Maybe Name) -> CLMExpr -> Maybe Name
inferTypePure consLookup (CLMCON (ConsTag consNm _) _) = consLookup consNm
inferTypePure _ (CLMTUPLE _) = Just "Tuple"
inferTypePure _ (CLMLIT lit) = litTypeName lit
inferTypePure _ (CLMARRAY _) = Just "Array"
inferTypePure _ (CLMVECTOR _) = Just "Vector"
-- Type-level arguments: extract head type name for associated type dispatch
inferTypePure _ (CLMID name) | not (Prelude.null name) && Data.Char.isUpper (Prelude.head name) = Just name
inferTypePure _ (CLMAPP (CLMID name) _) | not (Prelude.null name) && Data.Char.isUpper (Prelude.head name) = Just name
inferTypePure _ _             = Nothing

-- | Normalize a level by evaluating concrete arithmetic
normalizeLevel :: Level -> Level
normalizeLevel (LConst n) = LConst n
normalizeLevel (LVar n) = LVar n
normalizeLevel (LSucc l) = levelSucc (normalizeLevel l)
normalizeLevel (LMax l1 l2) = levelMax (normalizeLevel l1) (normalizeLevel l2)
