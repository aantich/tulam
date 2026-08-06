{-# LANGUAGE RankNTypes, TypeSynonymInstances, FlexibleInstances, OverloadedStrings #-}

module Pipeline
where

import State
import Surface
import CLM
import Logs hiding (mkLogPayload)
import CaseOptimization (caseOptimizationPass, checkSealedExhaustiveness)
import qualified TypeCheck
import Evidence
import ClassNames (methodImplementationName, staticMethodImplementationName)
import EffectCore

import Control.Monad.Trans.State.Strict
import Control.Monad
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class
import Data.Text as T hiding (intercalate, map)
import qualified Data.Text.Lazy as TL
import Data.List.Index
import Data.List (intercalate, partition, nub)
import qualified Data.List
import Data.Maybe (isNothing, listToMaybe, catMaybes)
import Data.Char (ord)
import Data.Word (Word8)
import Data.Bits ((.&.), (.|.), shiftR)

import Util.PrettyPrinting as TC
import Text.Pretty.Simple (pPrint, pShow)

import Data.HashMap.Strict as Map
import qualified Data.HashSet as Set
import qualified ElabMetadata as EM
-- | Compatibility name retained for pipeline callers. Pass IDs are validated
-- against the central registry, so adding a pass without diagnostic metadata
-- is visible immediately in tests and in the compiler itself.
timedPass :: PassId -> IntState a -> IntState a
timedPass = runRegisteredPass

mkLogPayload :: SourceInfo -> String -> LogPayload
mkLogPayload origin body = mkDiagnostic "TLC-ENV-0001" stageEnvironment
  SeverityError StaticDiagnostic origin "environment analysis failed" body

--------------------------------------------------------------------------------
-- PASS 0: initial desugaring and environment building after parsing -
-- combined two passes into 1 for better performance
--------------------------------------------------------------------------------
-- this needs to be run right after parsing:
-- desugaring (changing op calls to App calls etc)
-- fixing remaining tags for Tuples in data constructors (what wasn't fixed during parsing)
-- reversing the order
afterparserPass :: IntState ()
afterparserPass = do
    s <- get
    let mod = (runExprPassAndReverse (traverseExpr afterparse) (parsedModule s))
    put (s { parsedModule = mod } )
    verboseLog $ "  Pass 0: desugared " ++ show (Prelude.length mod) ++ " expressions"
    return ()

-- the only reason we need this is because parser reverses the order of the program while parsing,
-- so we need to reverse it again first before we start mapping stuff    
runExprPassAndReverse :: (Expr -> Expr) -> LTProgram -> LTProgram
runExprPassAndReverse f l = rev f l []
    where rev f [] a = a
          rev f ((ex, srci):xs) a = rev f xs ( (f ex, srci):a )


afterparse :: Expr -> Expr
afterparse (BinaryOp n e1 e2) = App (Id n) ( e1:e2:[])
afterparse (UnaryOp "-" e) = App (Id "negate") [afterparse e]
afterparse (UnaryOp n e) = App (Id n) ( e:[])
-- if/then/else desugars to a 1-arg lambda with expanded pattern match on Bool
-- We use a fresh variable name "__cond" and produce ExpandedCase directly
-- so it doesn't need to go through caseOptimizationPass
afterparse (IfThenElse cond thenE elseE) =
    App (Function (mkLambda "" [Var "__cond" (Id "Bool") UNDEFINED]
        (PatternMatches
            [ ExpandedCase [ExprConsTagCheck (ConsTag "True" 0) (Id "__cond")]  thenE SourceInteractive
            , ExpandedCase [ExprConsTagCheck (ConsTag "False" 1) (Id "__cond")] elseE SourceInteractive
            ]) UNDEFINED)) [cond]
-- let/in desugars to nested lambda application
afterparse (LetIn [(v, val)] bdy) =
    App (Function (mkLambda "" [v] bdy UNDEFINED)) [val]
afterparse (LetIn ((v,val):rest) bdy) =
    App (Function (mkLambda "" [v] (afterparse (LetIn rest bdy)) UNDEFINED)) [val]
-- Laws remain declarations. Checking records proposition/status metadata;
-- declaration alone never fabricates proof evidence.
afterparse law@(Law _ _) = law
-- Values remain declarations through checking. Environment construction gives
-- them a zero-argument implementation while retaining value identity, which
-- lets elaboration distinguish `x` from an explicit nullary call `f()`.
afterparse value@Value{} = value
-- repr cast: just recurse into children, resolved in exprToCLM
afterparse (ReprCast e tp) = ReprCast (afterparse e) tp
afterparse (SubtypeCoerce e fromTy toTy) = SubtypeCoerce (afterparse e) fromTy toTy
afterparse (LevelConstrained cs e) = LevelConstrained cs (afterparse e)
afterparse e = e

--------------------------------------------------------------------------------
-- PASS 0.5: Action block desugaring - converts ActionBlock to bind chains
--------------------------------------------------------------------------------
actionDesugarPass :: IntState ()
actionDesugarPass = do
    s <- get
    let mod' = Prelude.map (\(e, si) -> (desugarActions e, si)) (parsedModule s)
    put (s { parsedModule = mod' })
    verboseLog "  Pass 0.5: action block desugaring"

-- Desugar ActionBlock nodes into bind/let chains throughout the AST
desugarActions :: Expr -> Expr
desugarActions = traverseExpr desugarAction

desugarAction :: Expr -> Expr
desugarAction (ActionBlock stmts) = desugarActionStmts stmts
desugarAction e = e

-- Convert a list of action statements into nested bind/let applications
-- name <- expr, rest  =>  bind(expr, \name -> rest)
-- name = expr, rest   =>  let name = expr in rest
-- expr, rest          =>  seq(expr, rest)  i.e. bind(expr, \_ -> rest)
-- expr (last)         =>  expr
desugarActionStmts :: [ActionStmt] -> Expr
desugarActionStmts [] = App (Id "pure") [NTuple []]  -- pure(())
desugarActionStmts [ActionExpr e] = e
desugarActionStmts [ActionBind nm e] = e  -- last statement is bind — just return the expr
desugarActionStmts [ActionLet nm e] = e   -- last statement is let — just return the expr
desugarActionStmts (ActionBind nm e : rest) =
    -- effectBind(expr, \name -> rest)
    App (Id "effectBind") [e, Function (mkLambda "" [Var nm UNDEFINED UNDEFINED] (desugarActionStmts rest) UNDEFINED)]
desugarActionStmts (ActionLet nm e : rest) =
    -- let name = expr in rest
    App (Function (mkLambda "" [Var nm UNDEFINED UNDEFINED] (desugarActionStmts rest) UNDEFINED)) [e]
desugarActionStmts (ActionExpr e : rest) =
    -- effectSeq(expr, \_ -> rest)
    App (Id "effectSeq") [e, Function (mkLambda "" [Var "_" UNDEFINED UNDEFINED] (desugarActionStmts rest) UNDEFINED)]

--------------------------------------------------------------------------------
-- PASS 0.25: String literal desugaring
-- "hello" → fromStringLiteral([0x68, 0x65, 0x6C, 0x6C, 0x6F])
-- Controlled by `newStrings` flag. When off, string literals pass through
-- as primitive LString for backward compatibility.
--------------------------------------------------------------------------------
stringLiteralDesugarPass :: IntState ()
stringLiteralDesugarPass = do
    s <- get
    let ns = newStrings (currentFlags s)
    when ns $ do
        let mod' = Prelude.map (\(e, si) -> (desugarStringLiterals e, si)) (parsedModule s)
        put (s { parsedModule = mod' })
        verboseLog "  Pass 0.25: string literal desugaring"

-- Desugar LString literals into fromStringLiteral(Array(Byte)) calls
desugarStringLiterals :: Expr -> Expr
desugarStringLiterals = traverseExpr desugarStringLit

desugarStringLit :: Expr -> Expr
desugarStringLit (Lit (LString s)) =
    let bytes = encodeUtf8 s
        byteExprs = Prelude.map (Lit . LWord8) bytes
        byteLen = Prelude.length bytes
    in App (Id "Str") [ArrayLit byteExprs, Lit (LInt byteLen)]
desugarStringLit e = e

-- | Encode a Haskell String to UTF-8 bytes (compile-time)
encodeUtf8 :: String -> [Word8]
encodeUtf8 = Prelude.concatMap encodeChar
  where
    encodeChar c
        | cp <= 0x7F    = [fromIntegral cp]
        | cp <= 0x7FF   = [ fromIntegral (0xC0 .|. (cp `shiftR` 6))
                          , fromIntegral (0x80 .|. (cp .&. 0x3F)) ]
        | cp <= 0xFFFF  = [ fromIntegral (0xE0 .|. (cp `shiftR` 12))
                          , fromIntegral (0x80 .|. ((cp `shiftR` 6) .&. 0x3F))
                          , fromIntegral (0x80 .|. (cp .&. 0x3F)) ]
        | otherwise     = [ fromIntegral (0xF0 .|. (cp `shiftR` 18))
                          , fromIntegral (0x80 .|. ((cp `shiftR` 12) .&. 0x3F))
                          , fromIntegral (0x80 .|. ((cp `shiftR` 6) .&. 0x3F))
                          , fromIntegral (0x80 .|. (cp .&. 0x3F)) ]
      where cp = ord c

-- Resolve spread fields (..Name) in a constructor lambda's params
-- by looking up the source record/type's constructor fields from the environment
resolveSpreadFields :: Environment -> Lambda -> Lambda
resolveSpreadFields env lam =
    let args' = Prelude.concatMap resolveField (params lam)
    in  lam { params = args' }
    where
        resolveField v@(Var fieldNm _ _)
            | Prelude.take 2 fieldNm == ".." =
                let srcTypeName = Prelude.drop 2 fieldNm
                in  case lookupType srcTypeName env of
                        Just (SumType stLam) -> case body stLam of
                            Constructors cons -> case cons of
                                (c : _) -> params c
                                _ -> [v]
                            _ -> [v]
                        _ -> [v]  -- type not found, keep marker
            | otherwise = [v]

-- Only VarDefinition, Binding and PatternMatch should be seen at the top level
buildEnvironmentM :: (Expr, SourceInfo) -> IntState ()
buildEnvironmentM x@(e,si) = do
    s <- get
    let env = currentEnvironment s
    env' <- processBinding x env
    -- Preserve diagnostics and blocking state emitted while processing the
    -- declaration; restoring the pre-call state here used to erase coherence
    -- failures even though their error text had already been logged.
    modify (\st -> st { currentEnvironment = env' })

data ReprContractIssue
    = ReprUnexpectedMember Name
    | ReprParameterCount Name Int
    | ReprParameterType Name Expr Expr
    | ReprResultType Name Expr Expr
    | ReprInvariantShape
    deriving (Show, Eq)

reprIssueCode :: ReprContractIssue -> String
reprIssueCode ReprInvariantShape = "TLC-REPR-0005"
reprIssueCode _ = "TLC-REPR-0004"

renderReprContractIssue :: ReprContractIssue -> String
renderReprContractIssue issue = case issue of
    ReprUnexpectedMember member ->
        "unexpected repr member '" ++ member ++ "'; expected only toRepr and fromRepr"
    ReprParameterCount functionName actual ->
        functionName ++ " must accept exactly one value parameter; found " ++ show actual
    ReprParameterType functionName expected actual ->
        functionName ++ " parameter must have type " ++ ppr expected
            ++ "; found " ++ ppr actual
    ReprResultType functionName expected actual ->
        functionName ++ " must return " ++ ppr expected ++ "; found " ++ ppr actual
    ReprInvariantShape ->
        "repr invariant must be a function from the storage type to Bool"

validateReprContract :: Expr -> Expr -> [Expr] -> Maybe Expr -> [ReprContractIssue]
validateReprContract userType storageType members maybeInvariant =
    unexpected ++ conversion "toRepr" userType storageType
      ++ conversion "fromRepr" storageType userType ++ invariantIssues
  where
    functions = [lam | Function lam <- members]
    unexpected =
      [ ReprUnexpectedMember (lamName lam)
      | lam <- functions
      , lamName lam `Prelude.notElem` ["toRepr", "fromRepr"]
      ]
    conversion functionName expectedParameter expectedResult =
      case [lam | lam <- functions, lamName lam == functionName] of
        [] -> [] -- Missing required members have their own admission diagnostic.
        lam:_ -> parameterIssues functionName expectedParameter lam
          ++ resultIssues functionName expectedResult lam
    parameterIssues functionName expected lam = case params lam of
      [Var _ actual _]
        | reprTypeEquivalent expected actual -> []
        | otherwise -> [ReprParameterType functionName expected actual]
      actual -> [ReprParameterCount functionName (Prelude.length actual)]
    resultIssues functionName expected lam
      | reprTypeEquivalent expected (lamType lam) = []
      | otherwise = [ReprResultType functionName expected (lamType lam)]
    invariantIssues = case maybeInvariant of
      Nothing -> []
      Just (Function invariantLam) ->
        let parameterValid = case params invariantLam of
              [Var _ actual _] -> reprTypeEquivalent storageType actual
              _ -> False
            resultValid = reprTypeEquivalent (Id "Bool") (lamType invariantLam)
        in [ReprInvariantShape | not (parameterValid && resultValid)]
      Just _ -> [ReprInvariantShape]

reprTypeEquivalent :: Expr -> Expr -> Bool
reprTypeEquivalent left right = strip left == strip right
  where
    strip (Typed _ ty) = strip ty
    strip (LevelConstrained _ ty) = strip ty
    strip ty = ty

mkReprLogPayload :: String -> SourceInfo -> String -> String -> LogPayload
mkReprLogPayload code origin title body = mkDiagnostic code stageEnvironment
  SeverityError StaticDiagnostic origin title body

specializeReprConversion :: Name -> Name -> Lambda -> Lambda
specializeReprConversion surfaceName conversionKey conversion = conversion
    { lamName = conversionKey
    , body = traverseExpr renameSelf (body conversion)
    }
  where
    renameSelf (Id name') | name' == surfaceName = Id conversionKey
    renameSelf expression = expression

handlerEffectName :: Expr -> Name
handlerEffectName (Id effectName) = effectName
handlerEffectName (App (Id effectName) _) = effectName
handlerEffectName (Typed effectType _) = handlerEffectName effectType
handlerEffectName effectType = ppr effectType

processBinding :: (Expr, SourceInfo) -> Environment -> IntState Environment
-- function definition
-- Standalone intrinsic functions (e.g., reflection primitives) get a dummy implicit param
-- so they route through CLMIAP dispatch (like effect operations).
processBinding (Function lam, si) env
    | body lam == Intrinsic =
        let implParams = [Var "__refl" (Implicit Type) UNDEFINED]
            opBody = CaseOf [] (Function lam) si
            wrapper = (mkLambda (lamName lam) implParams (PatternMatches [opBody]) (Function lam)) { lamSrcInfo = si }
        in pure $ addNamedLambda wrapper env
    | hasImplicit lam =
        -- Standalone function with implicit type params (e.g., function foo [s:Type] (x:s) : Int = ...)
        -- Type params are erased at compile time; register as regular function with value params only.
        -- Inner calls to algebra methods handle their own dispatch through CLMIAP.
        let valueParams = Prelude.dropWhile isImplicitVar (params lam)
            lam' = lam { params = valueParams }
        in pure $ addLambda (lamName lam') lam' env
    | otherwise = pure $ addLambda (lamName lam) lam env
processBinding (Value value valueBody, si) env =
    let valueName = name value
        valueLambda = (mkLambda valueName [] valueBody (typ value))
            { lamSrcInfo = si }
    in pure $ (addLambda valueName valueLambda env)
        { topBindings = Map.insert valueName
            (value { val = valueBody }) (topBindings env) }
-- treating actions the same way - they will have some proper type eventually anyway
processBinding (Action lam, si) env = pure $ addLambda (lamName lam) lam env
-- (Prim removed — legacy primitive functions use Function + Intrinsic instead)

-- now extracting constructors from SumTypes, body is guaranteed to be
-- a list of Lambdas under Constructors constructor
processBinding (tp@(SumType lam@(Lambda typName typArgs (Exists _ _) _ _ _)), _si) env = do
    let typeLevelLam = if Prelude.null typArgs
            then Nothing
            else
                let retBody = App (Id typName) (Prelude.map (\v -> Id (name v)) typArgs)
                in Just $ (mkLambda typName typArgs retBody (U (LConst 0))) { lamSrcInfo = lamSrcInfo lam }
        env1 = addNamedSumType tp env
    pure $ maybe env1 (\tll -> addLambda typName tll env1) typeLevelLam
processBinding ( tp@(SumType lam@(Lambda typName typArgs (Constructors cons) typTyp _ _)), si) env = do
    -- resolve any spread fields (..Name) in constructor params
    let cons' = Prelude.map (resolveSpreadFields env) cons
    -- For constructors with no args that match existing record types, inherit their fields.
    -- This allows: record Rect = {w:Int, h:Int}; type Shape = Rect | Circle;
    -- to create Shape with Rect(w:Int, h:Int) | Circle(radius:Int)
    let cons'' = Prelude.map (inheritRecordFields env) cons'
    let newCons = imap fixCons cons''
    let newTp = SumType lam { body = Constructors newCons }
    -- Register type constructor as a type-level function in topLambdas.
    -- For type Maybe(a:Type) = ..., register Maybe : (a:Type) -> Type
    -- This enables kind checking via evalCLMPure/normalizeTy.
    -- The body constructs a type application node: App (Id typName) [Id a, ...]
    let typeLevelLam = if Prelude.null typArgs
            then Nothing  -- no params → no function to register (it's just a Type)
            else
                let retBody = App (Id typName) (Prelude.map (\v -> Id (name v)) typArgs)
                in Just $ (mkLambda typName typArgs retBody (U (LConst 0))) { lamSrcInfo = lamSrcInfo lam }
    let env1 = addManyNamedConstructors 0 newCons (addNamedSumType newTp env)
    pure $ case typeLevelLam of
        Just tll -> addLambda typName tll env1
        Nothing  -> env1
    where fixCons i lam@(Lambda nm args ex typ _ _) = if (ex /= UNDEFINED)
            then lam
            else lam { body = ConTuple (ConsTag nm i) $ Prelude.map (\v -> Id $ name v) args}
          -- If a constructor has no args and its name matches an existing record constructor,
          -- inherit that record's fields so the sum type variant carries the same data.
          inheritRecordFields e cl@(Lambda nm args _ _ _ _)
            | Prelude.null args, body cl == UNDEFINED
            , Just (recLam, _tag) <- lookupConstructor nm e
            , not (Prelude.null (params recLam))
            = cl { params = params recLam }
            | otherwise = cl

-- CLASS declarations
processBinding (ClassDecl lam cinfo, si) env = do
    -- 1. Resolve parent class fields and methods
    let parentName = fst <$> classParent cinfo
    let superArgs  = maybe [] snd (classParent cinfo)
    (parentFields, parentMethods, parentStatics) <- case parentName of
        Nothing -> pure ([], Map.empty, Map.empty)
        Just pn -> case lookupClass pn env of
            Just pm -> pure (cmAllFields pm, cmMethods pm, cmStaticMethods pm)
            Nothing -> do
                logError (mkLogPayload si ("Parent class " ++ pn ++ " not found for class " ++ lamName lam))
                pure ([], Map.empty, Map.empty)

    -- 2. Build field list: inherited + own
    let ownFields = params lam
    let allFields = parentFields ++ ownFields
    let fieldIndices = Map.fromList (Prelude.zip (Prelude.map name allFields) [0..])

    -- 3. Allocate class tag
    let tag = classTagCounter env
    let env1 = env { classTagCounter = tag + 1 }

    -- 4. Extract own methods (from DeclBlock) and convert to CLMLam
    let ownMethods = case body lam of
            DeclBlock exs -> [(lamName l, l) | Function l <- exs]
            _ -> []
    let ownMethodsMap = Map.fromList [(n, lambdaToCLMLambda env1 l) | (n, l) <- ownMethods]
    let isStatic n = case Prelude.lookup n (classMethodMods cinfo) of
            Just MStatic -> True
            _ -> False
    let ownStaticMap = Map.filterWithKey (\k _ -> isStatic k) ownMethodsMap
    let ownInstanceMap = Map.filterWithKey (\k _ -> not (isStatic k)) ownMethodsMap

    -- 5. Merge methods: own override parent (Map.union prefers left)
    let mergedMethods = Map.union ownInstanceMap parentMethods
    let mergedStatics = Map.union ownStaticMap parentStatics

    -- 6. Build ClassMeta
    let srcFile = case si of { SourceInfo _ _ sf _ -> sf; _ -> "<interactive>" }
    let cm = ClassMeta
            { cmParent        = parentName
            , cmAllFields     = allFields
            , cmOwnFields     = ownFields
            , cmMethods       = mergedMethods
            , cmStaticMethods = mergedStatics
            , cmFieldIndices  = fieldIndices
            , cmModifier      = classModifier cinfo
            , cmChildren      = []
            , cmImplements    = [n | implementation <- classImplements cinfo
                                   , n <- implementationName implementation]
            , cmSuperArgs     = superArgs
            , cmExtern        = classExtern cinfo
            , cmTag           = tag
            , cmSourceFile    = srcFile
            }

    -- 7. Register ClassMeta in classDecls
    let env2 = env1 { classDecls = Map.insert (lamName lam) cm (classDecls env1) }

    -- 8. Update parent's children list
    let env3 = case parentName of
            Just pn -> env2 { classDecls = Map.adjust (\p -> p { cmChildren = lamName lam : cmChildren p }) pn (classDecls env2) }
            Nothing -> env2

    -- 8.5 Validate sealed constraint: child of sealed parent must be in same file
    case parentName of
        Just pn -> case lookupClass pn env3 of
            Just pm | cmModifier pm == ClassSealed
                    , srcFile /= "<interactive>"
                    , cmSourceFile pm /= "<interactive>"
                    , srcFile /= cmSourceFile pm ->
                logError (mkLogPayload si
                    ("sealed class " ++ pn ++ " cannot be subclassed from a different file ("
                        ++ srcFile ++ " vs " ++ cmSourceFile pm ++ ")"))
            _ -> pure ()
        Nothing -> pure ()

    -- 9. Register constructor (like sum types — enables CLMCON + pattern matching)
    let consLam = (mkLambda (lamName lam) allFields
                    (ConTuple (ConsTag (lamName lam) tag)
                        (Prelude.map (\v -> Id (name v)) allFields))
                    (Id (lamName lam)))
    let env4 = env3 { constructors = Map.insert (lamName lam) (consLam, tag) (constructors env3) }

    -- 10. Register the type and compiler-owned method functions. Keeping method
    -- implementations in the ordinary representation maps lets type checking
    -- retain their typed Stage-R bodies just like top-level functions.
    let compilerMethod (methodName, methodLam) =
            let compilerName = if isStatic methodName
                    then staticMethodImplementationName (lamName lam) methodName
                    else methodImplementationName (lamName lam) methodName
            in (compilerName, methodLam { lamName = compilerName })
    let envWithMethods = Prelude.foldl
            (\e (compilerName, methodLam) -> addLambda compilerName methodLam e)
            env4 (Prelude.map compilerMethod ownMethods)
    let env5 = envWithMethods
            { types = Map.insert (lamName lam) (ClassDecl lam cinfo)
                (types envWithMethods) }

    -- 11. Generate algebra instances from implements clause
    env6 <- foldM (generateClassAlgebraInstance (lamName lam) ownMethods si) env5 (cmImplements cm)

    verboseLog $ "  Registered class " ++ lamName lam ++ " (tag=" ++ show tag
        ++ ", fields=" ++ show (Prelude.length allFields)
        ++ ", methods=" ++ show (Map.size mergedMethods) ++ ")"

    pure env6
  where
    implementationName (Id name') = [name']
    implementationName (App (Id name') _) = [name']
    implementationName _ = []

-- so, structures (typeclasses) are very interesting.
-- what we do here is extract all the functions inside the typeclass
-- and turn them into functions dependent on type which they are
-- then we instantiate type from implicit arguments (type of the arguments)
-- and ask environment for a specific function.
-- When there's instance of some typeclass - our functions in the env
-- are updated with functions for a certain type!
-- E.g., for Eq class (==) is really is a func:
{- (==) (a:Type, x:a, y:a) : Bool = {
   {Bool} -> function(x,y) = ...,
   {Nat} -> function(x,y) = ...
},
i.e. it can be represented as 
CaseOf [(Var "a") (Id "Bool")] Lam $ Lambda {...}
then, we encounter something like 4 == plus(x,y) and go through:
lookup ==: (==) (a,x:a,y:a) (4:Int, plus(x,y):Int) ->
    deduce from this that a = Int
    apply (==) (Int) to hopefully get a function
    if we get it - all ok, if we don't - ERROR

Another consideration: for compilation we will actually want
separate functions for each concrete type, so when a structure is 
instanctiated to a type, we need to create all the needed functions
on the top level and then look them up in 2 steps
-}
processBinding ( st@(Structure lam sinfo), si) env = do
    -- Validate param count for algebra/morphism (warning only)
    case structKind sinfo of
        SAlgebra  -> when (Prelude.length (params lam) /= 1) $
            logWarning (mkLogPayload si
                ("algebra " ++ lamName lam ++ " should have exactly 1 type parameter, has "
                    ++ show (Prelude.length (params lam)) ++ "\n"))
        SMorphism -> when (Prelude.length (params lam) < 2) $
            logWarning (mkLogPayload si
                ("morphism " ++ lamName lam ++ " should have 2+ type parameters, has "
                    ++ show (Prelude.length (params lam)) ++ "\n"))
        SGeneral  -> pure ()

    -- Resolve extends: inherit parent functions and laws
    lam' <- resolveExtends env lam (structExtends sinfo) si

    -- Register inheritance (with optional tags from NamedRef)
    let parentEntries = [(n, extractNamedRefTag ext) | ext <- structExtends sinfo, let n = extractStructRefName ext, n /= ""]
    let env0a = registerInheritance (lamName lam') parentEntries env
    let env0 = case body lam' of
            DeclBlock members -> Prelude.foldl (registerLaw (lamName lam')) env0a members
            _ -> env0a

    -- Validate requires
    validateRequires env0 (structRequires sinfo) si

    let st' = Structure lam' sinfo
    let env' = addNamedStructure st' env0
    case (body lam') of
        DeclBlock exs -> do
            -- going over all members of a structure and making needed
            -- bindings / transformations
            env'' <- foldM fixStr env' exs
            pure env''
        _ -> do
                let lpl = mkLogPayload si
                            ("Encountered wrong Structure expressions:\n" ++ (ppr st') ++ "\n")
                logError lpl
                pure env'
    where fixStr env1 (Function l) = do
            let body' = CaseOf [] (Function l) (lamSrcInfo l)
            let res = (mkLambda (lamName l) (params lam) (PatternMatches [body']) (Function l)) { lamSrcInfo = lamSrcInfo l }
            let env1' = addNamedLambda res env1
            return env1'
          -- value declarations are desugared to nullary functions by afterparse,
          -- so they appear as Function here; but if raw Value slips through:
          fixStr env1 (Value v ex) = do
            let l = mkLambda (name v) [] ex (typ v)
            let body' = CaseOf [] (Function l) si
            let res = (mkLambda (name v) (params lam) (PatternMatches [body']) (Function l)) { lamSrcInfo = si }
            let env1' = addNamedLambda res env1
            return env1'
          fixStr env1 (Law _ _) = pure env1  -- skip law declarations
          fixStr env1 _ = pure env1
          registerLaw owner env1 (Law lawLam proposition) =
            let source = lamSrcInfo lawLam
                stableId = EM.mkSemanticId EM.DeclarationIdentity Nothing source
                    (owner ++ ".law." ++ lamName lawLam) 0
                decl = LawDecl stableId owner lawLam proposition
                    ValidationUnchecked [] source
            in addLawDecl decl env1
          registerLaw _ env1 _ = env1
    

-- Instance heads are registered before their methods. This preserves every
-- candidate for deterministic coherence checking instead of silently letting
-- a HashMap insertion choose the winner.
processBinding (Instance structName mTag typeArgs impls reqs, si) env0
  | conflicts@(_ : _) <- instanceConflicts = do
      let headText = evidenceHeadText candidateEvidence
          origins = intercalate ", " (Prelude.map (show . evidenceSource) conflicts)
      logError (mkLogPayload si
          ("ambiguous overlapping evidence for " ++ headText
              ++ maybe "" (" as " ++) mTag ++ "; previous declaration(s): "
              ++ origins ++ "\n"))
      modify (\s -> s { compilationBlocked = Just
          ("ambiguous overlapping evidence for " ++ headText) })
      pure env0
  | otherwise = do
    let methodNames = case lookupType structName env0 of
            Just (Structure structLam _) -> case body structLam of
                DeclBlock members ->
                    [lamName l | Function l <- members]
                    ++ [name v | Value v _ <- members]
                _ -> []
            _ -> [lamName l | Function l <- impls]
    let origin = if impls == [Derive] then DerivedEvidence else CanonicalEvidence
    let stableId = EM.mkSemanticId EM.InstanceIdentity Nothing si
            (mkEvidenceHeadKey structName typeArgs mTag) 0
    let evidence = EvidenceDecl stableId structName mTag typeArgs methodNames reqs origin si
    let env = addEvidenceDecl evidence env0
    -- Validate requires (basic structure existence check)
    validateRequires env reqs si
    -- Head names serve module/orphan diagnostics; structural keys serve
    -- provider identity. List(a) and List(Int) must remain distinct providers.
    let extractTypeName (Id nm) = Just nm
        extractTypeName (App (Id nm) _) = Just nm
        extractTypeName _ = Nothing
    let typeNames = [nm | Just nm <- Prelude.map extractTypeName typeArgs]
    let providerTypeNames = Prelude.map semanticTypeKey typeArgs
    -- T2.10: orphan-instance check. An instance for Structure(T1, T2, ...) is
    -- legal in the module declaring the Structure OR the module declaring one
    -- of the head type constructors. Otherwise it's an orphan. Emitted only
    -- when safeOrphan /= PolicyOff (default Off).
    stOrphan <- get
    let orphanPol = safeOrphan (currentFlags stOrphan)
    when (orphanPol /= PolicyOff) $ do
        let menv = currentModuleEnv stOrphan
            curModKey = intercalate "." (moduleName menv)
            mods = loadedModules menv
            structMod = moduleDeclaring structName mods
            typeMods = [m | t <- typeNames, Just m <- [moduleDeclaring t mods]]
            legalMods = maybe [] pure structMod ++ typeMods
            -- Also accept declarations in the *current* module (not yet added
            -- to loadedModules at processBinding time). If the structure or any
            -- head type is a name defined in this module's Environment, that
            -- counts as a local origin.
            isLocalStruct = Map.member structName (types env)
            isLocalType   = Prelude.any (\t -> Map.member t (types env)
                                           || Map.member t (constructors env)) typeNames
            isLegal = isLocalStruct
                   || isLocalType
                   || Prelude.elem curModKey legalMods
        unless isLegal $
            emitSafety orphanPol (mkLogPayload si
                ("[orphan] instance " ++ structName ++ "(" ++ intercalate ", " typeNames
                 ++ ") declared in module " ++ (if Prelude.null curModKey then "<none>" else curModKey)
                 ++ " but neither the structure nor any head type is declared here"
                 ++ (case structMod of
                      Just m  -> " (structure declared in " ++ m ++ ")"
                      Nothing -> "")
                 ++ (if Prelude.null typeMods then ""
                     else " (head types declared in " ++ intercalate ", " typeMods ++ ")")
                 ++ ".\n"))
    -- Validate requires instances exist (with type substitution from structure params)
    unless (Prelude.null typeNames) $
        validateRequiresForInstance env reqs typeNames structName si
    if Prelude.null typeNames
    then do
        let lpl = mkLogPayload si
                ("Instance declaration has no valid type argument: "
                    ++ structName ++ "\n")
        logError lpl
        pure env
    else case impls of
        [Derive] -> do
            -- Derive instance: look up algebra's derive block and expand
            case lookupType structName env of
                Just (Structure structLam structInfo) -> case structDerive structInfo of
                    [] -> do
                        logWarning (mkLogPayload si
                            ("derive instance: algebra " ++ structName
                                ++ " has no derive block\n"))
                        pure env
                    deriveExprs -> do
                        let selectedDeriveExprs = maybe deriveExprs id
                              (deriveNullarySum structName typeNames deriveExprs env si)
                        -- Register each derive function as an instance lambda
                        env' <- foldM (addInstanceFunc providerTypeNames) env selectedDeriveExprs
                        -- propagate to parent structures
                        env'' <- propagateToParent env' structName typeArgs selectedDeriveExprs si
                        pure env''
                _ -> do
                    logWarning (mkLogPayload si
                        ("derive instance: algebra " ++ structName
                            ++ " not found in environment\n"))
                    pure env
        [Intrinsic] -> do
            -- Intrinsic instance: generate placeholder lambdas for functions WITHOUT defaults.
            -- Functions with default bodies (e.g., ⊕(x,y) = combine(x,y), /(x,y) = x * recip(y))
            -- are handled by propagateDefaults which substitutes concrete types into the default body.
            -- The defaults chain will eventually bottom out at intrinsic-registered functions
            -- (e.g., inverse, combine, empty) which the bytecode VM executes via its intrinsic registry.
            case lookupType structName env of
                Just (Structure structLam _) -> case body structLam of
                    DeclBlock exs -> do
                        -- Only register intrinsic placeholders for functions without defaults
                        let noDefaultFuncs = [lamName l | Function l <- exs, body l == UNDEFINED]
                                          ++ [name v | Value v ex <- exs, ex == UNDEFINED]
                        let allFuncNames = [lamName l | Function l <- exs]
                                        ++ [name v | Value v _ <- exs]
                        let intrinsicImpls = [Function (mkLambda fn [] Intrinsic UNDEFINED) | fn <- noDefaultFuncs]
                        let env' = Prelude.foldl (\e fn ->
                                addInstanceLambda fn providerTypeNames mTag
                                    (mkLambda fn [] Intrinsic UNDEFINED) e
                                ) env noDefaultFuncs
                        -- Propagate defaults for functions WITH default bodies (⊕, <>, /, recip, etc.)
                        env'a <- propagateDefaultsWithTag typeArgs mTag env' structName
                        env'' <- propagateToParent env'a structName typeArgs intrinsicImpls si
                        pure env''
                    _ -> do
                        logWarning (mkLogPayload si
                            ("intrinsic instance: structure " ++ structName ++ " body is not a DeclBlock\n"))
                        pure env
                _ -> do
                    logWarning (mkLogPayload si
                        ("intrinsic instance: structure " ++ structName ++ " not found in environment\n"))
                    pure env
        _ -> do
            -- for each function in the instance, store a specialized lambda
            env' <- foldM (addInstanceFunc providerTypeNames) env impls
            -- validate minimal definition completeness (before default propagation)
            validateMinimalDefinition structName providerTypeNames mTag env' si
            -- propagate default methods from the structure itself
            env'a <- propagateDefaults typeArgs env' structName
            -- propagate instance functions to parent structures
            env'' <- propagateToParent env'a structName typeArgs impls si
            pure env''
    where
        candidateEvidence =
            let methodNames = case lookupType structName env0 of
                    Just (Structure structLam _) -> case body structLam of
                        DeclBlock members ->
                            [lamName l | Function l <- members]
                            ++ [name v | Value v _ <- members]
                        _ -> []
                    _ -> [lamName l | Function l <- impls]
                origin = if impls == [Derive] then DerivedEvidence else CanonicalEvidence
                stableId = EM.mkSemanticId EM.InstanceIdentity Nothing si
                    (mkEvidenceHeadKey structName typeArgs mTag) 0
            in EvidenceDecl stableId structName mTag typeArgs methodNames reqs origin si
        exactConflicts =
            [ declaration
            | declaration <- lookupEvidenceDecls structName typeArgs mTag env0
            , case evidenceOrigin declaration of
                TargetEvidence _ -> False
                _ -> True
            ]
        overlapConflicts =
            [ declaration
            | declaration <- Prelude.concat (Map.elems (evidenceDecls env0))
            , evidenceHeadsIncoherent candidateEvidence declaration
            ]
        instanceConflicts = Data.List.nubBy
            (\left right -> evidenceDeclId left == evidenceDeclId right)
            (exactConflicts ++ overlapConflicts)
        addInstanceFunc typeNms env1 (Function lam) = do
            let funcNm = lamName lam
            pure $ addInstanceLambda funcNm typeNms mTag lam env1
        -- value declarations are desugared to nullary functions by afterparse
        addInstanceFunc typeNms env1 (Value v ex) = do
            let inheritedType = specializeInstanceValueType
                    structName typeArgs (name v) env1
                valueType = if typ v == UNDEFINED
                    then maybe UNDEFINED id inheritedType
                    else typ v
                lam = (mkLambda (name v) [] ex valueType) { lamSrcInfo = si }
            pure $ addInstanceLambda (name v) typeNms mTag lam env1
        addInstanceFunc _ env1 e = do
            logWarning (mkLogPayload si
                    ("Invalid expression inside instance declaration, expected function: "
                        ++ ppr e ++ "\n"))
            pure env1

-- repr declaration: validate and register explicit conversion evidence.
processBinding (Repr userTypeExpr reprTypeExpr isDefault fns maybeInv, si) env = do
    let userTypeName = mkReprKey userTypeExpr
    let reprTypeName = mkReprKey reprTypeExpr
    let findFn fname = listToMaybe [lam | Function lam <- fns, lamName lam == fname]
    case (findFn "toRepr", findFn "fromRepr") of
        (Just toR, Just fromR) -> do
            let existing = lookupRepr userTypeName env
                duplicate = Prelude.any (\e -> reprStorageType e == reprTypeName) existing
                defaultConflict = isDefault && Prelude.any reprIsDefault existing
                contractIssues = validateReprContract userTypeExpr reprTypeExpr fns maybeInv
            if not (Prelude.null contractIssues)
              then do
                forM_ contractIssues $ \issue -> logError (mkReprLogPayload
                    (reprIssueCode issue) si "invalid representation contract"
                    (renderReprContractIssue issue ++ "\n"))
                modify (\s -> s { compilationBlocked = Just
                    ("invalid representation contract for " ++ userTypeName) })
                pure env
              else if duplicate || defaultConflict
              then do
                let reason = if duplicate
                        then "duplicate representation evidence"
                        else "multiple default representations"
                    code = if duplicate then "TLC-REPR-0002" else "TLC-REPR-0003"
                logError (mkReprLogPayload code si reason
                    (reason ++ " for " ++ userTypeName
                        ++ " as " ++ reprTypeName ++ "\n"))
                modify (\s -> s { compilationBlocked = Just
                    (reason ++ " for " ++ userTypeName) })
                pure env
              else do
                -- Compatibility wrappers remain available to the interpreter;
                -- compiled lowering selects the exact evidence key directly.
                let toKey = reprConversionKey ReprToStorage userTypeName reprTypeName
                    fromKey = reprConversionKey ReprFromStorage userTypeName reprTypeName
                    toUnique = specializeReprConversion "toRepr" toKey toR
                    fromUnique = specializeReprConversion "fromRepr" fromKey fromR
                    implParam = Var "a" (Implicit Type) UNDEFINED
                    toRBody = CaseOf [] (Function toR) si
                    toRWrapper = (mkLambda "toRepr" [implParam]
                        (PatternMatches [toRBody]) (Function toR)) { lamSrcInfo = si }
                    fromRBody = CaseOf [] (Function fromR) si
                    fromRWrapper = (mkLambda "fromRepr" [implParam]
                        (PatternMatches [fromRBody]) (Function fromR)) { lamSrcInfo = si }
                    env1 = case lookupLambda "toRepr" env of
                        Nothing -> addNamedLambda toRWrapper env
                        Just _  -> env
                    env2 = case lookupLambda "fromRepr" env1 of
                        Nothing -> addNamedLambda fromRWrapper env1
                        Just _  -> env1
                    env3 = addInstanceLambda "__repr_to"
                        [userTypeName, reprTypeName] Nothing toUnique env2
                    env4 = addInstanceLambda "__repr_from"
                        [userTypeName, reprTypeName] Nothing fromUnique env3
                    env5 = if isDefault
                              || isNothing (lookupInstanceLambda "toRepr"
                                  [userTypeName] Nothing env4)
                        then addInstanceLambda "toRepr" [userTypeName] Nothing toR env4
                        else env4
                    env6 = if isNothing (lookupInstanceLambda "fromRepr"
                                  [reprTypeName] Nothing env5)
                        then addInstanceLambda "fromRepr" [reprTypeName] Nothing fromR env5
                        else env5
                pure $ addRepr userTypeName reprTypeName isDefault
                    toUnique fromUnique maybeInv env6
        _ -> do
            logError (mkReprLogPayload "TLC-REPR-0001" si
                "incomplete representation contract"
                "repr declaration must define both toRepr and fromRepr\n")
            modify (\s -> s { compilationBlocked = Just
                ("incomplete representation contract for " ++ userTypeName) })
            pure env

-- primitive type declaration
processBinding (Primitive lam, si) env = do
    let typeName = lamName lam
    pure $ env { types = Map.insert typeName (Primitive lam) (types env) }

-- Module system declarations: processed for environment building but
-- main module resolution happens in the module loading pipeline
processBinding (ModuleDecl _, _) env = pure env  -- module declaration: tracked in loadFileQuiet
processBinding (Import path _ (Just tgt), _) env =   -- target import: store for codegen metadata resolution
    pure $ env { targetImports = (path, tgt) : targetImports env }
processBinding (Import _ _ Nothing, _) env = pure env   -- import: resolved during module loading
processBinding (Open _, _) env = pure env          -- open: resolved during module loading
processBinding (Export _ _, _) env = pure env      -- export: resolved during module loading
processBinding (PrivateDecl inner, si) env = processBinding (inner, si) env  -- private: process inner decl
processBinding (OpaqueTy lam reprTy, si) env = do
    -- Opaque type: register as a primitive type (opaque to outside, transparent inside)
    let typeName = lamName lam
    pure $ env { types = Map.insert typeName (Primitive lam) (types env) }
-- Target block: parse inner declarations and store target-qualified instances/handlers
processBinding (TargetBlock targetName decls, si) env = foldM (processTargetDecl targetName si) env decls
processBinding (TargetSwitch _, _) env = pure env   -- target switches: resolved during codegen
-- Fixity declarations: register in fixity table (already done at parse time, but needed for cache restore)
processBinding (FixityDecl assoc prec ops, _) env =
    pure $ Prelude.foldl (\e o -> addFixity o (OperatorFixity assoc prec) e) env ops

-- Effect declaration: register effect and its operations as implicit-param functions
processBinding (EffectDecl effName effParams requirements ops, si) env = do
    -- Store effect declaration
    let declaration = EffectDeclInfo effParams requirements ops
          (resumptionModeFromRequirements requirements)
    let env1 = env { effectDecls = Map.insert effName declaration (effectDecls env) }
    -- Register each operation as a top-level implicit-param function
    -- so they can be called like regular functions and resolved via CLMIAP
    let env2 = Prelude.foldl (registerEffectOp effName effParams) env1 ops
    -- Build reverse map: operation name -> effect name
    let env3 = Prelude.foldl (\e op ->
          let operation = EffectOperationId effName (lamName op)
          in e { effectOps = Map.insertWith mergeOperationIds
                    (lamName op) [operation] (effectOps e) }) env2 ops
    pure env3
  where
    mergeOperationIds new old = Data.List.nub (old ++ new)
    registerEffectOp eName eParams env0 op =
        let -- Effect type params become implicit params for CLMIAP routing.
            -- If effect has no type params, add a dummy implicit so hasImplicit = True
            -- and exprToCLM routes through CLMIAP → dispatchIOIntrinsic.
            implParams
                | not (Prelude.null eParams) = Prelude.map (\v -> v { typ = Implicit (typ v) }) eParams
                | otherwise = [Var "__eff" (Implicit Type) UNDEFINED]
            opBody = CaseOf [] (Function op) (lamSrcInfo op)
            wrapper = (mkLambda (lamName op) implParams (PatternMatches [opBody]) (Function op)) { lamSrcInfo = lamSrcInfo op }
        in addNamedLambda wrapper env0

-- Handler declaration: register handler implementations
processBinding (HandlerDecl handlerName effType isDefault hParams impls, si) env = do
    let effName = handlerEffectName effType
    let declaration = HandlerDeclInfo effType isDefault hParams impls
    let env1 = env { effectHandlers = Map.insert handlerName declaration (effectHandlers env) }
    -- If this handler is marked as default, register it as the default for its effect
    let env2 = if isDefault
               then env1 { defaultHandlers = Map.insert effName handlerName (defaultHandlers env1) }
               else env1
    -- For stateless handlers (no params), also register as instance lambdas
    -- so intrinsic dispatch can find them as fallback
    env3 <- if Prelude.null hParams
            then foldM (registerHandlerImpl effName) env2 [f | f@(Function _) <- impls]
            else pure env2
    pure env3
  where
    registerHandlerImpl eName env0 (Function lam) = do
        let funcNm = lamName lam
        pure $ addInstanceLambda funcNm [eName] Nothing lam env0
    registerHandlerImpl _ env0 _ = pure env0

processBinding (ex, si) env = do
    let lpl = mkLogPayload si
                ("Cannot add the following expression to the Environment during initial Environment Building pass:\n"
                    ++ (ppr ex) ++ "\n"
                    -- ++ (TL.unpack (pShow ex))
                    ++ "\nThe expression is parsed and stored in LTProgram, but is not in the Environment.")
    logWarning lpl
    return env

-- | Nullary sums have a complete finite derive that needs neither runtime
-- reflection nor recursive field evidence. Keeping this specialization in the
-- checked derive path also makes the generated cases visible to coverage and
-- backend lowering.
deriveNullarySum :: Name -> [Name] -> [Expr] -> Environment -> SourceInfo
                 -> Maybe [Expr]
deriveNullarySum structureName [typeName] deriveExprs env si = do
    SumType typeLam <- lookupType typeName env
    Constructors constructors <- pure (body typeLam)
    if Prelude.null constructors || Prelude.any (not . Prelude.null . params) constructors
      then Nothing
      else case structureName of
        "Eq" -> Just
          [ Function (enumEquality methodName typeName constructors
              (methodName == "==") si)
          | Function method <- deriveExprs
          , let methodName = lamName method
          , methodName `Prelude.elem` ["==", "!=", "≠"]
          ]
        "Show" -> Just
          [Function (enumShow typeName constructors si)]
        _ -> Nothing
deriveNullarySum _ _ _ _ _ = Nothing

enumEquality :: Name -> Name -> [Lambda] -> Bool -> SourceInfo -> Lambda
enumEquality methodName typeName constructors equalOnMatch si =
    let x = Var "x" (Id typeName) UNDEFINED
        y = Var "y" (Id typeName) UNDEFINED
        sameResult = Id (if equalOnMatch then "True" else "False")
        otherResult = Id (if equalOnMatch then "False" else "True")
        sameCases =
          [ CaseOf
              [ x { val = Id (lamName constructor) }
              , y { val = Id (lamName constructor) }
              ]
              sameResult si
          | constructor <- constructors
          ]
        generated = (mkLambda methodName [x, y]
          (PatternMatches (sameCases ++ [CaseOf [] otherResult si])) (Id "Bool"))
          { lamSrcInfo = si }
    in generated

enumShow :: Name -> [Lambda] -> SourceInfo -> Lambda
enumShow typeName constructors si =
    let item = Var "item" (Id typeName) UNDEFINED
        cases =
          [ CaseOf [item { val = Id (lamName constructor) }]
              (Lit (LString (lamName constructor))) si
          | constructor <- constructors
          ]
        generated = (mkLambda "show" [item] (PatternMatches cases) (Id "String"))
          { lamSrcInfo = si }
    in generated

-- | Process a declaration inside a target block.
-- Instances and handlers are stored in target-qualified maps (not in the main env).
-- Other declarations inside target blocks are silently ignored.
processTargetDecl :: Name -> SourceInfo -> Environment -> Expr -> IntState Environment
processTargetDecl targetName si env (Instance structName mTag typeArgs impls reqs) = do
    let extractTypeName (Id nm) = Just nm
        extractTypeName (App (Id nm) _) = Just nm
        extractTypeName _ = Nothing
    let headTypeNames = [nm | Just nm <- Prelude.map extractTypeName typeArgs]
    let typeNames = Prelude.map semanticTypeKey typeArgs
    let methodNames = [lamName lam | Function lam <- impls]
            ++ [name value | Value value _ <- impls]
    let stableId = EM.mkSemanticId EM.InstanceIdentity Nothing si
            (targetName ++ ":" ++ mkEvidenceHeadKey structName typeArgs mTag) 0
    let targetEvidence = EvidenceDecl stableId structName mTag typeArgs methodNames
            reqs (TargetEvidence targetName) si
    let targetConflicts =
            [ declaration
            | declaration <- Prelude.concat (Map.elems (evidenceDecls env))
            , evidenceDeclId declaration /= evidenceDeclId targetEvidence
            , evidenceOrigin declaration == TargetEvidence targetName
            , evidenceHeadsIncoherent targetEvidence declaration
                || (evidenceStructure declaration == structName
                  && evidenceTag declaration == mTag
                  && evidenceTypeArgs declaration == typeArgs)
            ]
    if Prelude.null headTypeNames
    then do
        logWarning (mkLogPayload si
            ("Target " ++ targetName ++ ": instance has no valid type argument: " ++ structName ++ "\n"))
        pure env
    else if not (Prelude.null targetConflicts)
    then do
        logError (mkLogPayload si
            ("ambiguous target evidence for " ++ targetName ++ ": "
              ++ evidenceHeadText targetEvidence ++ "\n"))
        modify (\state -> state { compilationBlocked = Just
            ("ambiguous target evidence for " ++ evidenceHeadText targetEvidence) })
        pure env
    else case resolveEvidence structName typeArgs mTag env of
        EvidenceMissing -> do
            logError (mkLogPayload si
                ("target evidence does not refine a canonical declaration: "
                  ++ evidenceHeadText targetEvidence ++ "\n"))
            modify (\state -> state { compilationBlocked = Just
                ("target evidence without canonical declaration: "
                  ++ evidenceHeadText targetEvidence) })
            pure env
        EvidenceAmbiguous candidates -> do
            logError (mkLogPayload si
                ("target evidence has an ambiguous canonical declaration: "
                  ++ evidenceHeadText targetEvidence ++ "; candidates: "
                  ++ intercalate ", "
                    (Prelude.map (evidenceHeadText . matchedEvidence) candidates)
                  ++ "\n"))
            modify (\state -> state { compilationBlocked = Just
                ("ambiguous canonical evidence for target refinement: "
                  ++ evidenceHeadText targetEvidence) })
            pure env
        EvidenceResolved _ -> do
            let envWithEvidence = addEvidenceDecl targetEvidence env
            foldM (addTargetInstanceFunc targetName structName typeArgs typeNames mTag si)
                envWithEvidence impls
processTargetDecl targetName _si env (HandlerDecl handlerName effectType _isDefault hParams impls) = do
    pure $ addTargetHandler targetName handlerName
      (handlerEffectName effectType, hParams, impls) env
processTargetDecl targetName _si env (ExternFunc funcName funcParams retType spec) = do
    pure $ addTargetExtern targetName funcName (funcParams, retType, spec) env
processTargetDecl targetName si env expr = do
    logWarning (mkLogPayload si
        ("Target " ++ targetName ++ ": unsupported declaration inside target block: " ++ ppr expr ++ "\n"))
    pure env

-- | Add a function/value from a target block instance to target-qualified storage.
addTargetInstanceFunc :: Name -> Name -> [Expr] -> [Name] -> Maybe Name -> SourceInfo
                      -> Environment -> Expr -> IntState Environment
addTargetInstanceFunc targetName _structName _typeArgs typeNames mTag _si env (Function lam) =
    pure $ addTargetInstance targetName (lamName lam) typeNames mTag lam env
addTargetInstanceFunc targetName structName typeArgs typeNames mTag si env (Value v ex) =
    let inheritedType = specializeInstanceValueType
            structName typeArgs (name v) env
        valueType = if typ v == UNDEFINED
            then maybe UNDEFINED id inheritedType
            else typ v
        lam = (mkLambda (name v) [] ex valueType) { lamSrcInfo = si }
    in pure $ addTargetInstance targetName (name v) typeNames mTag lam env
addTargetInstanceFunc targetName _structName _typeArgs _typeNames _mTag si env expr = do
    logWarning (mkLogPayload si
        ("Target " ++ targetName ++ ": invalid expression inside instance, expected function: " ++ ppr expr ++ "\n"))
    pure env

-- Generate algebra instance from class methods for the implements clause
generateClassAlgebraInstance :: Name -> [(Name, Lambda)] -> SourceInfo -> Environment -> Name -> IntState Environment
generateClassAlgebraInstance className ownMethods si env algebraName = do
    case lookupType algebraName env of
        Just (Structure structLam structInfo) -> do
            -- Get algebra function names
            let algebraFuncNames = case body structLam of
                    DeclBlock exs -> [lamName l | Function l <- exs]
                                  ++ [name v | Value v _ <- exs]
                    _ -> []
            -- Find matching methods from class body
            let matchedImpls = [(fn, l) | fn <- algebraFuncNames
                                        , (mn, l) <- ownMethods
                                        , mn == fn]
            if not (Prelude.null matchedImpls)
            then do
                let typeArgs = [Id className]
                    stableId = EM.mkSemanticId EM.InstanceIdentity Nothing si
                        (mkEvidenceHeadKey algebraName typeArgs Nothing) 0
                    evidence = EvidenceDecl stableId algebraName Nothing typeArgs
                        algebraFuncNames [] CanonicalEvidence si
                    conflicts =
                        [ declaration
                        | declaration <- Prelude.concat (Map.elems (evidenceDecls env))
                        , evidenceHeadsIncoherent evidence declaration
                        , evidenceDeclId evidence /= evidenceDeclId declaration
                        ]
                unless (Prelude.null conflicts) $ do
                    logError (mkLogPayload si
                        ("ambiguous class evidence for " ++ algebraName ++ "("
                            ++ className ++ ")\n"))
                    modify (\s -> s { compilationBlocked = Just
                        ("ambiguous class evidence for " ++ algebraName
                            ++ "(" ++ className ++ ")") })
                -- Register each matched method as an instance lambda
                let envWithEvidence = if Prelude.null conflicts
                        then addEvidenceDecl evidence env
                        else env
                    env' = Prelude.foldl (\e (fn, l) ->
                        addInstanceLambda fn [className] Nothing l e
                        ) envWithEvidence matchedImpls
                -- Propagate to parent structures and compose morphisms
                let implExprs = [Function l | (_, l) <- matchedImpls]
                env'' <- propagateToParent env' algebraName [Id className] implExprs si
                pure env''
            else case structDerive structInfo of
                [] -> do
                    logWarning (mkLogPayload si
                        ("class " ++ className ++ " implements " ++ algebraName
                            ++ " but has no matching methods and no derive block\n"))
                    pure env
                deriveExprs -> do
                    -- Fall back to auto-derive
                    let env' = Prelude.foldl (\e expr -> case expr of
                            Function l -> addInstanceLambda (lamName l) [className] Nothing l e
                            _ -> e
                            ) env deriveExprs
                    env'' <- propagateToParent env' algebraName [Id className] deriveExprs si
                    pure env''
        _ -> do
            logWarning (mkLogPayload si
                ("class " ++ className ++ " implements " ++ algebraName
                    ++ " but algebra not found in environment\n"))
            pure env

-- The pass itself
buildEnvPass :: IntState ()
buildEnvPass = buildPrimitivePass >> get >>= pure . parsedModule >>= mapM_ buildEnvironmentM

-- No legacy primitive bindings needed — all primitives use the intrinsic system now
buildPrimitivePass :: IntState ()
buildPrimitivePass = pure ()

-- Extract structure name from a structure reference (Id "Eq" or App (Id "Eq") [Id "a"])
extractStructRefName :: Expr -> Name
extractStructRefName (NamedRef e _) = extractStructRefName e
extractStructRefName (Id nm)       = nm
extractStructRefName (App (Id nm) _) = nm
extractStructRefName _             = ""

-- Extract the optional tag from a NamedRef (e.g., Semigroup(a) as Additive → Just "Additive")
extractNamedRefTag :: Expr -> Maybe Name
extractNamedRefTag (NamedRef _ tag) = Just tag
extractNamedRefTag _                = Nothing

-- Resolve extends: inherit parent functions and laws into child structure
resolveExtends :: Environment -> Lambda -> [Expr] -> SourceInfo -> IntState Lambda
resolveExtends _   lam [] _ = pure lam
resolveExtends env lam extends si = do
    -- Step 2: Validate extends-reference arguments are valid child parameters
    let childParamNames = [name v | v <- params lam]
    mapM_ (validateExtendsArgs childParamNames) extends
    parentMembers <- Prelude.concat <$> mapM getParentMembers extends
    case body lam of
        DeclBlock childMembers -> do
            -- Only add parent members that child doesn't override
            let childNames = [lamName l | Function l <- childMembers]
                            ++ [lamName l | Law l _ <- childMembers]
                            ++ [name v | Value v _ <- childMembers]
            let newMembers = Prelude.filter (notOverridden childNames) parentMembers
            pure lam { body = DeclBlock (newMembers ++ childMembers) }
        _ -> pure lam
  where
    validateExtendsArgs childParamNames ref = do
        let refArgNames = extractRefArgNames ref
        let invalid = Prelude.filter (`Prelude.notElem` childParamNames) refArgNames
        unless (Prelude.null invalid) $
            logWarning (mkLogPayload si
                ("extends: unknown type params " ++ show invalid
                    ++ " in " ++ ppr ref ++ " for structure " ++ lamName lam ++ "\n"))
    extractRefArgNames (App _ args) = [n | Id n <- args]
    extractRefArgNames _ = []
    getParentMembers ref = do
        let parentName = extractStructRefName ref
        case lookupType parentName env of
            Just (Structure parentLam _) -> case body parentLam of
                DeclBlock exs -> pure exs
                _             -> pure []
            _ -> do
                logWarning (mkLogPayload si
                    ("extends: parent structure " ++ parentName ++ " not found in environment\n"))
                pure []
    notOverridden childNames (Function l) = lamName l `Prelude.notElem` childNames
    notOverridden childNames (Law l _)    = lamName l `Prelude.notElem` childNames
    notOverridden childNames (Value v _)  = name v `Prelude.notElem` childNames
    notOverridden _ _                     = True

-- When instance Child(T) is declared, also register functions for parent structures
propagateToParent :: Environment -> Name -> [Expr] -> [Expr] -> SourceInfo -> IntState Environment
propagateToParent env structName typeArgs impls si = do
    let allParentsWithTags = getAllParentsWithTags structName env
    -- filter out the structure itself from parents list
    let parents = Prelude.filter ((/= structName) . fst) allParentsWithTags
    if Prelude.null parents then pure env
    else do
        -- For each parent (with tag), for each impl function, check if function belongs to parent
        env' <- foldM (propagateOne impls) env parents
        -- Step 4: Propagate default methods from parent structures
        env'' <- foldM (propagateDefaultsTagged typeArgs) env' parents
        -- Step 3: Validate parent instances are complete
        mapM_ (\(pn, _) -> validateParentInstance env'' typeNames pn si) parents
        pure env''
  where
    typeNames = Prelude.map semanticTypeKey typeArgs
    propagateOne impls' env1 (parentName, parentTag) = do
        -- Look up the parent structure to find its function names
        case lookupType parentName env1 of
            Just (Structure parentLam _) -> case body parentLam of
                DeclBlock exs -> do
                    let parentFuncNames = [lamName l | Function l <- exs]
                                        ++ [name v | Value v _ <- exs]
                    -- For each impl that's a parent function, also add to parent (with tag)
                    foldM (addIfParent parentFuncNames parentTag) env1 impls'
                _ -> pure env1
            _ -> pure env1
    addIfParent parentFuncNames parentTag env1 (Function lam)
      | lamName lam `Prelude.elem` parentFuncNames =
          pure $ addInstanceLambda (lamName lam) typeNames parentTag lam env1
      | otherwise = pure env1
    addIfParent _ _ env1 _ = pure env1
    -- Propagate defaults with tag awareness
    propagateDefaultsTagged args env1 (parentName, parentTag) = do
        propagateDefaultsWithTag args parentTag env1 parentName

-- Propagate default methods from parent structure definitions to instances.
-- Uses fixpoint resolution: only propagate a default if all the algebra functions
-- it references are already resolved (provided by instance or by a previously resolved default).
-- This prevents infinite recursion from mutual defaults (e.g. == and != both defaulting to each other).
propagateDefaults :: [Expr] -> Environment -> Name -> IntState Environment
propagateDefaults typeArgs env1 parentName =
    propagateDefaultsWithTag typeArgs Nothing env1 parentName

-- Tag-aware version: when parent has a tag (e.g., Monoid as Additive), use it in instance keys
propagateDefaultsWithTag :: [Expr] -> Maybe Name -> Environment -> Name -> IntState Environment
propagateDefaultsWithTag typeArgs mTag env1 parentName = do
    let typeNames = Prelude.map semanticTypeKey typeArgs
    case lookupType parentName env1 of
        Just (Structure parentLam _) -> case body parentLam of
            DeclBlock exs -> do
                -- Build type substitution: map structure type params to concrete instance types
                -- e.g., for `structure Semigroup(a:Type)` with `instance Semigroup(Str)`:
                --   implicitParams = [a], typeNames = ["Str"] → subst = {a → Id "Str"}
                let implicitParams = Prelude.filter isImplicitVar (params parentLam)
                    typeSubst = Map.fromList $ Prelude.zip
                        (Prelude.map name implicitParams)
                        typeArgs
                let allFuncs = [(lamName l, l) | Function l <- exs]
                        ++ [(name v, mkLambda (name v) [] ex (typ v)) | Value v ex <- exs]
                let allFuncNames = Set.fromList [n | (n, _) <- allFuncs]
                -- Functions with defaults: name -> (lambda, set of algebra functions referenced in default body)
                let withDefaults = [(n, l, Set.fromList (Prelude.filter (`Set.member` allFuncNames) (collectIdRefs (body l))))
                                   | (n, l) <- allFuncs, body l /= UNDEFINED]
                -- Start with functions already provided by the instance.
                -- Check both the exact tag AND any tagged version — a function like
                -- `recip` may be registered as `recip\0Float64\0@Multiplicative` while
                -- we're propagating defaults for an untagged `Floating(Float64)`.
                let isProvided n = not (isNothing (lookupInstanceLambda n typeNames mTag env1))
                                || not (isNothing (lookupInstanceLambdaAnyTag n typeNames env1))
                let provided = Set.fromList [n | (n, _) <- allFuncs, isProvided n]
                -- Fixpoint: repeatedly resolve defaults whose deps are all provided
                let (finalProvided, resolvedDefaults) = fixpointResolve provided withDefaults
                -- Register resolved defaults with type params substituted
                env2 <- foldM (\e (fn, defLam) ->
                    if isNothing (lookupInstanceLambda fn typeNames mTag e)
                    then let defLam' = substDefaultLambda typeSubst defLam
                         in pure $ addInstanceLambda fn typeNames mTag defLam' e
                    else pure e
                    ) env1 resolvedDefaults
                pure env2
            _ -> pure env1
        _ -> pure env1

-- | Substitute type variables in a default method lambda's params, body, and return type.
-- E.g., for default `⊕(x:a, y:a):a = combine(x,y)` with subst {a → Str}:
--   → `⊕(x:Str, y:Str):Str = combine(x,y)`
substDefaultLambda :: HashMap Name Expr -> Lambda -> Lambda
substDefaultLambda subst lam
    | Map.null subst = lam
    | otherwise = lam
        { params = Prelude.map substVar (params lam)
        , body = substExprTypes subst (body lam)
        , lamType = substExprTypes subst (lamType lam)
        }
  where
    substVar v = v { typ = substExprTypes subst (typ v) }

-- | Resolve an instance value's type from the matching, already-expanded
-- structure member. This uses the same type substitution as default methods,
-- so inherited values work for both simple and parameterized instance heads.
specializeInstanceValueType :: Name -> [Expr] -> Name -> Environment -> Maybe Expr
specializeInstanceValueType structureName typeArgs valueName env = do
    Structure structureLambda _ <- lookupType structureName env
    members <- case body structureLambda of
        DeclBlock expressions -> Just expressions
        _ -> Nothing
    signature <- listToMaybe
        [ member
        | member <- members
        , case member of
            Function lambda -> lamName lambda == valueName
            Value value _ -> name value == valueName
            _ -> False
        ]
    let implicitParams = Prelude.filter isImplicitVar (params structureLambda)
        substitution = Map.fromList $ Prelude.zip
            (Prelude.map name implicitParams) typeArgs
        signatureLambda = case signature of
            Function lambda -> lambda
            Value value expression ->
                mkLambda (name value) [] expression (typ value)
            _ -> mkLambda valueName [] UNDEFINED UNDEFINED
    pure $ lamType (substDefaultLambda substitution signatureLambda)

-- | Substitute type variable references in type positions throughout an expression.
substExprTypes :: HashMap Name Expr -> Expr -> Expr
substExprTypes subst = go
  where
    go (Id n) = case Map.lookup n subst of
        Just t  -> t
        Nothing -> Id n
    go (Typed e t) = Typed (go e) (substInType t)
    go (App f args) = App (go f) (Prelude.map go args)
    go (Function lam) = Function $ lam
        { body = go (body lam)
        , params = Prelude.map (\v -> v { typ = substInType (typ v) }) (params lam)
        , lamType = substInType (lamType lam)
        }
    go (LetIn binds bodyExpr) =
        LetIn (Prelude.map (\(v, e) -> (v { typ = substInType (typ v) }, go e)) binds) (go bodyExpr)
    go (ExpandedCase checks bodyExpr si) =
        ExpandedCase (Prelude.map goPC checks) (go bodyExpr) si
    go (CaseOf cv ex si) =
        CaseOf (Prelude.map (\v -> v { typ = substInType (typ v), val = go (val v) }) cv) (go ex) si
    go (PatternMatches cases) = PatternMatches (Prelude.map go cases)
    go (ConTuple ct args) = ConTuple ct (Prelude.map go args)
    go (NTuple fields) = NTuple (Prelude.map (\(mn, e) -> (mn, go e)) fields)
    go (Telescope fields) = Telescope (Prelude.map (\(mn, fieldTy) -> (mn, substInType fieldTy)) fields)
    go (ActionBlock stmts) = ActionBlock (Prelude.map goAS stmts)
    go (IfThenElse c t e) = IfThenElse (go c) (go t) (go e)
    go (BinaryOp op l r) = BinaryOp op (go l) (go r)
    go (RecFieldAccess ac e) = RecFieldAccess ac (go e)
    go (ReprCast e t) = ReprCast (go e) (substInType t)
    go (SubtypeCoerce e fromTy toTy) =
        SubtypeCoerce (go e) (substInType fromTy) (substInType toTy)
    go (LevelConstrained cs e) = LevelConstrained cs (go e)
    go (ArrayLit es) = ArrayLit (Prelude.map go es)
    go (Pi mn a b) = Pi mn (substInType a) (substInType b)
    go (Implicit e) = Implicit (substInType e)
    go e = e

    goPC (PatternGuard pc e) = PatternGuard pc (go e)
    goPC other = other

    goAS (ActionExpr e) = ActionExpr (go e)
    goAS (ActionBind n e) = ActionBind n (go e)
    goAS (ActionLet n e) = ActionLet n (go e)

    -- Substitute only in type-position expressions (same logic, just clearer name)
    substInType (Id n) = case Map.lookup n subst of
        Just t  -> t
        Nothing -> Id n
    substInType (App f args) = App (substInType f) (Prelude.map substInType args)
    substInType (Pi mn a b) = Pi mn (substInType a) (substInType b)
    substInType (Telescope fields) = Telescope (Prelude.map (\(mn, fieldTy) -> (mn, substInType fieldTy)) fields)
    substInType (Implicit e) = Implicit (substInType e)
    substInType e = e

-- Fixpoint resolution for default methods.
-- Returns (set of all resolved names, list of (name, lambda) defaults that were resolved)
-- Phase 1: iteratively resolve defaults whose deps are all already resolved.
-- Phase 2: any remaining defaults that only depend on OTHER defaults (even cyclically)
--   are self-sufficient and get resolved together. Only truly unresolvable: functions
--   with no default that aren't provided by the instance.
fixpointResolve :: Set.HashSet Name -> [(Name, Lambda, Set.HashSet Name)] -> (Set.HashSet Name, [(Name, Lambda)])
fixpointResolve provided defaults =
    let (resolved1, acc1, remaining1) = iterResolve provided [] defaults
        -- Phase 2: remaining all have defaults (by construction). If they only depend
        -- on each other (all deps are within the remaining set), resolve them all.
        remainingNames = Set.fromList [n | (n, _, _) <- remaining1]
        selfSufficient = [item | item@(_, _, deps) <- remaining1,
                          Set.isSubsetOf deps (Set.union resolved1 remainingNames)]
        finalResolved = Prelude.foldl (\s (n, _, _) -> Set.insert n s) resolved1 selfSufficient
        finalAcc = acc1 ++ [(n, l) | (n, l, _) <- selfSufficient]
    in (finalResolved, finalAcc)
  where
    iterResolve resolved acc remaining =
        let (nowResolved, stillRemaining) = Data.List.partition
                (\(_, _, deps) -> Set.isSubsetOf deps resolved) remaining
        in if Prelude.null nowResolved
           then (resolved, acc, stillRemaining)
           else let newResolved = Prelude.foldl (\s (n, _, _) -> Set.insert n s) resolved nowResolved
                    newAcc = acc ++ [(n, l) | (n, l, _) <- nowResolved]
                in iterResolve newResolved newAcc stillRemaining

-- Validate that an instance provides a minimal complete definition.
-- Two categories of warnings:
--   1. Functions with NO default and not provided → error (definitely incomplete)
--   2. Mutual-default cycles where instance provides NONE from the cycle → warning
--      (might infinite-loop; provide at least one to be safe)
-- Functions with defaults that have all deps resolved (including self-sufficient groups) are fine.
validateMinimalDefinition :: Name -> [Name] -> Maybe Name -> Environment -> SourceInfo -> IntState ()
validateMinimalDefinition structName typeNames mTag env si = do
    case lookupType structName env of
        Just (Structure structLam _) -> case body structLam of
            DeclBlock exs -> do
                let rawFuncs = [(lamName l, l) | Function l <- exs]
                        ++ [(name v, mkLambda (name v) [] ex (typ v)) | Value v ex <- exs]
                -- Deduplicate: when a function appears twice (declaration + default),
                -- keep the entry with the non-UNDEFINED body (the default implementation).
                let allFuncs = Map.toList $ Prelude.foldl (\m (n, l) ->
                        case Map.lookup n m of
                            Just existing | body existing /= UNDEFINED -> m  -- keep existing default
                            _ -> Map.insert n l m
                        ) Map.empty rawFuncs
                let allFuncNames = Set.fromList [n | (n, _) <- allFuncs]
                -- Functions NOT provided by the instance (before default propagation)
                let instanceProvided = Set.fromList [n | (n, _) <- allFuncs,
                        not (isNothing (lookupInstanceLambda n typeNames mTag env))]
                -- 1. Functions with no default that the instance didn't provide
                let noDefault = [n | (n, l) <- allFuncs,
                        body l == UNDEFINED, not (Set.member n instanceProvided)]
                -- 2. Find mutual-default cycles where instance provides NONE
                -- Build dep graph for defaults among non-provided functions
                let notProvided = [(n, l) | (n, l) <- allFuncs,
                        body l /= UNDEFINED, not (Set.member n instanceProvided)]
                let notProvidedNames = Set.fromList [n | (n, _) <- notProvided]
                -- For each not-provided default, find ALL algebra deps
                let deps = [(n, Set.fromList (Prelude.filter (`Set.member` allFuncNames) (collectIdRefs (body l))))
                           | (n, l) <- notProvided]
                let depsMap = Map.fromList deps
                -- Find true mutual cycles via transitive reachability analysis.
                -- A function is safe if its transitive dep chain reaches a function
                -- outside notProvidedNames (a provided method or a no-default core method).
                -- Only warn about functions whose ENTIRE transitive closure stays
                -- within notProvidedNames (true cycle with no escape).
                let reachesProvided n = go Set.empty n
                      where
                        go visited node
                          | Set.member node visited = False  -- cycle, no escape found
                          | otherwise =
                              let nodeDeps = maybe Set.empty id (Map.lookup node depsMap)
                                  -- Any dep outside notProvidedNames means escape to provided
                                  escapes = Set.difference nodeDeps notProvidedNames
                              in if not (Set.null escapes) then True
                                 else Prelude.any (go (Set.insert node visited))
                                      (Set.toList (Set.intersection nodeDeps notProvidedNames))
                let tightCycle = [n | (n, ds) <- deps,
                        not (Set.null ds),
                        -- Don't warn about self-recursion only
                        not (Set.isSubsetOf ds (Set.singleton n)),
                        -- Only warn if NO transitive path reaches a provided function
                        not (reachesProvided n)]
                let typeStr = intercalate ", " typeNames
                -- Only emit warnings if there are actual issues
                unless (Prelude.null noDefault) $
                    logWarning (mkLogPayload si $
                        "Instance " ++ structName ++ "(" ++ typeStr ++ ") is incomplete:\n"
                        ++ "  required (no default): " ++ intercalate ", " noDefault ++ "\n")
                unless (Prelude.null tightCycle) $
                    logWarning (mkLogPayload si $
                        "Instance " ++ structName ++ "(" ++ typeStr ++ "): mutual defaults — "
                        ++ "consider providing at least one of: " ++ intercalate ", " tightCycle ++ "\n")
            _ -> pure ()
        _ -> pure ()

-- Validate that a parent instance has all required functions
validateParentInstance :: Environment -> [Name] -> Name -> SourceInfo -> IntState ()
validateParentInstance env typeNames parentName si = do
    case lookupType parentName env of
        Just (Structure parentLam _) -> case body parentLam of
            DeclBlock exs -> do
                let funcNames = [lamName l | Function l <- exs]
                                ++ [name v | Value v _ <- exs]
                let missing = Prelude.filter (\fn -> isNothing (lookupInstanceLambda fn typeNames Nothing env)) funcNames
                unless (Prelude.null missing) $
                    logWarning (mkLogPayload si
                        ("instance " ++ parentName ++ "(" ++ intercalate ", " typeNames
                            ++ ") incomplete: missing " ++ show missing ++ "\n"))
            _ -> pure ()
        _ -> pure ()

-- Validate that required structures exist in the environment
validateRequires :: Environment -> [Expr] -> SourceInfo -> IntState ()
validateRequires _   []   _  = pure ()
validateRequires env reqs si = mapM_ checkReq reqs
  where
    checkReq ref = do
        let reqName = extractStructRefName ref
        case lookupType reqName env of
            Just (Structure _ _) -> pure ()
            _ -> logWarning (mkLogPayload si
                    ("requires: structure " ++ reqName ++ " not found in environment\n"))

-- Validate requires constraints for instance declarations.
-- Checks that required structure instances actually exist for the concrete types.
-- Also checks the parent structure's requires constraints (substituting type params).
validateRequiresForInstance :: Environment -> [Expr] -> [Name] -> String -> SourceInfo -> IntState ()
validateRequiresForInstance env reqs typeNames structName si = do
    -- 1. Check explicit requires on the instance itself
    mapM_ (checkRequiredInstance env typeNames) reqs
    -- 2. Check the parent structure's requires (with type param substitution)
    case lookupType structName env of
        Just (Structure structLam sinfo) -> do
            let structParamNames = [name v | v <- params structLam]
            let subst = Prelude.zip structParamNames typeNames
            mapM_ (checkRequiredInstanceSubst env subst) (structRequires sinfo)
        _ -> pure ()
  where
    -- Check a requires constraint that already has concrete types
    checkRequiredInstance env' tNames ref = do
        let reqStructName = extractStructRefName ref
        let reqTypeArgs = extractStructRefArgs ref
        -- Only check if all type args are concrete (start with uppercase)
        let concreteArgs = [nm | Id nm <- reqTypeArgs, not (Prelude.null nm), nm `headIsUpper` True]
                        ++ [nm | App (Id nm) _ <- reqTypeArgs, not (Prelude.null nm), nm `headIsUpper` True]
        -- Try to resolve type args: substitute from instance types if they're variables
        let resolvedArgs = if Prelude.null reqTypeArgs then tNames
                          else [resolveArg nm | nm <- [extractArgName a | a <- reqTypeArgs]]
        let concreteResolved = Prelude.filter (\nm -> not (Prelude.null nm) && headIsUpper' nm) resolvedArgs
        unless (Prelude.null concreteResolved) $
            checkInstanceExists env' reqStructName concreteResolved
    -- Check a requires constraint with type variable substitution
    checkRequiredInstanceSubst env' subst ref = do
        let reqStructName = extractStructRefName ref
        let reqTypeArgs = extractStructRefArgs ref
        let resolvedArgs = [substName subst (extractArgName a) | a <- reqTypeArgs]
        let concreteResolved = Prelude.filter (\nm -> not (Prelude.null nm) && headIsUpper' nm) resolvedArgs
        unless (Prelude.null concreteResolved) $
            checkInstanceExists env' reqStructName concreteResolved
    -- Look up the required structure, find a representative function, check instance exists
    checkInstanceExists env' reqStructName reqTypes = do
        case lookupType reqStructName env' of
            Just (Structure structLam _) -> case body structLam of
                DeclBlock exs -> do
                    let funcNames = [lamName l | Function l <- exs]
                                 ++ [name v | Value v _ <- exs]
                    case funcNames of
                        (fn:_) -> case lookupInstanceLambda fn reqTypes Nothing env' of
                            Just _ -> pure ()
                            Nothing -> logWarning (mkLogPayload si
                                ("requires: instance " ++ reqStructName ++ "("
                                    ++ intercalate ", " reqTypes
                                    ++ ") not found (needed by " ++ structName ++ ")\n"))
                        [] -> pure ()  -- structure has no functions, nothing to check
                _ -> pure ()
            _ -> pure ()
    -- Extract argument name from a requires expression
    extractArgName (Id nm) = nm
    extractArgName (App (Id nm) _) = nm
    extractArgName _ = ""
    -- Substitute type variable name using the param→concrete mapping
    substName subst nm = case Prelude.lookup nm subst of
        Just concrete -> concrete
        Nothing -> nm  -- not a type variable, keep as-is
    -- Resolve a requires arg name against instance types (for simple cases)
    resolveArg nm = nm
    -- Check if name starts with uppercase
    headIsUpper' nm = not (Prelude.null nm) && Prelude.head nm >= 'A' && Prelude.head nm <= 'Z'
    headIsUpper nm _ = headIsUpper' nm

-- Extract type arguments from a structure reference expression
extractStructRefArgs :: Expr -> [Expr]
extractStructRefArgs (App (Id _) args) = args
extractStructRefArgs _ = []

--------------------------------------------------------------------------------
-- PASS 1.5: Record Desugaring
-- Runs after environment building (Pass 1), before case optimization (Pass 2).
-- Converts RecordConstruct, RecordUpdate, RecordPattern into core forms.
--------------------------------------------------------------------------------

recordDesugarPass :: IntState ()
recordDesugarPass = do
    s <- get
    let env = currentEnvironment s
    -- Desugar in parsed module
    let mod' = Prelude.map (\(e, si) -> (desugarRecordExpr env e, si)) (parsedModule s)
    -- Desugar in topLambdas and instanceLambdas, invalidating elaborated caches
    let env' = transformRawLambdaMaps (desugarRecordLambda env) env
    put s { parsedModule = mod', currentEnvironment = env' }
    verboseLog $ "  Pass 1.5: record desugaring complete"

desugarRecordLambda :: Environment -> Lambda -> Lambda
desugarRecordLambda env lam = lam { body = desugarRecordExpr env (body lam) }

desugarRecordExpr :: Environment -> Expr -> Expr
desugarRecordExpr env expr = f $ traverseExprDeep f expr
  where

    f (RecordConstruct consName fields) =
        case lookupConstructor consName env of
            Just (cons, _i) ->
                let paramNames = Prelude.map name (params cons)
                    reordered = Prelude.map (\pn -> case Prelude.lookup pn fields of
                        Just e  -> e
                        Nothing -> ERROR $ "Missing field " ++ pn ++ " in " ++ consName ++ " construction"
                        ) paramNames
                in App (Id consName) reordered
            Nothing -> ERROR $ "Constructor " ++ consName ++ " not found for record construction"

    f (RecordUpdate inner updFields) =
        case inferConstructorName env inner updFields of
            Just (consName, cons) ->
                let paramNames = Prelude.map name (params cons)
                    args = Prelude.map (\pn -> case Prelude.lookup pn updFields of
                        Just e  -> e
                        Nothing -> RecFieldAccess (pn, -1) inner
                        ) paramNames
                in App (Id consName) args
            Nothing -> ERROR "Cannot infer constructor for record update"

    f (RecordPattern consName fields) =
        case lookupConstructor consName env of
            Just (cons, _i) ->
                let paramNames = Prelude.map name (params cons)
                    pats = Prelude.map (\pn -> case Prelude.lookup pn fields of
                        Just p  -> p
                        Nothing -> Id "_"  -- wildcard for unspecified fields
                        ) paramNames
                in App (Id consName) pats
            Nothing -> ERROR $ "Constructor " ++ consName ++ " not found for record pattern"

    f e = e

-- Infer constructor name from an expression (for record update)
inferConstructorName :: Environment -> Expr -> [(Name, Expr)] -> Maybe (Name, Lambda)
inferConstructorName env (App (Id nm) _) _ =
    case lookupConstructor nm env of
        Just (cons, _) -> Just (nm, cons)
        Nothing -> Nothing
inferConstructorName env (Id nm) updFields =
    case lookupConstructor nm env of
        Just (cons, _) -> Just (nm, cons)
        Nothing ->
            -- nm is a variable, try to find constructor by update field names
            let fieldNames = Prelude.map fst updFields
            in findConstructorByFields env fieldNames
inferConstructorName env _ updFields =
    let fieldNames = Prelude.map fst updFields
    in findConstructorByFields env fieldNames

-- Find a constructor that has all the given field names
findConstructorByFields :: Environment -> [Name] -> Maybe (Name, Lambda)
findConstructorByFields env fieldNames =
    let allCons = Map.toList (constructors env)
        matches = [(consNm, lam) | (consNm, (lam, _)) <- allCons,
                    let pNames = Prelude.map name (params lam),
                    Prelude.all (`Prelude.elem` pNames) fieldNames]
    in case matches of
        [(consNm, lam)] -> Just (consNm, lam)  -- unique match
        _ -> Nothing  -- ambiguous or no match

-- Resolve a field name to its index in a constructor's params
-- Searches all constructors in the environment
resolveFieldIndex :: Environment -> Name -> Maybe (Name, Int)
resolveFieldIndex env fieldName =
    let allCons = Map.toList (constructors env)
        findField [] = Nothing
        findField ((consName, (lam, _)):rest) =
            case findFieldInParams 0 (params lam) of
                Just idx -> Just (consName, idx)
                Nothing  -> findField rest
        findFieldInParams _ [] = Nothing
        findFieldInParams i (v:vs)
            | name v == fieldName = Just i
            | otherwise = findFieldInParams (i+1) vs
    in findField allCons

-- Pass 2 (Case Optimization) is in src/CaseOptimization.hs

--------------------------------------------------------------------------------
-- PASS 3: Type checking
--------------------------------------------------------------------------------

--------------------------------------------------------------------------------
-- PASS 4: Further optimizations
--------------------------------------------------------------------------------

--------------------------------------------------------------------------------
-- PASS 5: Conversion to CLM
--------------------------------------------------------------------------------
lamToCLMPass :: IntState()
lamToCLMPass = do
    s <- get
    let env = currentEnvironment s
    -- Phase 3.3: Use raw lambdas for CLM conversion (they have resolved metas
    -- from Phase 1.2). Elab lambdas have Typed wrappers that would create extra
    -- CLMTYPED nodes, which can interfere with pure evaluation in normalizeTy.
    let lambdas = topLambdas env
    let clms = Map.mapWithKey (\n l -> lambdaToCLMLambda env l) lambdas
    -- also convert instance lambdas to CLM
    let instLams = instanceLambdas env
    let clmInsts = Map.mapWithKey (\n l -> lambdaToCLMLambda env l) instLams
    -- Type-directed dispatch: wrap CLMIAP bodies with CLMTYPED for user functions
    -- that have a concrete return type. Only for topLambdas, not instanceLambdas.
    let clms' = Map.mapWithKey (\n clm -> maybeAddTypeHint env n clm) clms
    let env' = env { clmLambdas = clms', clmInstances = clmInsts }
    let s' = s {currentEnvironment = env'}
    put s'
    verboseLog $ "  Pass 4: converted " ++ show (Map.size clms') ++ " lambdas, "
        ++ show (Map.size clmInsts) ++ " instances to CLM"

-- | Wrap CLM body with CLMTYPED if the body is CLMIAP and the lambda has a
-- concrete return type. This enables type-directed dispatch at runtime.
-- Only applied to user functions (not structure/instance dispatch templates).
maybeAddTypeHint :: Environment -> Name -> CLMLam -> CLMLam
maybeAddTypeHint env lamName clm =
    case Map.lookup lamName (topLambdas env) of
        Just lam | not (hasImplicit lam) ->
            let retTy = lamType lam
                clmRetTy = exprToCLM env retTy
            in if isConcreteRetType clmRetTy
               then wrapClmBody clm clmRetTy
               else clm
        _ -> clm

-- | Check if a CLM return type expression is concrete (useful for dispatch)
isConcreteRetType :: CLMExpr -> Bool
isConcreteRetType (CLMID name) = not (Prelude.null name) && Prelude.head name >= 'A' && Prelude.head name <= 'Z'
isConcreteRetType (CLMAPP (CLMID name) _) = not (Prelude.null name) && Prelude.head name >= 'A' && Prelude.head name <= 'Z'
isConcreteRetType (CLMU _) = True
isConcreteRetType _ = False

-- | Wrap the body of a CLMLam with CLMTYPED if it's a CLMIAP
wrapClmBody :: CLMLam -> CLMExpr -> CLMLam
-- Wrap all CLMLam bodies that have CLMIAP
wrapClmBody (CLMLam vs bdy@(CLMIAP _ _)) retTy = CLMLam vs (CLMTYPED bdy retTy)
wrapClmBody clm _ = clm
    

varToCLMVar e scope v = (name v, exprToCLM' e scope (val v))

varsToCLMVars e scope vs = Prelude.map (varToCLMVar e scope)
    (Prelude.filter isRuntimeVar vs)

patternCheckToCLM :: Environment -> Set.HashSet Name -> Expr -> CLMPatternCheck
patternCheckToCLM e scope (PatternGuard (PCheckTag ct) ex) = CLMCheckTag ct (exprToCLM' e scope ex)
patternCheckToCLM e scope (PatternGuard (PCheckLit lit) ex) = CLMCheckLit lit (exprToCLM' e scope ex)
patternCheckToCLM e _ ex = CLMCheckTag (ConsTag "ERROR" (-1)) (CLMERR ("Invalid pattern check: " ++ show ex) SourceInteractive)

-- | Convert a CaseOf Var (raw pattern match variable) to CLM pattern checks.
-- CaseOf [Var nm _ (Id consName)] body → check nm has tag consName
-- CaseOf [Var nm _ (Lit lit)] body → check nm equals lit
-- CaseOf [Var nm _ (App (Id cons) fields)] body → check tag + bind fields
varToCLMChecks :: Environment -> Set.HashSet Name -> Var -> [CLMPatternCheck]
varToCLMChecks env scope (Var nm _ val) = case val of
    -- Constructor match: case nm of ConsName
    Id consName -> case lookupConstructor consName env of
        Just (_cons, tagIdx) -> [CLMCheckTag (ConsTag consName tagIdx) (CLMID nm)]
        Nothing -> []  -- variable binding, no check needed
    -- Constructor with fields: case nm of Cons(a, b)
    App (Id consName) _fields -> case lookupConstructor consName env of
        Just (_cons, tagIdx) -> [CLMCheckTag (ConsTag consName tagIdx) (CLMID nm)]
        Nothing -> []
    -- Literal match: case nm of 42
    Lit lit -> [CLMCheckLit lit (CLMID nm)]
    -- Wildcard/variable binding: no check
    _ -> []

-- | Public API: convert Surface Expr to CLM with empty local scope.
exprToCLM :: Environment -> Expr -> CLMExpr
exprToCLM env = exprToCLM' env Set.empty

-- | Check if a name shadows a global implicit-param function.
-- Returns the shadowed global name for warning purposes.
checkShadowing :: Environment -> Name -> Maybe Name
checkShadowing env n = case lookupLambda n env of
    Just fun | hasImplicit fun -> Just n
    _ -> Nothing

-- | Emit a shadowing warning via trace (pure context).
warnShadow :: Name -> Name -> a -> a
warnShadow _ _ = id

-- | Collect param names and emit shadowing warnings.
scopeFromParams :: Environment -> Name -> [Var] -> Set.HashSet Name
scopeFromParams env ctx ps =
    let names = [name v | v <- ps, isRuntimeVar v]
        addName acc n = case checkShadowing env n of
            Just _  -> warnShadow ctx n (Set.insert n acc)
            Nothing -> Set.insert n acc
    in Prelude.foldl addName Set.empty names

-- | Core CLM conversion with local scope tracking.
-- The scope set contains locally-bound names (params, let-bindings, pattern vars).
-- When a name is in local scope, it is treated as a local variable reference (CLMID),
-- never as a global implicit-param dispatch (CLMIAP).
exprToCLM' :: Environment -> Set.HashSet Name -> Expr -> CLMExpr
exprToCLM' _ _ UNDEFINED = CLMEMPTY
exprToCLM' env scope (Binding v) = CLMBIND (name v) (exprToCLM' env scope $ val v)
exprToCLM' env scope (Statements exs) = CLMPROG (Prelude.map (exprToCLM' env scope) exs)
-- Let nodes may be introduced by typed elaboration after surface desugaring
-- (notably checked existential elimination). Lower them directly as nested
-- lambda applications so lexical scope and sequential binding are preserved.
exprToCLM' env scope (LetIn binds bodyExpr) = lowerLet scope binds
  where
    lowerLet currentScope [] = exprToCLM' env currentScope bodyExpr
    lowerLet currentScope ((v, rhs):rest) =
      let rhsClm = exprToCLM' env currentScope rhs
          nextScope = Set.insert (name v) currentScope
          bodyClm = lowerLet nextScope rest
          binder = (name v, exprToCLM' env currentScope (typ v))
      in CLMAPP (CLMLAM (CLMLam [binder] bodyClm)) [rhsClm]
exprToCLM' env scope (ExistentialPack _ payload _) = exprToCLM' env scope payload
exprToCLM' env scope (Unpack package _witness payloadName bodyExpr) =
    let packageClm = exprToCLM' env scope package
        bodyScope = Set.insert payloadName scope
        bodyClm = exprToCLM' env bodyScope bodyExpr
    in CLMAPP (CLMLAM (CLMLam [(payloadName, CLMEMPTY)] bodyClm)) [packageClm]
-- Elaboration annotates both callees and receivers. Canonicalize the callee
-- before recognizing constructors, methods, and super calls; otherwise a
-- method is mistaken for a function-valued field and invoked as a closure.
exprToCLM' env scope (App (Typed callee _) args) =
    exprToCLM' env scope (App callee args)
-- Checked OOP downcast. Lower to ordinary constructor cases so every backend
-- shares the same portable semantics: descendants of the requested class
-- produce Just(value), while every other runtime class produces Nothing.
exprToCLM' env scope (App (Id "downcast") [targetExpr, valueExpr]) =
    case (targetName targetExpr, lookupConstructor "Just" env,
          lookupConstructor "Nothing" env) of
        (Just className, Just (_, justTag), Just (_, nothingTag))
          | Map.member className (classDecls env) ->
              let valueName = "#$downcast_value"
                  accepted = getAllSubclasses className env
                  successCase candidate =
                    case Map.lookup candidate (classDecls env) of
                      Just cm -> CLMCASE
                        [CLMCheckTag (ConsTag candidate (cmTag cm)) (CLMID valueName)]
                        (CLMCON (ConsTag "Just" justTag) [CLMID valueName])
                      Nothing -> CLMERR ("[CLM] unknown downcast class " ++ candidate)
                        SourceInteractive
                  cases = Prelude.map successCase accepted ++
                    [CLMCASE [] (CLMCON (ConsTag "Nothing" nothingTag) [])]
                  matcher = CLMLAM (CLMLamCases [(valueName, CLMEMPTY)] cases)
              in CLMAPP matcher [exprToCLM' env scope valueExpr]
        (Just className, _, _) ->
          CLMERR ("[CLM] cannot lower downcast to " ++ className
            ++ ": class or Maybe constructors are unavailable") SourceInteractive
        _ -> CLMERR "[CLM] downcast target must be a class type" SourceInteractive
  where
    targetName (Id n) = Just n
    targetName (Typed e _) = targetName e
    targetName _ = Nothing
-- Class system: ClassName.new(args) → CLMNEW. The class-name head may be
-- wrapped by Typed from the elaborator; peel those wrappers.
exprToCLM' env scope (App (RecFieldAccess ("new", _) classHead) args)
    | Just className <- peelClassId classHead
    , Map.member className (classDecls env) =
        CLMNEW className (Prelude.map (exprToCLM' env scope) args)
  where
    peelClassId (Id n)       = Just n
    peelClassId (Typed e _)  = peelClassId e
    peelClassId _            = Nothing
-- Class system: super.method(args) → CLMSCALL. "super" may be Typed-wrapped.
exprToCLM' env scope (App (RecFieldAccess (methodName, _) superHead) args)
    | isSuperRef superHead =
        CLMSCALL (CLMID "self") methodName (Prelude.map (exprToCLM' env scope) args)
  where
    isSuperRef (Id "super")     = True
    isSuperRef (Typed e _)      = isSuperRef e
    isSuperRef _                = False
-- Class system: obj.method(args) → CLMMCALL when obj is known class type
exprToCLM' env scope (App (RecFieldAccess (memberName, _) objExpr) args)
    | Just className <- inferClassFromExpr env objExpr
    , Just cm <- lookupClass className env
    , Map.member memberName (cmMethods cm) =
        CLMMCALL (exprToCLM' env scope objExpr) memberName (Prelude.map (exprToCLM' env scope) args)
    | Just className <- inferClassFromExpr env objExpr
    , Just cm <- lookupClass className env
    , Map.member memberName (cmStaticMethods cm) =
        CLMAPP (CLMID (className ++ "$" ++ memberName)) (Prelude.map (exprToCLM' env scope) args)
-- Named field access: resolve name to index at compile time if possible
exprToCLM' env scope (RecFieldAccess (nm, -1) e) | nm /= "" =
    let clmE = exprToCLM' env scope e
    in  case inferClassFromExpr env e of
            Just className | Just cm <- lookupClass className env
                           , Just idx <- Map.lookup nm (cmFieldIndices cm)
                -> CLMFieldAccess (nm, idx) clmE
            _ -> case resolveFieldIndex env nm of
                    Just (_, idx) -> CLMFieldAccess (nm, idx) clmE
                    Nothing       -> CLMFieldAccess (nm, -1) clmE
exprToCLM' env scope (RecFieldAccess ac e) = CLMFieldAccess ac (exprToCLM' env scope e)
exprToCLM' env scope (ExpandedCase cases ex si) = CLMCASE (Prelude.map (patternCheckToCLM env scope) cases) (exprToCLM' env scope ex)
exprToCLM' _ _ Intrinsic = CLMPRIMCALL
exprToCLM' _ _ Derive = CLMPRIMCALL
exprToCLM' env scope (ConTuple cs exs) = CLMCON cs (Prelude.map (exprToCLM' env scope) exs)
-- Id: check local scope FIRST, then constructors, then global env
exprToCLM' env scope (Id n)
    | Set.member n scope = CLMID n  -- local variable, never CLMIAP
    | otherwise =
        case (lookupConstructor n env) of
            Just (cons, i) ->
                if ((params cons) == [] )
                then CLMCON (ConsTag n i) []
                else CLMID n
            Nothing -> case lookupLambda n env of
                Just fun | hasImplicit fun -> CLMIAP (CLMID n) []
                _ -> CLMID n
-- Named applications may retain a Typed wrapper around the callee after
-- elaboration.  Classification (local/function/constructor) is about the
-- referenced declaration, so peel only those annotation wrappers here.
exprToCLM' env scope e@(App callee exs)
    | Just nm <- namedCallee callee
    , Set.member nm scope =
        -- Local variable used as a function — direct call, never CLMIAP
        let newArgs = Prelude.map (exprToCLM' env scope) exs
        in CLMAPP (CLMID nm) newArgs
    | Just nm <- namedCallee callee =
        let mfun = lookupLambda nm env
            mcons = lookupConstructor nm env
        in  case mcons of
                Just (cons, i) ->
                      let newArgs = Prelude.map (exprToCLM' env scope) exs
                      in if (Prelude.length (params cons) /= (Prelude.length newArgs) )
                      then CLMERR ("[CLM] wrong number of arguments in constructor application: " ++ show e) SourceInteractive
                      else CLMCON (ConsTag nm i) newArgs
                Nothing ->
                    case mfun of
                            Just fun ->
                                let explicitParams = Prelude.filter (not . isImplicitVar) (params fun)
                                    paired = Prelude.zip explicitParams exs
                                    retained = [arg | (param, arg) <- paired, isRuntimeVar param]
                                    extras = Prelude.drop (Prelude.length explicitParams) exs
                                    runtimeParams = Prelude.filter isRuntimeVar (params fun)
                                    newArgs = Prelude.map (exprToCLM' env scope) (retained ++ extras)
                                in
                                if (hasImplicit fun)
                                then CLMIAP (CLMID nm) newArgs
                                else
                                    if (Prelude.length runtimeParams > (Prelude.length newArgs) )
                                    then CLMPAP (CLMID nm) newArgs
                                    else if (Prelude.length runtimeParams == (Prelude.length newArgs) )
                                        then CLMAPP (CLMID nm) newArgs
                                        else CLMERR ("[CLM] function is given more arguments than it can handle: " ++ show e) SourceInteractive
                            Nothing -> CLMAPP (CLMID nm) (Prelude.map (exprToCLM' env scope) exs)
  where
    namedCallee (Id n) = Just n
    namedCallee (Typed inner _) = namedCallee inner
    namedCallee _ = Nothing
exprToCLM' env scope (App ex exs) = CLMAPP (exprToCLM' env scope ex) (Prelude.map (exprToCLM' env scope) exs)
-- Function: extend scope with lambda params
exprToCLM' env scope (Function lam) = CLMLAM $ lambdaToCLMLambda' env scope lam
exprToCLM' _ _ (Lit l) = CLMLIT l
exprToCLM' _ _ (U l) = CLMU l
-- ReprCast: resolve direction based on repr map
exprToCLM' env scope (ReprCast e tp) =
    let sourceTy = case e of
            Typed _ ty -> ty
            _ -> UNDEFINED
        clmE = exprToCLM' env scope e
    in case resolveReprCast sourceTy tp env of
        Right (ReprToStorage, evidence) ->
            CLMAPP (CLMID (reprToStorageKey evidence)) [clmE]
        Right (ReprFromStorage, evidence) ->
            CLMAPP (CLMID (reprFromStorageKey evidence)) [clmE]
        Left message -> CLMERR ("[CLM] " ++ message) SourceInteractive
exprToCLM' env scope (SubtypeCoerce e _ _) = exprToCLM' env scope e
exprToCLM' env scope (LevelConstrained _ e) = exprToCLM' env scope e
-- Phase 3.1: Preserve concrete types through CLM conversion using CLMTYPED.
-- Only wrap dispatch nodes (CLMIAP) with CLMTYPED — other nodes don't need it
-- and wrapping them breaks pure evaluation in normalizeTy.
exprToCLM' env scope (Typed e t) =
    let clmE = exprToCLM' env scope e
    in case clmE of
        CLMIAP _ _ ->
            let clmT = exprToCLM env t
            in if isConcreteRetType clmT then CLMTYPED clmE clmT else clmE
        _ -> clmE
exprToCLM' _ _ (Pi _ _ _) = CLMEMPTY
exprToCLM' _ _ (Sigma _ _ _) = CLMEMPTY
exprToCLM' _ _ (Telescope _) = CLMEMPTY
exprToCLM' _ _ (Implicit _) = CLMEMPTY
exprToCLM' env scope (NTuple fields) =
    CLMTUPLE (Prelude.map (\(mn, e) -> (mn, exprToCLM' env scope e)) fields)
exprToCLM' _ _ (RecordType _ _) = CLMEMPTY
exprToCLM' _ _ (ModuleDecl _) = CLMEMPTY
exprToCLM' _ _ (Import _ _ _) = CLMEMPTY
exprToCLM' _ _ (Open _) = CLMEMPTY
exprToCLM' _ _ (Export _ _) = CLMEMPTY
exprToCLM' env scope (PrivateDecl e) = exprToCLM' env scope e
exprToCLM' _ _ (OpaqueTy _ _) = CLMEMPTY
exprToCLM' _ _ (TargetBlock _ _) = CLMEMPTY
exprToCLM' _ _ (TargetSwitch _) = CLMEMPTY
exprToCLM' env scope (ArrayLit exs) = CLMARRAY (Prelude.map (exprToCLM' env scope) exs)
exprToCLM' env scope e@(RecordConstruct _ _) = exprToCLM' env scope (desugarRecordExpr env e)
exprToCLM' env scope e@(RecordUpdate _ _) = exprToCLM' env scope (desugarRecordExpr env e)
exprToCLM' env scope e@(RecordPattern _ _) = exprToCLM' env scope (desugarRecordExpr env e)
exprToCLM' _ _ (EffectDecl _ _ _ _) = CLMEMPTY
exprToCLM' _ _ (HandlerDecl _ _ _ _ _) = CLMEMPTY
exprToCLM' _ _ (HandlerReturn _ _) = CLMEMPTY
exprToCLM' _ _ (HandlerFinally _) = CLMEMPTY
exprToCLM' env scope (HandleWith bodyExpr handlerExpr) =
    case resolveHandlerExpr env handlerExpr of
        Just (effName, lets, ops) ->
            let clmBody = exprToCLM' env scope bodyExpr
                clmOps = [handlerOpToCLM' env scope l | Function l <- ops]
                clmLets = [(lamName l, exprToCLM' env scope (body l)) | Function l <- lets, body l /= UNDEFINED]
            in CLMHANDLE clmBody (legacyCLMHandler env effName clmLets clmOps)
        Nothing -> exprToCLM' env scope bodyExpr
exprToCLM' env scope (OverrideApp func overrides args) =
    let handlerOverrides = resolveOverrides env overrides
        innerCall = exprToCLM' env scope (App func args)
    in Prelude.foldr (wrapWithHandler' env scope) innerCall handlerOverrides
exprToCLM' env scope (ActionBlock stmts) = exprToCLM' env scope (desugarActionStmts stmts)
exprToCLM' _ _ (EffType _ _) = CLMEMPTY
exprToCLM' _ _ (DeclBlock _) = CLMEMPTY
exprToCLM' _ _ (ClassDecl _ _) = CLMEMPTY
-- CaseOf: raw pattern case from monomorphized instance bodies (not yet case-optimized).
-- Convert Var checks to CLMPatternCheck list, like ExpandedCase.
exprToCLM' env scope (CaseOf vars body si) =
    let checks = Prelude.concatMap (varToCLMChecks env scope) vars
    in CLMCASE checks (exprToCLM' env scope body)
exprToCLM' _ _ e = CLMERR ("[CLM] cannot convert expr to CLM: " ++ show e) SourceInteractive

-- | Resolve a handler expression to (effectName, letBindings, functionImpls)
-- Uses the effect declaration to distinguish ops from let bindings:
-- any function whose name is in the effect's op list is an op; everything else is a let.
resolveHandlerExpr :: Environment -> Expr -> Maybe (Name, [Expr], [Expr])
resolveHandlerExpr env (Id handlerName) =
    case Map.lookup handlerName (effectHandlers env) of
        Just info ->
            let effName = handlerEffectName (handlerEffectType info)
                impls = handlerMembers info
                opNames = effectOpNames env effName
                (ops, lets) = Data.List.partition (isEffectOp opNames) impls
            in Just (effName, lets, ops)
        Nothing -> Nothing
resolveHandlerExpr env (App (Id handlerName) args) =
    case Map.lookup handlerName (effectHandlers env) of
        Just info ->
            -- Substitute handler params with provided args in all impl bodies
            let effName = handlerEffectName (handlerEffectType info)
                hParams = handlerParameters info
                impls = handlerMembers info
                paramNames = Prelude.map Surface.name hParams
                substPairs = Prelude.zip paramNames args
                substFn = Prelude.foldl (\acc (pn, arg) -> traverseExpr (substId pn arg) . acc) id substPairs
                impls' = Prelude.map substFn impls
                opNames = effectOpNames env effName
                (ops, lets) = Data.List.partition (isEffectOp opNames) impls'
            in Just (effName, lets, ops)
        Nothing -> Nothing
resolveHandlerExpr _ _ = Nothing

-- | Get the operation names declared by an effect
effectOpNames :: Environment -> Name -> [Name]
effectOpNames env effName =
    case Map.lookup effName (effectDecls env) of
        Just info -> Prelude.map lamName (effectOperations info)
        Nothing -> []

-- | Check if an expression is an effect op (by name matching)
isEffectOp :: [Name] -> Expr -> Bool
isEffectOp opNames (Function lam) = lamName lam `Prelude.elem` opNames
isEffectOp _ _ = False

-- | Convert a handler op lambda to CLM. Intrinsic ops become CLMPRIMCALL (passthrough).
-- Non-intrinsic ops become full CLMLAMs.
handlerOpToCLM :: Environment -> Lambda -> (Name, CLMExpr)
handlerOpToCLM env lam = handlerOpToCLM' env Set.empty lam

handlerOpToCLM' :: Environment -> Set.HashSet Name -> Lambda -> (Name, CLMExpr)
handlerOpToCLM' _ _ lam | body lam == Intrinsic = (lamName lam, CLMPRIMCALL)
handlerOpToCLM' _ _ lam | body lam == UNDEFINED = (lamName lam, CLMPRIMCALL)
handlerOpToCLM' env scope lam =
    let clmLam = lambdaToCLMLambda' env scope lam
    in (lamName lam, CLMLAM clmLam)

-- | Resolve bracket overrides to handler expressions.
-- Named overrides (Just "Console", expr) are used directly.
-- Positional overrides (Nothing, expr) are resolved by looking up the handler name.
-- Returns list of handler expressions (each will be wrapped as CLMHANDLE).
resolveOverrides :: Environment -> [(Maybe Name, Expr)] -> [Expr]
resolveOverrides env = Prelude.concatMap resolve
  where
    resolve (Just _effName, handlerExpr) = [handlerExpr]  -- named: use directly
    resolve (Nothing, Id "_") = []  -- wildcard: skip (type inference placeholder)
    resolve (Nothing, handlerExpr) =
        -- Check if it's a known handler
        case handlerExpr of
            Id nm | Map.member nm (effectHandlers env) -> [handlerExpr]
            App (Id nm) _ | Map.member nm (effectHandlers env) -> [handlerExpr]
            _ -> []  -- not a handler — assume it's a type arg, skip

-- | Wrap a CLM expression in a CLMHANDLE for a handler override
wrapWithHandler :: Environment -> Expr -> CLMExpr -> CLMExpr
wrapWithHandler env = wrapWithHandler' env Set.empty

wrapWithHandler' :: Environment -> Set.HashSet Name -> Expr -> CLMExpr -> CLMExpr
wrapWithHandler' env scope handlerExpr clmBody =
    case resolveHandlerExpr env handlerExpr of
        Just (effName, lets, ops) ->
            let clmOps = [handlerOpToCLM' env scope l | Function l <- ops]
                clmLets = [(lamName l, exprToCLM' env scope (body l)) | Function l <- lets, body l /= UNDEFINED]
            in CLMHANDLE clmBody (legacyCLMHandler env effName clmLets clmOps)
        Nothing -> clmBody

legacyCLMHandler :: Environment -> Name -> [(Name, CLMExpr)]
                 -> [(Name, CLMExpr)] -> CLMHandler
legacyCLMHandler env effectName lets operations = CLMHandler
  { clmHandlerName = effectName ++ "Handler"
  , clmHandlerEffect = Id effectName
  , clmHandlerMode = maybe ResumptionAffine effectResumptionMode
      (Map.lookup effectName (effectDecls env))
  , clmHandlerLets = lets
  , clmHandlerOperations =
      [(EffectOperationId effectName operationName, markResume implementation) |
        (operationName, implementation) <- operations]
  , clmHandlerReturn = Nothing
  , clmHandlerFinally = Nothing
  }
  where
    markResume = traverseCLMExpr rewriteResume
    rewriteResume (CLMAPP (CLMID "resume") [value]) = CLMRESUME value
    rewriteResume (CLMIAP (CLMID "resume") [value]) = CLMRESUME value
    rewriteResume expression = expression

-- | Substitute an Id name with a replacement expression
substId :: Name -> Expr -> Expr -> Expr
substId nm replacement (Id n) | n == nm = replacement
substId _ _ e = e

-- | Try to infer the class name from an expression (for method/field resolution)
inferClassFromExpr :: Environment -> Expr -> Maybe Name
inferClassFromExpr env (Typed expr ty) =
    case classNameFromType env ty of
        Just className -> Just className
        Nothing -> inferClassFromExpr env expr
inferClassFromExpr env (Id nm) =
    -- Check if nm is a binding whose type is a class
    case lookupLambda nm env of
        Just lam -> case lamType lam of
            Id typNm | Map.member typNm (classDecls env) -> Just typNm
            _ -> Nothing
        Nothing -> Nothing  -- can't determine from a bare Id without type info
inferClassFromExpr env (App callee _args) =
    case peelTyped callee of
        Id nm | Map.member nm (classDecls env) -> Just nm
        RecFieldAccess ("new", _) classExpr -> inferClassHead classExpr
        _ -> Nothing
  where
    peelTyped (Typed e _) = peelTyped e
    peelTyped e = e
    inferClassHead e = case peelTyped e of
        Id nm | Map.member nm (classDecls env) -> Just nm
        _ -> Nothing
inferClassFromExpr _ _ = Nothing

classNameFromType :: Environment -> Expr -> Maybe Name
classNameFromType env (Id nm)
    | Map.member nm (classDecls env) = Just nm
classNameFromType env (App (Id nm) _)
    | Map.member nm (classDecls env) = Just nm
classNameFromType env (Typed _ ty) = classNameFromType env ty
classNameFromType _ _ = Nothing

lambdaToCLMLambda :: Environment -> Lambda -> CLMLam
lambdaToCLMLambda env = lambdaToCLMLambda' env Set.empty

-- | Scope-aware lambda-to-CLM conversion.
-- outerScope contains names bound in enclosing scopes (for nested lambdas).
lambdaToCLMLambda' :: Environment -> Set.HashSet Name -> Lambda -> CLMLam
lambdaToCLMLambda' _env _scope (Lambda _nm _params Intrinsic _tp _ _) =
    CLMLam [] CLMPRIMCALL
lambdaToCLMLambda' _env _scope (Lambda _nm _params Derive _tp _ _) =
    CLMLam [] CLMPRIMCALL
lambdaToCLMLambda' env outerScope (Lambda nm params (Typed (PatternMatches exs) _) tp reqs si) =
    lambdaToCLMLambda' env outerScope (Lambda nm params (PatternMatches exs) tp reqs si)
lambdaToCLMLambda' env outerScope (Lambda nm params (PatternMatches exs) tp _ _) =
    let paramScope = scopeFromParams env nm params
        scope = Set.union outerScope paramScope
    in CLMLamCases (varsToCLMVars env scope params) (Prelude.map (exprToCLM' env scope) exs)
lambdaToCLMLambda' env outerScope (Lambda nm params body tp _ _) =
    let paramScope = scopeFromParams env nm params
        scope = Set.union outerScope paramScope
    in CLMLam (varsToCLMVars env scope params) (exprToCLM' env scope body)

--------------------------------------------------------------------------------
-- PASS 6: Compilation - JS
--------------------------------------------------------------------------------
compile2JSpass :: IntState()
compile2JSpass = do
    s <- get
    let lambdas = topLambdas $ currentEnvironment s
    let allTypes = types $ currentEnvironment s
    funcsJS <- (traverseWithKey g lambdas)
    typesJS <- (traverseWithKey f allTypes)
    let prog = typesJS `union` funcsJS
    put s{currentEnvironment = (currentEnvironment s) {outProgram = prog} }
    return ()
    where f k expr = pure $ compileExprToJS' expr
          g k lam  = pure $ (compileFunctionToJS "") lam


mkConsName :: String -> String -> String
mkConsName typName consName = "cons_" ++ typName ++ "_" ++ consName

compileExprToJS' :: Expr -> String
compileExprToJS' e = intercalate ("\n" :: String) (compileExprToJS e) 

compileExprToJS :: Expr -> [String]
compileExprToJS (SumType lam@(Lambda typName typArgs (Constructors cons) typTyp _ _)) =
    imap (compileConstructorToJS ("cons_" ++ typName ++ "_") ) cons
compileExprToJS (Function lam) = [compileFunctionToJS "" lam]
compileExprToJS e = ["/* NOT SUPPORTED:\n" ++ ppr e ++ "\n*/"]

argsToString :: Record -> String
argsToString args = showListRoBr f args
    where f (Var nm tp vl) = nm

argsToTupleFields :: Record -> String
argsToTupleFields args = showListPlainSep f ", " args
    where f (Var nm tp vl) = nm ++ ": " ++ nm

-- taking out prefix in names for now
compileConstructorToJS :: String -> Int -> Lambda -> String
compileConstructorToJS pref i (Lambda nm args ex tp _ _) = "function " ++nm ++
                         argsToString args 
                         ++ " { return { __consTag: " ++ (show i) ++ ", "
                         ++ argsToTupleFields args ++ " } } "                         
    
compileFunctionToJS :: String -> Lambda -> String
compileFunctionToJS pref lam@(Lambda nm args ex tp _ _) =
    if (isLambdaConstructor lam) then ""
    else "function " ++ pref++nm ++ argsToString args ++ funBodyToString ex

-- compiling pattern matches is the most complicated thing as we need to 
-- consult the environment about the order of constructors etc
funBodyToString :: Expr -> String
funBodyToString (Id x) = "{ return " ++ x ++ "; }"
funBodyToString (App ex exs) = "{ return " 
    ++ (exprOnlyToString ex) 
    ++ showListRoBr exprOnlyToString exs
    ++ "; }"
funBodyToString (PatternMatches cs) = "{\n" ++ 
    (showListPlainSep exprOnlyToString ";\n" cs) ++ ";\n}"
funBodyToString e = " { /* NOT IMPLEMENTED:\n" ++ ppr e ++ "\n*/ }" 

exprOnlyToString :: Expr -> String
exprOnlyToString (Id x) = x
exprOnlyToString (App ex exs) = exprOnlyToString ex ++ showListRoBr exprOnlyToString exs
exprOnlyToString (CaseOf args ex _) = caseToIf args ++ " return " 
    ++ exprOnlyToString ex
    where caseToIf vars = "if (" ++ (showListPlainSep ff " and " vars)
            ++ " )"
          ff (Var nm tp val) = "(" ++ nm ++ " == " ++ exprOnlyToString val ++ ")"
          
exprOnlyToString e = "/* NOT IMPLEMENTED: " ++ ppr e ++ "*/"

-- ============================================================================
-- REPL Helpers
-- ============================================================================

-- | Add a top-level binding to the CLM environment (for REPL definitions).
addBinding :: Expr -> IntState ()
addBinding ex@(Binding _) = do
    s <- get
    let env = currentEnvironment s
    let clmex@(CLMBIND nm expr) = exprToCLM env ex
    let bnd = Map.insert nm (nm, expr) (clmBindings env)
    let s' = s { currentEnvironment = env { clmBindings = bnd } }
    emitCompilerEvent Verbose stageEnvironment EventProgress "binding"
      ("added binding " ++ ppr ex) Nothing []
    put s'
addBinding e = emitDiagnosticNow $
    mkDiagnostic "TLC-ENV-0002" stageEnvironment SeverityWarning GeneralDiagnostic
      SourceInteractive "cannot add interactive binding" (ppr e)

-- | Show CLM representation of an expression (for debug tracing).
traceExpr :: Expr -> IntState ()
traceExpr ex = do
    s <- get
    let env = currentEnvironment s
    let clmex = exprToCLM env ex
    emitCompilerEvent Trace stageCLM EventProgress "interactive-clm" (show clmex) Nothing []

-- ============================================================================
-- Effect Handler Installation
-- ============================================================================

-- | Install default handlers for all effects that have a default handler declared.
-- Default handlers are appended to the BOTTOM of the handler stack so that
-- explicit handle...with blocks (pushed on top) override them.
installDefaultHandlers :: IntState ()
installDefaultHandlers = do
    s <- get
    let env = currentEnvironment s
    let defaults = Map.toList (defaultHandlers env)
    newEntries <- catMaybes <$> mapM (buildDefaultEntry env) defaults
    let stack = handlerStack s
    put $ s { handlerStack = stack ++ newEntries
            , defaultHandlerCount = Prelude.length newEntries }
  where
    buildDefaultEntry env (effName, handlerName) =
        case Map.lookup handlerName (effectHandlers env) of
            Just info | Prelude.null (handlerParameters info) -> do
                let opNames = effectOpNames env effName
                let impls = handlerMembers info
                let ops = [(lamName l, opToCLM env l) | Function l <- impls, lamName l `Prelude.elem` opNames]
                let opMap = Map.fromList ops
                pure $ Just (effName, opMap)
            _ -> pure Nothing
    opToCLM _env lam | body lam == Intrinsic = CLMPRIMCALL
    opToCLM _env lam | body lam == UNDEFINED = CLMPRIMCALL
    opToCLM env lam = CLMLAM (lambdaToCLMLambda env lam)
