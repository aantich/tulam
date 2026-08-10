{-# LANGUAGE OverloadedStrings #-}
--------------------------------------------------------------------
-- |
-- Module    :  Parser
-- Copyright :  (c) Stephen Diehl 2013
-- License   :  MIT
-- Maintainer:  stephen.m.diehl@gmail.com
-- Stability :  experimental
-- Portability: non-portable
--
--------------------------------------------------------------------

module Parser where

import Text.Parsec
import Text.Parsec.Prim (many)
-- import Text.Parsec.Token as Tok
-- import qualified Text.Parsec.Expr as Ex  -- replaced by Pratt parser
import Text.Parsec.Char (string)

-- import Text.Parsec.String (parseFromFile)
import Control.Applicative ((<$>), liftA2)
import Control.Monad (foldM, guard)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict

import qualified Data.Text.IO as T (readFile)
import qualified Data.Text as L

import qualified Data.Vector.Unboxed as U

import State
import Lexer
import Surface
import Logs
import Util.PrettyPrinting

import Text.Pretty.Simple (pShow)
import qualified Data.Text.Lazy as TL

-- | Parse optional type/value parameters in parentheses. Returns [] if none present.
pOptionalVars :: Parser [Var]
pOptionalVars = try pVars <|> pure []

-- | Construct a SourceInfo from a Parsec SourcePos.
mkSrcInfo :: SourcePos -> SourceInfo
mkSrcInfo pos = SourceInfo (sourceLine pos) (sourceColumn pos) (sourceName pos) ""

parseErrorSourceInfo :: ParseError -> SourceInfo
parseErrorSourceInfo = mkSrcInfo . errorPos

parseErrorMessage :: ParseError -> String
parseErrorMessage = show

-- | Phase 4.1: Build a type expression for a let-block function binding from its Lambda.
-- Constructs ArrowType chain from value param types → return type.
-- Returns UNDEFINED if not enough type info is available.
lambdaToBindingType :: Lambda -> Expr
lambdaToBindingType lam =
    let valParams = filter (not . isImplicitVar) (params lam)
        retTy = lamType lam
    in if retTy == UNDEFINED && all (\v -> typ v == UNDEFINED) valParams
       then UNDEFINED  -- no type info at all
       else foldr (\v acc -> Pi Nothing (typ v) acc) retTy valParams

-- | Check if identifier starts with a lowercase letter or underscore.
isLowerFirst :: String -> Bool
isLowerFirst (c:_) = (c >= 'a' && c <= 'z') || c == '_'
isLowerFirst _     = False

-- | Parse a field assignment: name = expr
pFieldAssignPair :: Parser (Name, Expr)
pFieldAssignPair = do
    fnm <- identifier
    reservedOp "="
    val <- pExpr
    return (fnm, val)

-- sum type:
-- type Bool = True | False;
-- type Nat = Z | Succ(n:Nat);
pSumType :: Parser Expr
pSumType = do
    pos <- getPosition
    reserved "type"
    name <- uIdentifier
    args <- pOptionalVars
    -- Constructors are optional: `type Void;` has zero constructors (uninhabited type)
    (allArgs, typeBody) <- option (args, Constructors []) $ do
        reservedOp "="
        pExistsOrTypeBody args name pos
    let lam = Lambda {
       lamName    = name
     , params = allArgs
     , body       = typeBody
     , lamType    = Type
     , lamRequires = []
     , lamSrcInfo = mkSrcInfo pos
    }
    return $ SumType lam

-- Sum type with optional deriving clause, returns list (SumType + generated instances)
pSumTypeWithDeriving :: Parser [Expr]
pSumTypeWithDeriving = do
    pos <- getPosition
    reserved "type"
    name <- uIdentifier
    args <- pOptionalVars
    -- Constructors are optional: `type Void;` has zero constructors (uninhabited type)
    (allArgs, typeBody) <- option (args, Constructors []) $ do
        reservedOp "="
        pExistsOrTypeBody args name pos
    -- Optional deriving clause
    derivingNames <- option [] $ do
        reserved "deriving"
        sepBy1 identifier (reservedOp ",")
    let lam = Lambda {
       lamName    = name
     , params = allArgs
     , body       = typeBody
     , lamType    = Type
     , lamRequires = []
     , lamSrcInfo = mkSrcInfo pos
    }
    let sumType = SumType lam
    -- Generate Instance declarations for each derived algebra
    let deriveInstances = map (\algName -> Instance algName Nothing [Id name] [Derive] []) derivingNames
    return (sumType : deriveInstances)

-- Parse exists binders or normal type body after '='
-- Existential binders remain hidden in an explicit AST node. They must never
-- be promoted to the public parameters of the declared type.
pExistsOrTypeBody :: [Var] -> Name -> SourcePos -> Parser ([Var], Expr)
pExistsOrTypeBody args name pos =
    try pExistsTypeBody <|> pNormalTypeBody
  where
    mkDefaultTp allArgs = if null allArgs
        then Id name
        else App (Id name) (map (\v -> Id (Surface.name v)) allArgs)

    pExistsTypeBody = do
        try (reserved "exists") <|> reserved "∃"
        binders <- many1 pExistsBinder
        reservedOp "."
        payload <- concreteType
        return (args, Exists binders payload)

    pNormalTypeBody = do
        let defaultTp = mkDefaultTp args
        try (do
            _ <- lookAhead $ do
                functionName <- identifier
                guard (isLowerFirst functionName)
                _ <- symbol "("
                return functionName
            computed <- pExpr
            return (args, ComputedType computed))
          <|> do
            constructors <- pTypeBody defaultTp name pos
            return (args, Constructors constructors)

-- Parse a single exists binder: (name:Kind) or bare name (defaults to Type)
pExistsBinder :: Parser Var
pExistsBinder =
    try (parens $ do
        nm <- identifier
        reservedOp ":"
        kind <- concreteType
        return $ Var nm kind UNDEFINED)
    <|> (do
        nm <- identifier
        return $ Var nm (U (LConst 0)) UNDEFINED)

-- To properly parse the type definition we need to properly parse
-- CONSTRUCTORS inside the sum type
-- For now, simple constructors as in haskell (eventually for dependent types we'll need others)
-- passing the name of the SumType to set type of the constructors --
-- eventually we'll need to parse the type (for GADT support etc)
-- Constructor parser with optional GADT return type annotation
-- e.g. VNil : Vec(a, Z)  or  VCons(head:a, tail:Vec(a,n)) : Vec(a, Succ(n))
pConstructor :: Expr -> Parser Lambda
pConstructor defaultTp = do
    pos <- getPosition
    name <- uIdentifier
    args <- pOptionalVars
    -- GADT: optional explicit return type  "Con(args) : ReturnType"
    tp <- try (reservedOp ":" >> concreteType) <|> pure defaultTp
    return Lambda {
       lamName    = name
     , params = args
     , body       = UNDEFINED
     , lamType    = tp
     , lamRequires = []
     , lamSrcInfo = mkSrcInfo pos
    }

-- NEW SYNTAX: +/* for type definitions --------------------------------
-- Field declaration: name:Type (used in +/* type syntax)
-- Uses fieldType which stops at bare *, +, ; (they're separators in type defs)
pFieldDecl :: Parser Var
pFieldDecl = do
    nm <- identifier
    reservedOp ":"
    tp <- fieldType
    return $ Var nm tp UNDEFINED

-- Spread field in +/* syntax: ..Name (inherits fields from another type)
-- Stored as Var "..Name" UNDEFINED UNDEFINED, resolved in Pass 1 by resolveSpreadFields
pSpreadFieldDecl :: Parser Var
pSpreadFieldDecl = do
    reservedOp ".."
    nm <- uIdentifier
    return $ Var (".." ++ nm) UNDEFINED UNDEFINED

-- A field-or-spread in implicit constructor context
pFieldOrSpread :: Parser Var
pFieldOrSpread = try pSpreadFieldDecl <|> pFieldDecl

-- New constructor parser for +/* syntax:
-- ConstructorName followed by zero or more (* field:Type), optional (: RetType)
pConstructorNew :: Expr -> Parser Lambda
pConstructorNew defaultTp = do
    pos <- getPosition
    name <- uIdentifier
    fields <- many (try (symbol "*" >> pFieldOrSpread))
    -- GADT return type: `: RetType` — uses fieldType to stop at + (constructor separator)
    tp <- try (reservedOp ":" >> fieldType) <|> pure defaultTp
    return Lambda {
       lamName    = name
     , params = fields
     , body       = UNDEFINED
     , lamType    = tp
     , lamRequires = []
     , lamSrcInfo = mkSrcInfo pos
    }

-- Implicit constructor: when type body starts with lowercase field or ..spread,
-- create a single constructor named after the type itself.
-- e.g. `type Pt = x:Float64 * y:Float64;` → constructor Pt(x:Float64, y:Float64)
-- e.g. `type Pt3D = ..Point * z:Float64;` → constructor Pt3D(..Point, z:Float64)
pImplicitConstructor :: Expr -> Name -> SourcePos -> Parser [Lambda]
pImplicitConstructor defaultTp typeName pos = do
    first <- pFieldOrSpread
    rest <- many (try (symbol "*" >> pFieldOrSpread))
    let fields = first : rest
    return [Lambda {
       lamName    = typeName
     , params = fields
     , body       = UNDEFINED
     , lamType    = defaultTp
     , lamRequires = []
     , lamSrcInfo = mkSrcInfo pos
    }]

-- Orchestrate type body parsing: detect implicit vs explicit constructors
-- Implicit: body starts with lowercase:Type or ..Spread
-- Explicit: body starts with uppercase constructor name, separated by '+'
pTypeBody :: Expr -> Name -> SourcePos -> Parser [Lambda]
pTypeBody defaultTp typeName pos =
    try (lookAhead (reservedOp "..") >> pImplicitConstructor defaultTp typeName pos)
    <|> try (lookAhead (lowerIdentifier >> reservedOp ":") >> pImplicitConstructor defaultTp typeName pos)
    <|> sepBy1 (pConstructorNew defaultTp) (symbol "+")
  where
    lowerIdentifier = do
        nm <- identifier
        case nm of
          (c:_) | (c >= 'a' && c <= 'z') || c == '_' -> return nm
          _ -> fail "not a lowercase identifier"

-- STRUCTURES ---------------------------------------------------------
pStructureWith :: String -> StructKind -> Parser Expr
pStructureWith keyword kind = do
    pos <- getPosition
    reserved keyword
    name <- identifier
    args <- pOptionalVars
    tp <- typeSignature
    extends <- parseExtends
    requires <- parseRequires
    -- making structure arguments Implicit for easier manipulation during
    -- pipeline stages
    let args' = map (\x@(Var nm tp val) -> Var nm (Implicit tp) val) args
    let str = Lambda {
       lamName    = name
     , params = args'
     , body       = UNDEFINED
     , lamType    = tp
     , lamRequires = []
     , lamSrcInfo = mkSrcInfo pos
    }
    reservedOp "="
    (exs, deriveBlock) <- braces $ do
        -- Parse structure members and optional derive block
        -- We collect items (functions/laws/values) and at most one derive block
        (items, db) <- parseStructMembers
        return (items, db)
    let si = StructInfo {
        structKind      = kind,
        structExtends   = extends,
        structRequires  = requires,
        structMandatory = [],
        structDerive    = deriveBlock
    }
    return $ Structure (str{body = DeclBlock exs}) si

-- Parse structure members: semicolon-separated items with optional trailing derive block.
-- Returns (items, deriveBlock) where items are functions/laws/values and
-- deriveBlock is the contents of an optional derive { ... } block.
parseStructMembers :: Parser ([Expr], [Expr])
parseStructMembers = do
    -- Parse first item (required for non-empty structures)
    firstItem <- option Nothing $ try $ Just <$> pStructItem
    case firstItem of
        Nothing -> return ([], [])
        Just item -> do
            -- Parse more items and/or derive block
            (rest, db) <- parseMoreItems
            return (item : rest, db)
  where
    pStructItem = try pSumType <|> try pLaw <|> try pValue <|> try pFuncOrDecl <|> pAction

    parseMoreItems :: Parser ([Expr], [Expr])
    parseMoreItems = do
        -- Try semicolon followed by derive block or more items
        mSemi <- option Nothing (Just <$> try (reservedOp ";"))
        case mSemi of
            Nothing -> return ([], []) -- no more items
            Just _ -> do
                -- After semicolon: either derive block or another item
                mDerive <- option Nothing $ try $ Just <$> do
                    reserved "derive"
                    braces (sepEndBy (try pValue <|> try pFuncOrDecl) (reservedOp ";"))
                case mDerive of
                    Just db -> return ([], db)
                    Nothing -> do
                        -- Try another item
                        mItem <- option Nothing $ try $ Just <$> pStructItem
                        case mItem of
                            Nothing -> return ([], [])
                            Just item -> do
                                (rest, db) <- parseMoreItems
                                return (item : rest, db)

pStructure :: Parser Expr
pStructure = pStructureWith "structure" SGeneral

pAlgebra :: Parser Expr
pAlgebra = pStructureWith "algebra" SAlgebra

pTrait :: Parser Expr
pTrait = pStructureWith "trait" SAlgebra

pMorphism :: Parser Expr
pMorphism = pStructureWith "morphism" SMorphism

pBridge :: Parser Expr
pBridge = pStructureWith "bridge" SMorphism

-- Parse extends clause: extends Parent1(a), Parent2(a, b)
parseExtends :: Parser [Expr]
parseExtends = try (do
    reserved "extends"
    sepBy1 pStructRef (reservedOp ",")
    ) <|> pure []

-- Parse requires clause: requires Struct1(a), Struct2(a, b)
parseRequires :: Parser [Expr]
parseRequires = try (do
    reserved "requires"
    sepBy1 pStructRef (reservedOp ",")
    ) <|> pure []

-- Parse a structure reference like Eq(a) or Monoid(a)
pStructRef :: Parser Expr
pStructRef = do
    name <- identifier
    args <- try (parens (sepBy1 concreteType (reservedOp ","))) <|> pure []
    let base = if null args then Id name else App (Id name) args
    mTag <- optionMaybe (try (reserved "as" >> identifier))
    return $ maybe base (NamedRef base) mTag

-- RECORDS ----------------------------------------------------------
-- record Point = { x:Nat, y:Nat };
-- record Pair(a:Type, b:Type) = { fst:a, snd:b };
-- Desugars to single-constructor sum type
pRecord :: Parser Expr
pRecord = do
    pos <- getPosition
    reserved "record"
    recName <- uIdentifier
    tparams <- pOptionalVars
    reservedOp "="
    fields <- braces (sepBy1 pRecordField (reservedOp ","))
    -- Desugar: record Foo = { x:A, y:B }  =>  type Foo = { Foo(x:A, y:B) }
    -- Spread fields (..Name) are stored as Var "..Name" UNDEFINED UNDEFINED
    -- and resolved in Pass 1 when the environment is available
    let vars = map (\(nm, tp) -> Var nm tp UNDEFINED) fields
    let psi = mkSrcInfo pos
    let consLam = Lambda recName vars UNDEFINED (Id recName) [] psi
    let lam = Lambda {
       lamName = recName
     , params = tparams
     , body = Constructors [consLam]
     , lamType = Type
     , lamRequires = []
     , lamSrcInfo = psi
    }
    return $ SumType lam

pRecordField :: Parser (Name, Expr)
pRecordField =
    try pSpreadField <|> pNormalField

pSpreadField :: Parser (Name, Expr)
pSpreadField = do
    reservedOp ".."
    nm <- uIdentifier
    return (".." ++ nm, UNDEFINED)  -- marker: name starts with ".."

pNormalField :: Parser (Name, Expr)
pNormalField = do
    nm <- identifier
    reservedOp ":"
    tp <- concreteType
    return (nm, tp)

-- PRIMITIVE TYPES --------------------------------------------------
pPrimitive :: Parser Expr
pPrimitive = do
    pos <- getPosition
    reserved "primitive"
    name <- uIdentifier
    args <- pOptionalVars
    let uLevel = if null args then U (LConst 0) else U (LConst 1)
    return $ Primitive $ Lambda name args UNDEFINED uLevel [] (mkSrcInfo pos)

-- REPR declarations -------------------------------------------------
-- repr Nat as Int default where { function toRepr(...) = ..., function fromRepr(...) = ..., invariant(i) = ... };
pRepr :: Parser Expr
pRepr = do
    reserved "repr"
    userTypeExpr <- pReprUserType
    reserved "as"
    reprType <- concreteType
    isDefault <- option False (reserved "default" >> return True)
    reserved "where"
    (fns, inv) <- braces $ do
        funcs <- sepEndBy1 (try pFunc) (reservedOp ";")
        inv <- optionMaybe (try pReprInvariant)
        return (funcs, inv)
    return $ Repr userTypeExpr reprType isDefault fns inv

-- Parse user type in repr declaration: either "Name" or "Name(Arg1, Arg2, ...)"
pReprUserType :: Parser Expr
pReprUserType = do
    name <- uIdentifier
    margs <- optionMaybe (parens (sepBy1 concreteType (reservedOp ",")))
    case margs of
        Nothing   -> return $ Id name
        Just args -> return $ App (Id name) args

pReprInvariant :: Parser Expr
pReprInvariant = do
    reserved "invariant"
    args <- pVars
    reservedOp "="
    bdy <- pExpr
    return $ Function (mkLambda "invariant" args bdy (Id "Bool"))

-- CLASSES -----------------------------------------------------------
-- [abstract|sealed] class Name(fields) [extends Parent[(args)]] [implements A, B] = { methods };
pClassDecl :: Parser Expr
pClassDecl = do
    pos <- getPosition
    modifier <- option ClassNormal $
            (reserved "abstract" >> return ClassAbstract)
        <|> (reserved "sealed" >> return ClassSealed)
    reserved "class"
    name <- uIdentifier
    fields <- pOptionalVars
    -- extends clause: class Dog(breed:String) extends Animal
    -- or with super args: class MyButton(label:String) extends Button(label)
    parentInfo <- optionMaybe $ do
        reserved "extends"
        pname <- uIdentifier
        superArgs <- option [] (try (parens (sepBy pExpr (reservedOp ","))))
        return (pname, superArgs)
    -- implements clause
    implAlgebras <- option [] $ do
        reserved "implements"
        sepBy1 concreteType (reservedOp ",")
    -- method body
    reservedOp "="
    (methods, methodMods) <- braces pClassMethodList
    let si = mkSrcInfo pos
    let lam = Lambda {
           lamName    = name
         , params     = fields
         , body       = DeclBlock methods
         , lamType    = Type
         , lamRequires = []
         , lamSrcInfo = si
        }
    let ci = ClassInfo {
           classParent     = parentInfo
         , classImplements = implAlgebras
         , classModifier   = modifier
         , classExtern     = Nothing
         , classMethodMods = methodMods
        }
    return $ ClassDecl lam ci

-- Parse method list inside class body, collecting method modifiers
pClassMethodList :: Parser ([Expr], [(Name, MethodModifier)])
pClassMethodList = do
    items <- sepEndBy pClassMember (reservedOp ";")
    let methods = map fst items
    let mods = [(n, m) | (_, Just (n, m)) <- items]
    return (methods, mods)

pClassMember :: Parser (Expr, Maybe (Name, MethodModifier))
pClassMember = do
    modifier <- option MNone $
            (reserved "override" >> return MOverride)
        <|> (reserved "final" >> return MFinal)
        <|> (reserved "static" >> return MStatic)
    decl <- pFuncDecl
    let mod' = if modifier /= MNone then Just (lamName decl, modifier) else Nothing
    return (Function decl, mod')

-- INSTANCES ---------------------------------------------------------
pInstance :: Parser Expr
pInstance = do
    reserved "instance"
    name <- identifier
    targs <- parens (sepBy1 concreteType (reservedOp ","))
    mTag <- optionMaybe (reserved "as" >> identifier)
    reqs <- parseRequires
    reservedOp "="
    exs <- try (reserved "intrinsic" >> return [Intrinsic])
           <|> try (reserved "derive" >> return [Derive])
           <|> braces (sepEndBy (try pValue <|> try pFunc) (reservedOp ";"))
    return $ Instance name mTag targs exs reqs

-- FUNCTIONS ---------------------------------------------------------
pFuncHeader :: Parser Lambda
pFuncHeader = do
    pos <- getPosition
    reserved "function"
    name <- try identifier <|> (parens operator)
    -- Optional implicit type params in brackets: function foo [s:Type] (x:s) : Int
    implicitArgs <- option [] (try (brackets (sepBy pVar (reservedOp ","))))
    args <- pOptionalVars
    tp <- typeSignature
    -- Per-function constraints: function fold(xs:c(a)) : a requires Monoid(a), Ord(b);
    reqs <- parseRequires
    let implicitArgs' = map (\v -> v { typ = Implicit (typ v) }) implicitArgs
    return Lambda {
       lamName    = name
     , params = implicitArgs' ++ args
     , body       = UNDEFINED
     , lamType    = tp
     , lamRequires = reqs
     , lamSrcInfo = mkSrcInfo pos
    }

pFuncL :: Parser Lambda
pFuncL = do
    lam <- pFuncHeader
    reservedOp "="
    ex <- try (reserved "intrinsic" >> return Intrinsic)
          <|> try (reserved "match" >> PatternMatches <$> many1 (reservedOp "|" >> pPatternMatch lam))
          <|> pExpr
    mWhere <- optionMaybe pWhereClause
    case mWhere of
        Nothing -> return $ lam { body = ex }
        Just bindings -> return $ lam { body = LetIn bindings ex }

pWhereClause :: Parser [(Var, Expr)]
pWhereClause = do
    reserved "where"
    braces (sepEndBy1 pWhereBinding (reservedOp ";"))

pWhereBinding :: Parser (Var, Expr)
pWhereBinding = try pWhereFn <|> pWhereVal

-- Phase 4.2: Preserve Lambda's type on where-clause function bindings.
pWhereFn :: Parser (Var, Expr)
pWhereFn = do
    lam <- pFuncL
    let bindTy = lambdaToBindingType lam
    return (Var (lamName lam) bindTy UNDEFINED, Function lam)

pWhereVal :: Parser (Var, Expr)
pWhereVal = do
    nm <- identifier
    tp <- typeSignature
    reservedOp "="
    val <- pExpr
    return (Var nm tp UNDEFINED, val)

-- Function declaration: with body (= expr) or without (abstract, for structures)
pFuncDecl :: Parser Lambda
pFuncDecl = do
    lam <- pFuncHeader
    mbody <- optionMaybe (reservedOp "=" >> (try (reserved "match" >> PatternMatches <$> many1 (reservedOp "|" >> pPatternMatch lam)) <|> pExpr))
    case mbody of
        Just ex -> return $ lam { body = ex }
        Nothing -> return lam  -- abstract: body stays UNDEFINED

pFunc :: Parser Expr
pFunc = Function <$> pFuncL

-- pFuncOrDecl: allows bodyless function declarations (for use inside structures)
pFuncOrDecl :: Parser Expr
pFuncOrDecl = Function <$> pFuncDecl

-- VALUE declarations (inside structures/instances) ----------------------
-- value empty : a          (abstract, in structure)
-- value empty = Z          (concrete, in instance)
-- value empty : a = Z      (concrete with type, in either)
-- value pi = intrinsic     (provider-supplied pure instance value)
pValue :: Parser Expr
pValue = do
    pos <- getPosition
    reserved "value"
    nm <- identifier
    tp <- typeSignature
    reqs <- parseRequires
    mval <- optionMaybe (reservedOp "=" >>
        (try (reserved "intrinsic" >> return Intrinsic) <|> pExpr))
    let val = maybe UNDEFINED id mval
    if Prelude.null reqs
        then return $ Value (Var nm tp UNDEFINED) val
        -- value with requires desugars to nullary function
        else return $ Function (Lambda nm [] val tp reqs (mkSrcInfo pos))

-- Top-level immutable values use the same declaration form as structure
-- values. Intrinsic values require an explicit type because it is the target
-- provider contract; ordinary values may infer their type.
pTopValue :: Parser Expr
pTopValue = do
    reserved "value"
    nm <- identifier
    tp <- typeSignature
    mval <- optionMaybe (reservedOp "=" >>
        (try (reserved "intrinsic" >> return Intrinsic) <|> pExpr))
    let val = maybe UNDEFINED id mval
    case (tp, val) of
        (UNDEFINED, Intrinsic) -> unexpected
            "untyped top-level intrinsic value; add an explicit type annotation"
        _ -> return $ Value (Var nm tp UNDEFINED) val

-- LAW declarations (inside structures) ---------------------------------
-- law reflexivity(x:a) = (x == x) === True
pLaw :: Parser Expr
pLaw = do
    pos <- getPosition
    reserved "law"
    name <- identifier
    args <- pOptionalVars
    tp <- typeSignature
    let lam = Lambda {
       lamName    = name
     , params = args
     , body       = UNDEFINED
     , lamType    = tp
     , lamRequires = []
     , lamSrcInfo = mkSrcInfo pos
    }
    reservedOp "="
    lawBody <- pLawExpr
    return $ Law lam lawBody

-- Parse law body expressions with === and ==> operators
-- ==> binds loosest (right-associative), === binds tighter
pLawExpr :: Parser Expr
pLawExpr = do
    parts <- sepBy1 pLawAtom (reservedOp "==>")
    return $ foldr1 Implies parts

pLawAtom :: Parser Expr
pLawAtom = try pParenLawAtom <|> pPlainLawAtom

-- Parenthesized law atom: (expr === expr) — only matches if === is inside the parens
pParenLawAtom :: Parser Expr
pParenLawAtom = parens $ do
    lhs <- pExpr
    reservedOp "==="
    rhs <- pExpr
    return (PropEq lhs rhs)

pPlainLawAtom :: Parser Expr
pPlainLawAtom = do
    lhs <- pExpr
    mRhs <- optionMaybe (reservedOp "===" >> pExpr)
    case mRhs of
        Nothing  -> return lhs
        Just rhs -> return (PropEq lhs rhs)

-- eventually to be expanded to literals etc
-- but in general only Ids and constructor applications Apps should be allowed
-- in the left part of pattern matches
pInsideLeftPattern :: Parser Expr
pInsideLeftPattern = try pNamedFieldPattern
    <|> try pTuplePattern
    <|> try pStarConstructorPattern
    <|> try pApp
    <|> try (Lit <$> floating)
    <|> try (Lit <$> int)
    <|> try (Lit <$> charVal)
    <|> try (Lit <$> stringVal)
    <|> symbolId
    <?> "named field pattern, constructor application, literal, or a value"

-- Constructor pattern syntax mirrors data declarations: `Just * value`.
pStarConstructorPattern :: Parser Expr
pStarConstructorPattern = do
    constructor <- uIdentifier
    fields <- many1 (symbol "*" >> pPatternField)
    return $ App (Id constructor) fields
  where
    pPatternField = try pNamedFieldPattern
        <|> try pTuplePattern
        <|> try pApp
        <|> try (parens pInsideLeftPattern)
        <|> try (Lit <$> floating)
        <|> try (Lit <$> int)
        <|> try (Lit <$> charVal)
        <|> try (Lit <$> stringVal)
        <|> symbolId

pTuplePattern :: Parser Expr
pTuplePattern = NTuple . map (\e -> (Nothing, e))
    <$> braces (sepBy pInsideLeftPattern (reservedOp ","))

-- Named field pattern: Point { x = Z, y = _ } or Point { x } (field punning)
pNamedFieldPattern :: Parser Expr
pNamedFieldPattern = do
    nm <- uIdentifier
    fields <- braces (sepBy1 pFieldPat (reservedOp ","))
    return $ RecordPattern nm fields
  where
    pFieldPat = try pFieldPatFull <|> pFieldPatPun
    pFieldPatFull = do
        fnm <- identifier
        reservedOp "="
        pat <- pInsideLeftPattern
        return (fnm, pat)
    pFieldPatPun = do
        fnm <- identifier
        return (fnm, Id fnm)  -- field punning: { x } means { x = x }

-- pattern match Expr -> Expr
-- Lambda is given for external context to do some basic error checking,
-- e.g. # of arguments correspondence etc
-- New syntax: match | pat1, pat2 -> expr | pat1, pat2 -> expr
pPatternMatch :: Lambda -> Parser Expr
pPatternMatch lam = do
    pos <- getPosition
    ex1 <- sepBy1 pInsideLeftPattern (reservedOp ",")
    -- Filter out implicit type params — they don't participate in pattern matching
    let valueParams = filter (not . isImplicitParam) (params lam)
    if (length valueParams /= (length ex1) )
    then parserFail $
            "\nWrong number of arguments in a pattern match in a function:\n\n"
            ++ (ppr lam) ++ "\n\nThe function expects "
            ++ show (length valueParams) ++ " arguments "
            ++ "but was given " ++ show (length ex1)
            ++ " in the pattern match shown above."
    else
      do
        reservedOp "->"
        ex2 <- pExpr
        -- ok so now we have function variables in (params lam) and
        -- respective pattern matches, we need to convert the expression
        -- to CaseOf [Var] Expr
        -- Since Parser has no context, we make a straightforward conversion:
        -- f(x:t1,y:t2) = match | a, b -> expr gets converted into
        -- CaseOf [Var "x" t1 a, Var "y" t2 b] expr
        let bnd = zipWith (\arg pat -> arg {val = pat} ) valueParams ex1
        return $ CaseOf bnd ex2 (mkSrcInfo pos)
  where
    isImplicitParam (Var _ (Implicit _) _) = True
    isImplicitParam _ = False

    
    
    
-- EFFECTS =====================================================

-- effect Console = { function readLine() : String, function putStrLn(s:String) : Unit };
pEffectDecl :: Parser Expr
pEffectDecl = do
    reserved "effect"
    name <- uIdentifier
    ps <- pOptionalVars
    reqs <- parseRequires
    reservedOp "="
    ops <- braces (sepEndBy pFuncDecl (reservedOp ";"))
    return $ EffectDecl name ps reqs ops

-- handler StdConsole : Console = { function readLine() = intrinsic, ... };
-- handler RefState(init:a) : State = { let state = newRef(init), function get() = readRef(state), ... };
pHandlerDecl :: Parser Expr
pHandlerDecl = do
    reserved "handler"
    name <- identifier
    ps <- pOptionalVars
    reservedOp ":"
    effType <- concreteType
    reservedOp "="
    isDefault <- option False (reserved "default" >> return True)
    impls <- braces (sepEndBy pHandlerMember (reservedOp ";"))
    return $ HandlerDecl name effType isDefault ps impls

-- Parse a handler member: either a let binding or a function
pHandlerMember :: Parser Expr
pHandlerMember = try pHandlerReturn <|> try pHandlerFinally
  <|> try pHandlerLet <|> try pFunc
  where
    pHandlerReturn = do
        clause <- identifier
        guard (clause == "return")
        binder <- parens identifier
        reservedOp "="
        HandlerReturn (Var binder UNDEFINED UNDEFINED) <$> pExpr
    pHandlerFinally = do
        clause <- identifier
        guard (clause == "finally")
        _ <- parens (pure ())
        reservedOp "="
        HandlerFinally <$> pExpr
    pHandlerLet = do
        reserved "let"
        nm <- identifier
        reservedOp "="
        e <- pExpr
        return $ Value (Var nm UNDEFINED UNDEFINED) e

-- handle expr with handlerExpr
pHandleExpr :: Parser Expr
pHandleExpr = do
    reserved "handle"
    e <- pExpr
    reserved "with"
    h <- pExpr
    return $ case h of
      NTuple fields
        | not (Prelude.null fields)
        , Prelude.all (maybe False (const True) . fst) fields ->
            HandleWith e fields
      _ -> HandleWith e [(Nothing, h)]

-- ACTIONS =====================================================
pBinding :: Parser Expr
pBinding = do
    name <- identifier
    tp <- typeSignature
    reservedOp "="
    ex <- pExpr
    return $ Binding $ Var name tp ex

-- New action syntax with <- for monadic bind:
-- action name(args) : Type = { name <- expr, name = expr, expr };
pAction :: Parser Expr
pAction = do
    pos <- getPosition
    reserved "action"
    name <- identifier
    args <- pOptionalVars
    tp <- typeSignature
    reservedOp "="
    -- Try new-style action block with <- support first, fall back to legacy
    stmts <- braces (sepEndBy1 pActionStmt (reservedOp ";"))
    let psi = mkSrcInfo pos
    return $ Action $ Lambda {
       lamName = name
     , params = args
     , body = ActionBlock stmts
     , lamType = if (tp /= UNDEFINED) then tp else UNDEFINED
     , lamRequires = []
     , lamSrcInfo = psi
     }

-- Parse a single action statement: name <- expr, name = expr, or bare expr
pActionStmt :: Parser ActionStmt
pActionStmt =
    try pActionBindStmt
    <|> try pActionLetStmt
    <|> (ActionExpr <$> pExpr)

-- name <- expr (monadic bind)
pActionBindStmt :: Parser ActionStmt
pActionBindStmt = do
    name <- identifier
    reservedOp "<-"
    ex <- pExpr
    return $ ActionBind name ex

-- name = expr (let binding) - careful not to consume too eagerly
pActionLetStmt :: Parser ActionStmt
pActionLetStmt = do
    name <- identifier
    reservedOp "="
    ex <- pExpr
    return $ ActionLet name ex

-- | Parse an action block as an expression: action { stmt, stmt, ... }
pActionBlockExpr :: Parser Expr
pActionBlockExpr = do
    reserved "action"
    stmts <- braces (sepEndBy1 pActionStmt (reservedOp ";"))
    return $ ActionBlock stmts
    


-- Variable with optional type signature, to be used in DEFINITIONS!!!
-- (as opposed to function calls, as there it can be any expression)
-- TODO: eventually needs to parse (= EXPR) part
pVar :: Parser Var
pVar = do
  name <- identifier --emptyStringParser -- added unnamed variables for easier record parsing
  typ  <- typeSignature
  return $ Var name typ UNDEFINED

-- variables in parenthesis in function / type etc definitions:
-- Maybe (a:Type) etc
pVars :: Parser Record
pVars = parens (sepBy pVar (reservedOp ",") )

strictTypeSignature :: Parser Expr
strictTypeSignature =
        -- try (reservedOp ":" *> tArr) <|>
        -- try (reservedOp ":" *> parens tArr) <|>
        -- try (reservedOp ":" *> parens typeAp) <|>
        -- try (reservedOp ":" *> spaces *> string "Type" *> spaces *> return SmallType) <|> -- built in "Type" parsing as SmallType right away
        try (reservedOp ":" *> concreteType) -- <|>
        -- try (reservedOp ":" *> typeVar)
       
typeSignature = try strictTypeSignature <|> pure UNDEFINED

-- Full type expression parser: handles application, arrows, parens, universes
-- Examples: Nat, Vec(a, Succ(n)), a -> b, (a -> b) -> c, Type
concreteType :: Parser Expr
concreteType = pTypeArrow

-- Pi types: (x:A) -> B(x) (dependent) or A -> B (non-dependent), right-associative
-- Also: forall/∀ binders . body (desugars to nested Pi)
-- Parameterized by atom parser: pTypeSumOp for full types, pTypeApp for field types.
pTypeArrowWith :: Parser Expr -> Parser Expr
pTypeArrowWith atomParser = try forallP <|> try depPiP <|> simpleP
  where
    recurse = pTypeArrowWith atomParser
    forallP = do
        try (reserved "forall") <|> reserved "∀"
        binders <- many1 pForallBinder
        reservedOp "."
        bdy <- recurse
        return $ foldr (\(nm, kind) acc -> Pi (Just nm) kind acc) bdy binders
    depPiP = do
        (nm, domTy) <- parens $ do
            nm <- identifier
            Control.Monad.guard (not (null nm) && isLowerFirst nm)
            reservedOp ":"
            ty <- concreteType  -- inside parens, full type parser is always safe
            return (nm, ty)
        reservedOp "->"
        bdy <- recurse
        return $ Pi (Just nm) domTy bdy
    simpleP = do
        lhs <- atomParser
        rest <- optionMaybe (reservedOp "->" >> recurse)
        case rest of
            Nothing  -> return lhs
            Just rhs -> return $ Pi Nothing lhs rhs

-- Full type arrow: includes +/* type-level operators
pTypeArrow :: Parser Expr
pTypeArrow = pTypeArrowWith pTypeSumOp

-- A forall binder: bare name (kind defaults to Type) or (name:Kind)
pForallBinder :: Parser (Name, Expr)
pForallBinder =
    try (parens $ do
        nm <- identifier
        reservedOp ":"
        kind <- concreteType
        return (nm, kind))
    <|> (do
        nm <- identifier
        return (nm, U (LConst 0)))

-- Type-level sum: A + B + C (left-associative)
pTypeSumOp :: Parser Expr
pTypeSumOp = do
    first <- pTypeProdOp
    rest <- many (try (symbol "+" >> pTypeProdOp))
    return $ foldl (\acc t -> BinaryOp "+" acc t) first rest

-- Type-level product: A * B * C is one canonical n-ary telescope. A named
-- field binds in all later fields: (x:A) * B(x) * C(x). Parenthesized products
-- remain explicit nested telescope fields.
pTypeProdOp :: Parser Expr
pTypeProdOp = do
    first <- pTelescopeTypeField
    rest <- many (try (symbol "*" >> pTelescopeTypeField))
    case (first, rest) of
        ((Nothing, single), []) -> return single
        ((Just _, _), []) -> fail "dependent product binder requires a following field"
        _ -> return $ Telescope (first : rest)

pTelescopeTypeField :: Parser (Maybe Name, Expr)
pTelescopeTypeField = try named <|> anonymous
  where
    named = parens $ do
        nm <- identifier
        Control.Monad.guard (not (null nm) && isLowerFirst nm)
        reservedOp ":"
        tp <- concreteType
        return (Just nm, tp)
    anonymous = do
        tp <- pTypeApp
        return (Nothing, tp)

-- Field type parser: like concreteType but stops at bare * and + (they're separators in type defs)
-- Used by pFieldDecl for type definition field types
fieldType :: Parser Expr
fieldType = pTypeArrowWith pTypeApp

-- Type application: Vec(a, n), Maybe(a), or bare name/universe
-- Also: Eff { label: Type, ... | r } ResultType
pTypeApp :: Parser Expr
pTypeApp = pTypeAtom >>= pTypeProjectionChain

-- Type terms use the same projection representation as value expressions.
-- Method calls and record updates remain value-only postfix forms.
pTypeAtom :: Parser Expr
pTypeAtom = try pEffTypeApp
    <|> try (do
    nm <- identifier
    case nm of
      "Type"  -> return (U (LConst 0))
      "Type0" -> return (U (LConst 0))
      "Type1" -> return (U (LConst 1))
      "Type2" -> return (U (LConst 2))
      "Type3" -> return (U (LConst 3))
      _ -> do
        margs <- optionMaybe (parens (sepBy1 concreteType (reservedOp ",")))
        case margs of
            Nothing   -> return $ Id nm
            Just args -> return $ App (Id nm) args
    )
    <|> try pRecordTypeExpr  -- record types in type position: {x:Int, y:Bool} or {x:Int, ..}
    <|> try (braces (sepBy concreteType (reservedOp ",")) >>= \es -> return $ Telescope (map (\e -> (Nothing, e)) es))
    <|> parens concreteType

pTypeProjectionChain :: Expr -> Parser Expr
pTypeProjectionChain e = do
    next <- optionMaybe (try (pProjectionStep e))
    maybe (return e) pTypeProjectionChain next

-- Eff { label: Type, ... | r } ResultType
-- or Eff {} ResultType
pEffTypeApp :: Parser Expr
pEffTypeApp = do
    nm <- identifier
    guard (nm == "Eff")
    row <- braces pEffectRow
    result <- concreteType
    return $ EffType row result

-- Parse effect row: label: Type, label: Type | r  or  empty
pEffectRow :: Parser Expr
pEffectRow = try pEffectRowTail <|> try pEffectRowFields
  <|> pure (RecordType [] False)

pEffectRowTail :: Parser Expr
pEffectRowTail = do
    reservedOp "|"
    rv <- identifier
    return $ RecordType [(rv, UNDEFINED)] True

pEffectRowFields :: Parser Expr
pEffectRowFields = do
    fields <- sepBy1 pEffectRowField (reservedOp ",")
    isOpen <- optionMaybe (try (reservedOp "|" >> identifier))
    case isOpen of
        Nothing -> return $ RecordType fields False
        Just rv -> return $ RecordType (fields ++ [(rv, UNDEFINED)]) True  -- row variable marker

pEffectRowField :: Parser (Name, Expr)
pEffectRowField = do
    nm <- identifier
    reservedOp ":"
    tp <- concreteType
    return (nm, tp)


int :: Parser Literal
int = LInt . fromInteger <$> integer

floating :: Parser Literal
floating = LFloat <$> float

stringVal :: Parser Literal
stringVal = LString <$> stringLit

charVal :: Parser Literal
charVal = LChar <$> charLit


pContainers :: Parser Expr
pContainers =
        try (brackets (commaSep pExpr) >>= return . ArrayLit)
        <|> try pNamedTupleExpr
        <|> try pRecordTypeExpr
        <|> try (braces (commaSep pExpr) >>= \es -> return $ NTuple (map (\e -> (Nothing, e)) es))
        <|> (angles (commaSep pExpr) >>= return . Lit . LVec)

-- Named tuple / record literal: { name = expr, name2 = expr2 }
-- Distinguished from positional tuple by "name =" pattern
pNamedTupleExpr :: Parser Expr
pNamedTupleExpr = braces $ do
    fields <- sepBy1 pNamedField (reservedOp ",")
    return $ NTuple (map (\(n,e) -> (Just n, e)) fields)
  where
    pNamedField = do
        nm <- identifier
        reservedOp "="
        val <- pExpr
        return (nm, val)

-- Record type: { name : Type, name2 : Type } or { name : Type, .. }
-- Distinguished from tuple by "name :" pattern (using identifier then colon)
pRecordTypeExpr :: Parser Expr
pRecordTypeExpr = braces $ do
    first <- pRecordTypeField
    rest <- many (try (reservedOp "," >> notFollowedBy (reservedOp "..") >> pRecordTypeField))
    isOpen <- option False (try (reservedOp "," >> reservedOp ".." >> optional identifier >> return True))
    let fields = first : rest
    return $ RecordType fields isOpen
  where
    pRecordTypeField = do
        nm <- identifier
        reservedOp ":"
        tp <- concreteType
        return (nm, tp)

{- 
=====================================================================================
-}
-- Building expression parser - for RIGHT HAND SIDE ONLY!!!
-- Uses a Pratt parser for correct operator precedence from the fixity table.

-- Look up fixity for an operator from the environment in the parser monad
getFixity :: Name -> Parser OperatorFixity
getFixity op = lift (State.lookupFixity op . currentEnvironment <$> get)

-- Pratt parser: parse expression with minimum precedence level
prattExpr :: Int -> Parser Expr
prattExpr minPrec = do
    lhs <- pPrefixExpr
    prattLoop minPrec lhs

-- Prefix expressions: unary minus or base factor
pPrefixExpr :: Parser Expr
pPrefixExpr = (try (reservedOp "-") >> UnaryOp "-" <$> pPrefixExpr)
          <|> pFactor

-- Pratt loop: consume binary operators while they bind tighter than minPrec
prattLoop :: Int -> Expr -> Parser Expr
prattLoop minPrec lhs = do
    mOp <- optionMaybe (try (lookAhead operator))
    case mOp of
        Nothing -> return lhs
        Just opName -> do
            fix <- getFixity opName
            let prec = fixPrec fix
            if prec < minPrec
                then return lhs
                else do
                    _ <- operator  -- consume the operator
                    let rightMinPrec = case fixAssoc fix of
                            AssocLeft  -> prec + 1
                            AssocRight -> prec
                            AssocNone  -> prec + 1
                    rhs <- prattExpr rightMinPrec
                    -- For non-associative operators, check that we don't chain
                    case fixAssoc fix of
                        AssocNone -> do
                            mNext <- optionMaybe (try (lookAhead operator))
                            case mNext of
                                Just nextOp -> do
                                    nextFix <- getFixity nextOp
                                    if fixPrec nextFix == prec
                                        then fail $ "Non-associative operator " ++ show opName ++ " cannot be chained"
                                        else prattLoop minPrec (BinaryOp opName lhs rhs)
                                Nothing -> return (BinaryOp opName lhs rhs)
                        _ -> prattLoop minPrec (BinaryOp opName lhs rhs)

pExprBase :: Parser Expr
pExprBase = try (Lit . LVec <$> angles (commaSep pFactor))  -- vector literals <1, 2, 3> (use pFactor to avoid > consumed as operator)
    <|> prattExpr 0

pExpr :: Parser Expr
pExpr = do
    e <- pExprBase
    -- Try type annotation (expr : Type) or repr cast (expr as Type)
    suffix <- optionMaybe (try (reservedOp ":" >> concreteType >>= \tp -> return (Typed e tp))
                       <|> try (reserved "as" >> concreteType >>= \tp -> return (ReprCast e tp)))
    case suffix of
        Nothing -> return e
        Just e' -> return e'

pIfThenElse :: Parser Expr
pIfThenElse = do
    reserved "if"
    cond <- pExpr
    reserved "then"
    e1 <- pExpr
    reserved "else"
    e2 <- pExpr
    return $ IfThenElse cond e1 e2

pLetIn :: Parser Expr
pLetIn = do
    reserved "let"
    bindings <- try pLetBlock <|> sepBy1 pLetBinding (reservedOp ",")
    reserved "in"
    bdy <- pExpr
    return $ LetIn bindings bdy

-- Multi-binding let block: let { x = 1; f(n) = n * 2; y = f(x) } in body
pLetBlock :: Parser [(Var, Expr)]
pLetBlock = braces (sepEndBy1 pLetBlockDecl (reservedOp ";"))

pLetBlockDecl :: Parser (Var, Expr)
pLetBlockDecl = try pLetBlockFuncExplicit   -- function name(params) = body
            <|> try pLetBlockBareFunc       -- name(params) = body
            <|> pLetBlockVal                -- name = expr

-- Explicit function keyword in let block (reuses pFuncL)
-- Phase 4.1: Preserve the Lambda's type on the binding Var so TC and downstream
-- passes see the type at the binding level, not just buried inside the Lambda.
pLetBlockFuncExplicit :: Parser (Var, Expr)
pLetBlockFuncExplicit = do
    lam <- pFuncL
    let bindTy = lambdaToBindingType lam
    return (Var (lamName lam) bindTy UNDEFINED, Function lam)

-- Bare function definition: name(params) : RetType = body
-- Phase 4.1: Preserve the Lambda's type on the binding Var.
pLetBlockBareFunc :: Parser (Var, Expr)
pLetBlockBareFunc = do
    pos <- getPosition
    nm <- identifier
    args <- pVars  -- requires parens — disambiguates from simple binding
    tp <- typeSignature
    reqs <- parseRequires
    reservedOp "="
    let lam = Lambda { lamName = nm, params = args, body = UNDEFINED
                     , lamType = tp, lamRequires = reqs, lamSrcInfo = mkSrcInfo pos }
    bdy <- try (reserved "match" >> PatternMatches <$> many1 (reservedOp "|" >> pPatternMatch lam))
           <|> pExpr
    let finalLam = lam { body = bdy }
        bindTy = lambdaToBindingType finalLam
    return (Var nm bindTy UNDEFINED, Function finalLam)

-- Simple value binding in let block
pLetBlockVal :: Parser (Var, Expr)
pLetBlockVal = do
    nm <- identifier
    tp <- typeSignature
    reservedOp "="
    val <- pExpr
    return (Var nm tp UNDEFINED, val)

pLetBinding :: Parser (Var, Expr)
pLetBinding = do
    nm <- identifier
    tp <- typeSignature
    reservedOp "="
    val <- pExpr
    return (Var nm tp UNDEFINED, val)

-- Anonymous lambda: fn(x) = expr  or  fn(x:Type, y) = expr
-- Mirrors named function syntax: function name(params) : RetType = body
-- but without a name. Optional return type annotation with : Type.
-- Supports fn(x) = match | pat -> body (pattern matching, same as named functions).
pAnonLambda :: Parser Expr
pAnonLambda = do
    reserved "fn"
    args <- pVars  -- parens with typed/untyped vars, same as function params
    tp <- typeSignature  -- optional : RetType
    reservedOp "="
    let lam = mkLambda "" args UNDEFINED tp
    bdy <- try (reserved "match" >> PatternMatches <$> many1 (reservedOp "|" >> pPatternMatch lam))
           <|> pExpr
    return $ Function (lam { body = bdy })

-- Inline match expression: match expr | pat -> body | pat -> body
-- Desugars to a lambda application: (fn(__m) = PatternMatches [CaseOf ...]) (scrutinee)
pMatchExpr :: Parser Expr
pMatchExpr = do
    pos <- getPosition
    reserved "match"
    scrutinee <- pExpr
    cases <- many1 (reservedOp "|" >> pMatchCase)
    -- Inline matches are ordinary immediate lambdas internally. Their binder
    -- must be fresh across nesting: a shared "__m" allowed expansion of an
    -- inner match to capture an outer constructor payload. The #$ prefix is
    -- not a source identifier, while source coordinates keep diagnostics and
    -- serialized module artifacts deterministic.
    let matchName = "#$match_" ++ show (sourceLine pos)
          ++ "_" ++ show (sourceColumn pos)
    let matchVar = Var matchName UNDEFINED UNDEFINED
    let casesExprs = map (\(pat, bdy, si) -> CaseOf [matchVar {val = pat}] bdy si) cases
    let matchLam = mkLambda "" [matchVar] (PatternMatches casesExprs) UNDEFINED
    return $ App (Function matchLam) [scrutinee]

pMatchCase :: Parser (Expr, Expr, SourceInfo)
pMatchCase = do
    pos <- getPosition
    pat <- pInsideLeftPattern
    reservedOp "->"
    bdy <- pExpr
    return (pat, bdy, mkSrcInfo pos)

-- Base factor without postfix operators
pFactorBase :: Parser Expr
pFactorBase = pIfThenElse          -- starts with reserved "if"
    <|> pLetIn                     -- starts with reserved "let"
    <|> pUnpackExpr                -- starts with reserved "unpack"
    <|> pAnonLambda                -- starts with reserved "fn"
    <|> pHandleExpr                -- starts with reserved "handle"
    <|> pActionBlockExpr           -- starts with reserved "action"
    <|> pMatchExpr                 -- starts with reserved "match"
    <|> (reserved "super" >> return (Id "super"))
    <|> try pRecordConstruct       -- uppercase identifier + braces
    <|> try pApp                   -- identifier/parens + parens (args)
    <|> try (parens pExpr)
    <|> try (Id <$> parens operator)   -- (op) as value: (+), (!=), etc.
    <|> try symbolId
    <|> try (Lit <$> floating)
    <|> try (Lit <$> int)
    <|> try (Lit <$> charVal)
    <|> try (Lit <$> stringVal)
    <|> pContainers
    <?> "if/then/else, let/in, match, handle, container, literal, symbol id or parenthesized expression"

-- Unpack remains explicit until existential skolem scope and escape checking
-- are complete. Lowering erases the witness binder afterwards.
pUnpackExpr :: Parser Expr
pUnpackExpr = do
    reserved "unpack"
    e <- pExpr
    reserved "as"
    (tyVar, valVar) <- parens $ do
        tv <- identifier
        reservedOp ","
        vv <- identifier
        return (tv, vv)
    reserved "in"
    bdy <- pExpr
    return $ Unpack e tyVar valVar bdy

-- Named record construction: Point { x = 1, y = 2 }
pRecordConstruct :: Parser Expr
pRecordConstruct = do
    nm <- uIdentifier
    fields <- braces (sepBy1 pFieldAssignPair (reservedOp ","))
    return $ RecordConstruct nm fields

-- Factor with postfix dot-access and record update
pFactor :: Parser Expr
pFactor = do
    base <- pFactorBase
    pPostfix base

-- Postfix operators: dot-access chains, method calls, and record update
pPostfix :: Expr -> Parser Expr
pPostfix e = do
    e' <- pDotMethodChain e
    mUpd <- optionMaybe (try pUpdateFields)
    case mUpd of
      Nothing -> return e'
      Just fields -> pPostfix (RecordUpdate e' fields)

-- Chain of .fieldName and .method(args) accesses (left-associative)
-- Handles: obj.field, obj.method(args), obj.field.method(args).field2, etc.
pDotMethodChain :: Expr -> Parser Expr
pDotMethodChain e = do
    result <- pDotStep e
    case result of
        Nothing -> return e
        Just e' -> pDotMethodChain e'

pDotStep :: Expr -> Parser (Maybe Expr)
pDotStep e = optionMaybe $ try $ do
    projected <- pProjectionStep e
    -- After dot-field, check if followed by (args) — method call
    mArgs <- optionMaybe (try (parens (sepBy pExpr (reservedOp ","))))
    case mArgs of
        Just args -> return $ App projected args
        Nothing   -> return projected

-- Shared named/numeric projection syntax. Anonymous telescope fields are
-- addressed by a zero-based numeric slot, e.g. tuple.2.
pProjectionStep :: Expr -> Parser Expr
pProjectionStep e = do
    reservedOp "."
    try numericProjection <|> namedProjection
  where
    numericProjection = do
        idx <- fromInteger <$> integer
        return $ RecFieldAccess ("", idx) e
    namedProjection = do
        field <- identifier
        return $ RecFieldAccess (field, -1) e

-- Record update fields: { field = expr, ... }
pUpdateFields :: Parser [(Name, Expr)]
pUpdateFields = braces (sepBy1 pFieldAssignPair (reservedOp ","))

symbolId :: Parser Expr
symbolId = do 
    s <- identifier
    return $ Id s

-- Clear function application
pApp :: Parser Expr
pApp = do
    func <- try (parens pExpr) <|> try (Id <$> parens operator) <|> (Id <$> identifier)
    -- Optional bracket overrides: func [Console = SilentConsole, ...] (args)
    mOverrides <- optionMaybe (try pBracketOverrides)
    args <- parens (sepBy pExpr (reservedOp ",") )
    case mOverrides of
        Nothing -> return $ App func args
        Just overrides -> return $ OverrideApp func overrides args

-- | Parse bracket overrides: [override1, override2, ...]
-- Each override is either named (Effect = Handler) or positional (Handler or type)
pBracketOverrides :: Parser [(Maybe Name, Expr)]
pBracketOverrides = brackets (sepBy1 pOverrideItem (reservedOp ","))
  where
    pOverrideItem = try pNamedOverride <|> pPositionalOverride
    -- Named: Console = SilentConsole
    pNamedOverride = do
        nm <- uIdentifier
        reservedOp "="
        h <- pExpr
        return (Just nm, h)
    -- Positional: SilentConsole or Int or _ (wildcard)
    pPositionalOverride = do
        e <- pExpr
        return (Nothing, e)

-- MODULE SYSTEM PARSING ---------------------------------------------------

-- Module declaration: module Algebra.Ring;
pModuleDecl :: Parser Expr
pModuleDecl = do
    reserved "module"
    path <- pModulePath
    return $ ModuleDecl path

-- Dotted module path: Algebra.Ring.Field
pModulePath :: Parser [Name]
pModulePath = sepBy1 uIdentifier (reservedOp ".")

-- Import declaration with all forms
pImport :: Parser Expr
pImport = do
    reserved "import"
    path <- pModulePath
    spec <- pImportSpec
    tgt <- optionMaybe (try (reserved "target" >> identifier))
    return $ Import path spec tgt

pImportSpec :: Parser ImportSpec
pImportSpec =
    try (reserved "hiding" >> parens (sepBy1 identifier (reservedOp ",")) >>= return . ImportHiding)
    <|> try (reserved "as" >> identifier >>= return . ImportAs)
    <|> try (parens (sepBy1 identifier (reservedOp ",")) >>= return . ImportOnly)
    <|> pure ImportAll

-- Open declaration: open Algebra.Ring;
pOpen :: Parser Expr
pOpen = do
    reserved "open"
    path <- pModulePath
    return $ Open path

-- Export declaration: export Algebra.Ring; or export Algebra.Ring (Semiring, Field);
pExport :: Parser Expr
pExport = do
    reserved "export"
    path <- pModulePath
    mNames <- optionMaybe (try (parens (sepBy1 identifier (reservedOp ","))))
    return $ Export path mNames

-- Private modifier: wraps the next declaration
pPrivate :: Parser Expr
pPrivate = do
    reserved "private"
    decl <- try pTopValue <|> pDeclBody
    return $ PrivateDecl decl

-- Opaque type: opaque type Name = Type;
pOpaque :: Parser Expr
pOpaque = do
    reserved "opaque"
    reserved "type"
    name <- uIdentifier
    args <- pOptionalVars
    reservedOp "="
    reprType <- concreteType
    let uLevel = if null args then U (LConst 0) else U (LConst 1)
    return $ OpaqueTy (mkLambda name args UNDEFINED uLevel) reprType

-- Target block: target dotnet { ... };
pTargetBlock :: Parser Expr
pTargetBlock = do
    reserved "target"
    try pTargetSwitchExpr <|> pTargetBlockExpr

pTargetBlockExpr :: Parser Expr
pTargetBlockExpr = do
    tgt <- identifier
    exs <- braces (sepEndBy pTargetDeclBody (reservedOp ";"))
    return $ TargetBlock tgt exs

-- | Declarations valid inside target blocks: everything from pDeclBody plus extern function.
pTargetDeclBody :: Parser Expr
pTargetDeclBody = try pExternFunc
              <|> pDeclBody

-- | extern function name(params) : RetType [= inline "add" | = llvm "llvm.sqrt.f64"];
pExternFunc :: Parser Expr
pExternFunc = do
    reserved "extern"
    reserved "function"
    nm <- identifier <|> parens operator
    ps <- parens (sepBy pParam (reservedOp ","))
    reservedOp ":"
    retTy <- concreteType
    spec <- optionMaybe (try pExternSpec)
    return $ ExternFunc nm ps retTy spec
  where
    pParam = do
        n <- identifier
        t <- optionMaybe (reservedOp ":" >> concreteType)
        return $ Var n (maybe UNDEFINED id t) UNDEFINED
    pExternSpec = do
        reservedOp "="
        kind <- identifier  -- "inline" or "llvm"
        spec <- stringLit
        return (kind, spec)

pTargetSwitchExpr :: Parser Expr
pTargetSwitchExpr = do
    cases <- many1 (reservedOp "|" >> pTargetCase)
    return $ TargetSwitch cases

pTargetCase :: Parser (Name, Expr)
pTargetCase = do
    tgt <- identifier
    reservedOp "->"
    e <- pExpr
    return (tgt, e)

-- All non-module declarations (used by pPrivate and pDef)
pDeclBody :: Parser Expr
pDeclBody = try pFixityDecl
        <|> try pRepr
        <|> try pPrimitive
        <|> try pSumType
        <|> try pRecord
        <|> try pEffectDecl
        <|> try pHandlerDecl
        <|> try pClassDecl
        <|> try pAlgebra
        <|> try pTrait
        <|> try pMorphism
        <|> try pBridge
        <|> try pStructure
        <|> try pInstance
        <|> try pFunc
        <|> try pAction
        <|> pBinding

-- Building top level parsers: module-level declarations + all non-module declarations
pDef :: Parser Expr
pDef =  try pModuleDecl
        <|> try pImport
        <|> try pOpen
        <|> try pExport
        <|> try pTopValue
        <|> try pPrivate
        <|> try pOpaque
        <|> try pTargetBlock
        <|> pDeclBody


pToplevel :: Parser [Expr]
pToplevel = fmap concat $ many $ do
    pos <- getPosition
    let si = mkSrcInfo pos
    -- Try sum type with deriving first (returns multiple exprs), then single-expr pDef
    defs <- try (do { ds <- pSumTypeWithDeriving; reservedOp ";"; return ds })
            <|> (do { d <- pDef; reservedOp ";"; return [d] })
    ints <- lift get
    -- The parser accumulates declarations in reverse source order and Pass 0
    -- reverses the whole module. Reverse a multi-declaration expansion here so
    -- its local order survives that module-wide reversal (type before derives).
    let pm = map (\d -> (d, si)) (reverse defs) ++ parsedModule ints
    lift $ put ints {parsedModule = pm}
    return defs
    
--parseToplevel :: String -> Either ParseError [Expr]
parseToplevel s = runParserT (contents pDef) initialParserState "<stdin>" s

-- give a text and then parse it - need to store source for error reporting
parseWholeFile s fn = runParserT (contents pToplevel) initialParserState fn s

-- testing parsers
hlpp p s = runParserT (contents p) initialParserState "<stdin>" s
testParser p str = liftIO $ runIntState (hlpp p (L.pack str)) emptyIntState

----------------------------------------------------
-- PARSER ----------------------------------------------------
----------------------------------------------------
op :: Parser String
op = operator

-- Fixity declaration: infixl/infixr/infix prec (op1), (op2), ...;
pFixityDecl :: Parser Expr
pFixityDecl = do
    assoc <- (reserved "infixl" >> return AssocLeft)
         <|> (reserved "infixr" >> return AssocRight)
         <|> (reserved "infix"  >> return AssocNone)
    prec <- fromInteger <$> integer
    ops <- sepBy1 (parens operator) (reservedOp ",")
    -- Register fixity into environment immediately (for same-file use)
    lift $ do
        s <- get
        let env = currentEnvironment s
        let env' = Prelude.foldl (\e o -> addFixity o (OperatorFixity assoc (fromIntegral prec)) e) env ops
        put s { currentEnvironment = env' }
    return $ FixityDecl assoc (fromIntegral prec) ops

    
-- helper parsers: lower case and upper case
lIdentifier = skipMany space >> lookAhead lower >> identifier
uIdentifier = skipMany space >> lookAhead upper >> identifier




-- contents :: Parser a -> Parser a
contents p = do
    whitespace
    r <- p
    eof
    return r

    
-- parseExpr :: String -> Either ParseError Expr
parseExpr s = runParserT (contents pExpr) initialParserState "<stdin>" s

--parseToplevel :: String -> Either ParseError [Expr]
-- parseToplevel s = runParserT (contents defn) initialParserState "<stdin>" s

-- give a text and then parse it - need to store source for error reporting
-- parseWholeFile s fn = runParserT (contents toplevel) initialParserState fn s

-- parse a given file
parseToplevelFile :: String -> IntState (Either ParseError [Expr])
parseToplevelFile name = parseFromFile (contents pToplevel) name initialParserState

parseFromFile :: Parser a -> String -> ParserState -> IntState (Either ParseError a)
-- redefining parse from file to work with our state - just a quick and dirty fix
parseFromFile p fname st
    = liftIO (T.readFile fname) >>= runParserT p st fname
             
    
    
    
   
-- used to show syntax errors together with source (first argument)
showSyntaxError :: L.Text -> ParseError -> String
showSyntaxError s err =
    let pos  = errorPos err
        line = fromIntegral $ sourceLine pos - 1
        col  = fromIntegral $ sourceColumn pos - 1
        fname = sourceName pos
        srcLines = L.lines s
        lineContents = if line >= 0 && line < Prelude.length srcLines
                       then srcLines !! line
                       else "<source line unavailable>"
        lineNumStr = show (sourceLine pos)
        gutterW = Prelude.length lineNumStr
        header = "[Parse] Error in "
                 ++ (if Prelude.null fname then "<interactive>" else fname)
                 ++ ":" ++ show (sourceLine pos) ++ ":" ++ show (sourceColumn pos)
        gutter = replicate gutterW ' ' ++ " |"
        lineGutter = lineNumStr ++ " | "
        caret = replicate gutterW ' ' ++ " | " ++ replicate (max 0 (fromIntegral col)) ' ' ++ "^"
        msg = "    " ++ show err
    in Prelude.unlines ["", header, gutter, lineGutter ++ L.unpack lineContents, caret, msg]
