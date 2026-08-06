{-# LANGUAGE OverloadedStrings, ScopedTypeVariables #-}
module Main where

import System.Console.Haskeline
import System.Directory
import System.Environment (getArgs, lookupEnv)
import Data.Version (showVersion)
import Paths_tulam (version)
import System.FilePath ((</>), isExtensionOf, takeDirectory)
import System.Exit
import System.IO (hIsTerminalDevice, hPutStrLn, stderr, stdout)
import System.Process (readProcessWithExitCode)
import Control.Exception (Handler(..), SomeException, catches, throwIO)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict -- trying state monad transformer to maintain state
import State
import Control.Monad (zipWithM_, void, when, forM_, unless)
import Data.List (intercalate, partition, sort, sortBy, isPrefixOf)

import qualified Data.Text.IO as T (readFile)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL

import Surface
import Pipeline
import CaseOptimization (caseOptimizationPass, checkSealedExhaustiveness, terminationCheckPass, positivityCheckPass, coverageCheckPass)
import TypeCheck (typeCheckPass, typeAnnotatePass)
import TypeElaborate (elaborateExpr)
import TypeElaborate (typeElaboratePass)
-- addBinding, traceExpr, installDefaultHandlers are in Pipeline (imported unqualified)
import CLM (pprSummary)
import ElabCore (ElabLambda(..), validateStageRExpr)
import Backends.Bytecode.Runner (runBytecode, evalInteractive, compileToBytecodeDiagnostic, BytecodeResult(..))
import Logs
import Util.PrettyPrinting as TC
import ModuleSystem (loadModuleTree, loadFileQuiet, loadResolvedModules, baseModulePath, preludeModulePath, runModulePasses, extractDependencies, resolveModulePath, extractModulePath)
import Project
import qualified Data.Set as Set
import Interface (cacheVersion, toCachePath, ensureCacheDir)
import CLMOptimize (runCLMOptPasses, allCLMPasses, CLMOptPass(..))
import EffectLowering (effectElaborationPass)
import Backends.LLVM.NativeCompile (compileNative, CompileResult(..), NativeConfig(..), NativeDebugInfo(..), defaultNativeConfig)
import Backends.Bytecode.Module (dumpModule)
import Backends.Bytecode.Value (valToString)

import Text.Pretty.Simple (pPrint, pShow)

import Data.HashMap.Strict as Map
-- Data.List already imported above

import Parser as Lambda

-- need this 4-monad stack to make sure Haskeline works with our state monad
type InputTState = InputT IntState

-- | Print only when verbosity >= given level
logAt :: Verbosity -> String -> IntState ()
logAt minLevel msg =
    emitCompilerEvent minLevel stageDriver EventProgress "driver" msg Nothing []

-- | Print progress info (pass names, file loading) — requires Normal or higher
logProgress :: String -> IntState ()
logProgress = logAt Normal

-- | Print verbose/debug info — requires Verbose
logDetail :: String -> IntState ()
logDetail = logAt Verbose

processNew :: T.Text -> IntState ()
processNew line = do
    res <- runRegisteredPass (PassId "parse") (parseToplevel line)
    case res of
        Right ex -> do
            logDetail "Parsed one top-level expression."
            traceExpr ex
            addBinding ex
            flushLogs
            -- processSurfaceExpr ex -- processing expressions one by one
        Left err -> do
            -- it's not a top level expression, trying interactive expression
            res1 <- runRegisteredPass (PassId "parse") (parseExpr line)
            case res1 of
                Left err1 -> emitDiagnosticNow $
                    addNote ("Top-level parse attempt: " ++ show err) $
                    addHelp "Enter a complete declaration or expression using the surface syntax in LanguageReference.md." $
                    mkDiagnostic "TLC-PARSE-0001" stageParser SeverityError SyntaxDiagnostic
                      (parseErrorSourceInfo err1) "could not parse interactive input"
                      (parseErrorMessage err1)
                Right ex1 -> do
                    -- Desugar the expression (BinaryOp → App, IfThenElse → match, etc.)
                    let ex = desugarActions . desugarStringLiterals . afterparse $ traverseExpr afterparse ex1
                    -- Phase 2: Add Typed wrappers from environment info before bytecode compilation.
                    -- This gives mono type information for dispatch resolution in REPL expressions.
                    st <- get
                    let env = currentEnvironment st
                        ex' = elaborateExpr env Map.empty Nothing ex
                    result <- liftIO $ evalInteractive env st ex'
                    case result of
                        BCRunOK val -> liftIO $ putStrLn $ T.unpack (valToString val)
                        BCCompileError e -> liftIO $ putStrLn $ TC.as [TC.bold, TC.red] "Error: " ++ e
                        BCRuntimeError e -> liftIO $ putStrLn $ TC.as [TC.bold, TC.red] "Runtime error: " ++ e
                        BCDiagnostic diagnostic -> emitDiagnosticNow diagnostic
                        _ -> pure ()


showHelp :: IO ()
showHelp = do
    putStrLn $ TC.as [TC.bold, TC.underlined] "Available commands:"
    putStrLn ":h[elp]           -- this message"
    putStrLn ":q[uit]           -- quit"
    putStrLn ":a[ll]            -- list everything that was parsed, -d - in core format"
    putStrLn ":l[oad] <name>    -- load and interpret file <name>"
    putStrLn ":s[et] <command>  -- set environment and feedback controls"
    putStrLn ":s diagnostic-detail concise|normal|detailed|explain"
    putStrLn ":s verbosity silent|errors|warnings|normal|verbose|trace"
    putStrLn ":s remarks off|summary|optimization|missed|all"
    putStrLn ":s message-format human|short|jsonl|sarif"
    putStrLn ":s color auto|always|never  -- :s max-errors N"
    putStrLn ":explain <code>    -- explain a stable compiler diagnostic"
    putStrLn ":stages            -- list all compiler stages and status"
    putStrLn ":report            -- show feedback settings and compiler status"
    putStrLn ":s optimize on/off      -- toggle all CLM optimization passes"
    putStrLn ":s opt:list             -- show all passes with status"
    putStrLn ":s opt:<name> on/off    -- toggle individual pass"
    putStrLn ":s opt:none             -- disable all passes"
    putStrLn ":e[nv]            -- show current environment"
    putStrLn ":clm              -- show CLM (core list machine) format functions"
    putStrLn ":clm-raw          -- show pre-optimization CLM (raw)"
    putStrLn ":inspect <name>        -- show full detail of a type, function, or constructor"
    putStrLn ":list <types, functions, constructors, targets> [-d] -- list all global functions / types / constructors / target decls"
    putStrLn ":cache status         -- show module cache stats"
    putStrLn ":cache clear          -- delete all cached modules"
    putStrLn ":cache rebuild        -- clear cache and recompile all modules"
    -- putStrLn ":i[nfo] <name>    -- find and show a top-level binding with <name>"
    -- putStrLn ":types            -- list all types"
    -- putStrLn ":compile          -- compile currently loaded program"
    -- putStrLn ":r[un] <f name>   -- execute expression with a given name that's already loaded. 'main' by detault."
        

_pprSomethingEnv sel str = do
    liftIO $ putStrLn str
    smth <- get >>= \s -> pure ( (sel . currentEnvironment) s)
    let tkeys = Map.keys smth
    liftIO $ mapM_ (fenv1 smth) tkeys
    where fenv1 ts tk = do
                        let (Just tt) = Map.lookup tk ts
                        putStrLn $ (TC.as [bold,green] (tk ++ ":")) ++ "\n  " ++ (ppr tt)

-- | Pretty-print a function signature (no body)
pprFuncSig :: String -> Lambda -> String
pprFuncSig name lam =
    "  " ++ TC.as [bold, green] name
    ++ pprSigParams (params lam) (lamType lam) (body lam)

-- | Show params and return type, handling implicit-param wrapper lambdas
pprSigParams :: [Var] -> Expr -> Expr -> String
pprSigParams outerPs (Function innerLam) _ =
    -- Implicit-param function: show [outer] (inner_params) : inner_return
    " " ++ showListSqBr ppr outerPs
    ++ showListRoBr ppr (params innerLam)
    ++ pprTyp (lamType innerLam)
pprSigParams ps retTy _ =
    -- Regular function
    (if Prelude.null ps then "" else " " ++ showListRoBr ppr ps)
    ++ pprTyp retTy

-- | Pretty-print a type definition (summary, not full body)
pprTypeDef :: String -> Expr -> String
pprTypeDef name expr = case expr of
    SumType lam ->
        "  " ++ TC.as [bold, cyan] "type " ++ TC.as [bold] (lamName lam)
        ++ pprTypeParams (params lam)
        ++ " = " ++ pprConsNames (body lam)
    Structure lam si ->
        "  " ++ TC.as [bold, yellow] (pprStructKind (structKind si) ++ " ")
        ++ TC.as [bold] (lamName lam)
        ++ pprTypeParams (params lam)
        ++ pprExtends (structExtends si)
        ++ pprRequires (structRequires si)
        ++ pprMethodNames (body lam)
    Primitive lam ->
        "  " ++ TC.as [bold, magenta] "primitive "
        ++ TC.as [bold] (lamName lam)
        ++ pprTypeParams (params lam)
        ++ pprTyp (lamType lam)
    ClassDecl lam ci ->
        "  " ++ TC.as [bold, magenta] (pprClassMod (classModifier ci) ++ "class ")
        ++ TC.as [bold] (lamName lam)
        ++ pprTypeParams (params lam)
        ++ pprClassParent (classParent ci)
        ++ pprMethodNames (body lam)
    _ -> "  " ++ TC.as [bold] name ++ pprTyp expr

-- | Show type parameters
pprTypeParams :: [Var] -> String
pprTypeParams [] = ""
pprTypeParams ps = showListRoBr ppr ps

-- | Extract just constructor names from a Constructors body
pprConsNames :: Expr -> String
pprConsNames (Constructors cs) = intercalate " | " (Prelude.map (\lam -> TC.as [bold] (lamName lam)) cs)
pprConsNames e = ppr e

-- | Extract method/function names from a DeclBlock or body
pprMethodNames :: Expr -> String
pprMethodNames (DeclBlock exprs) =
    let names = [lamName lam | Function lam <- exprs]
              ++ [lamName lam | Law lam _ <- exprs]
    in if Prelude.null names then ""
       else TC.as [dim] (" { " ++ intercalate ", " names ++ " }")
pprMethodNames _ = ""

-- | Pretty-print a constructor entry
pprConsDef :: String -> Lambda -> Int -> String
pprConsDef name lam tag =
    "  " ++ TC.as [bold, yellow] name
    ++ TC.as [dim] (" #" ++ show tag)
    ++ (if Prelude.null (params lam) then ""
        else " " ++ showListRoBr ppr (params lam))
    ++ pprTyp (lamType lam)

-- | List types with nice formatting
listTypes :: IntState ()
listTypes = do
    liftIO $ putStrLn $ "\n" ++ TC.as [bold, underlined] "Types"
    types' <- gets (types . currentEnvironment)
    let sorted = sort (Map.keys types')
    liftIO $ mapM_ (\k -> let Just v = Map.lookup k types' in putStrLn (pprTypeDef k v)) sorted
    liftIO $ putStrLn $ TC.as [dim] ("  (" ++ show (length sorted) ++ " types)")

-- | List functions with nice formatting (signature only, no body)
listFunctions :: IntState ()
listFunctions = do
    liftIO $ putStrLn $ "\n" ++ TC.as [bold, underlined] "Functions"
    lambdas' <- gets (topLambdas . currentEnvironment)
    let sorted = sort (Map.keys lambdas')
    liftIO $ mapM_ (\k -> let Just v = Map.lookup k lambdas' in putStrLn (pprFuncSig k v)) sorted
    liftIO $ putStrLn $ TC.as [dim] ("  (" ++ show (length sorted) ++ " functions)")

-- | List constructors with nice formatting
listConstructors :: IntState ()
listConstructors = do
    liftIO $ putStrLn $ "\n" ++ TC.as [bold, underlined] "Constructors"
    cons' <- gets (constructors . currentEnvironment)
    let sorted = sort (Map.keys cons')
    liftIO $ mapM_ (\k -> let Just (lam, tag) = Map.lookup k cons' in putStrLn (pprConsDef k lam tag)) sorted
    liftIO $ putStrLn $ TC.as [dim] ("  (" ++ show (length sorted) ++ " constructors)")

-- ===================== :inspect — full detail, multi-line pretty printer =====================

-- | Indented, multi-line pretty print for a Lambda
ppLambdaFull :: Int -> Lambda -> String
ppLambdaFull ind lam =
    indent ind ++ TC.as [bold, green] (lamName lam) ++ " "
    ++ showListRoBr ppr (params lam)
    ++ pprTyp (lamType lam)
    ++ ppBody ind (body lam)

-- | Pretty-print body with proper indentation
ppBody :: Int -> Expr -> String
ppBody _ UNDEFINED = ""
ppBody ind Intrinsic = " = " ++ TC.as [bold, cyan] "intrinsic"
ppBody ind Derive = " = " ++ TC.as [bold, cyan] "derive"
ppBody ind (DeclBlock exprs) = " =\n" ++ unlines' (Prelude.map (ppExprFull (ind + 2)) exprs)
ppBody ind (Constructors cs) = " =\n" ++ intercalate "\n" (Prelude.map (ppConsLamFull (ind + 2)) cs)
ppBody ind (PatternMatches ps) = " =\n" ++ indent (ind + 2) ++ "match\n"
    ++ unlines' (Prelude.map (\c -> indent (ind + 2) ++ "| " ++ ppCaseFull (ind + 4) c) ps)
ppBody ind expr = " = " ++ ppExprFull ind expr

-- | Pretty-print a constructor Lambda in a sum type
ppConsLamFull :: Int -> Lambda -> String
ppConsLamFull ind lam =
    indent ind ++ "| " ++ TC.as [bold, yellow] (lamName lam)
    ++ (if Prelude.null (params lam) then "" else showListRoBr ppr (params lam))
    ++ pprTyp (lamType lam)

-- | Full multi-line pretty-print for any Expr
ppExprFull :: Int -> Expr -> String
ppExprFull ind (Function lam) =
    indent ind ++ TC.as [bold, red] "function " ++ ppLambdaInline ind lam
ppExprFull ind (Action lam) =
    indent ind ++ TC.as [bold, blue] "action " ++ ppLambdaInline ind lam
ppExprFull ind (Value v ex) =
    indent ind ++ TC.as [bold, magenta] "value " ++ ppr v
    ++ if ex == UNDEFINED then "" else " = " ++ ppr ex
ppExprFull ind (Law lam ex) =
    indent ind ++ TC.as [bold, cyan] "law " ++ TC.as [bold] (lamName lam) ++ " "
    ++ showListRoBr ppr (params lam)
    ++ pprTyp (lamType lam)
    ++ " = " ++ ppr ex
ppExprFull ind (SumType lam) =
    indent ind ++ TC.as [bold, cyan] "type " ++ TC.as [bold] (lamName lam)
    ++ pprTypeParams (params lam)
    ++ pprTyp (lamType lam)
    ++ ppBody ind (body lam)
ppExprFull ind (Structure lam si) =
    indent ind ++ TC.as [bold, yellow] (pprStructKind (structKind si) ++ " ")
    ++ TC.as [bold] (lamName lam) ++ " "
    ++ pprTypeParams (params lam)
    ++ pprExtends (structExtends si)
    ++ pprRequires (structRequires si)
    ++ ppBody ind (body lam)
ppExprFull ind (Instance nm mTag targs impls reqs) =
    indent ind ++ TC.as [bold, green] "instance " ++ nm
    ++ showListRoBr ppr targs
    ++ maybe "" (\t -> " as " ++ t) mTag
    ++ pprRequires reqs ++ " =\n"
    ++ unlines' (Prelude.map (ppExprFull (ind + 2)) impls)
ppExprFull ind (ClassDecl lam ci) =
    indent ind ++ TC.as [bold, magenta] (pprClassMod (classModifier ci) ++ "class ")
    ++ TC.as [bold] (lamName lam) ++ " "
    ++ pprTypeParams (params lam)
    ++ pprClassParent (classParent ci)
    ++ ppBody ind (body lam)
ppExprFull ind (Primitive lam) =
    indent ind ++ TC.as [bold, magenta] "primitive "
    ++ TC.as [bold] (lamName lam)
    ++ pprTypeParams (params lam) ++ pprTyp (lamType lam)
ppExprFull ind (EffectDecl nm ps reqs ops) =
    indent ind ++ TC.as [bold, cyan] "effect " ++ nm ++ showListRoBr ppr ps
    ++ (if Prelude.null reqs then "" else " requires " ++ showListPlainSep ppr ", " reqs)
    ++ " =\n"
    ++ unlines' (Prelude.map (\o -> ppExprFull (ind + 2) (Function o)) ops)
ppExprFull ind (Repr nm tp def fns _inv) =
    indent ind ++ TC.as [bold, magenta] "repr " ++ ppr nm ++ " as " ++ ppr tp
    ++ (if def then " default" else "") ++ " where\n"
    ++ unlines' (Prelude.map (ppExprFull (ind + 2)) fns)
ppExprFull ind (FixityDecl assoc prec ops) =
    indent ind ++ pprAssocLocal assoc ++ " " ++ show prec ++ " "
    ++ showListPlainSep (\o -> "(" ++ o ++ ")") ", " ops
ppExprFull ind e = indent ind ++ ppr e

-- | Lambda printed inline (for method declarations inside a body)
ppLambdaInline :: Int -> Lambda -> String
ppLambdaInline ind lam =
    TC.as [bold] (lamName lam) ++ " "
    ++ showListRoBr ppr (params lam)
    ++ pprTyp (lamType lam)
    ++ ppInlineBody ind (body lam)

-- | Body for inline lambdas — short bodies stay on same line
ppInlineBody :: Int -> Expr -> String
ppInlineBody _ UNDEFINED = ""
ppInlineBody _ Intrinsic = " = " ++ TC.as [bold, cyan] "intrinsic"
ppInlineBody _ Derive = " = " ++ TC.as [bold, cyan] "derive"
ppInlineBody ind (PatternMatches ps) = " =\n"
    ++ unlines' (Prelude.map (\c -> indent (ind + 4) ++ "| " ++ ppCaseFull (ind + 6) c) ps)
ppInlineBody ind expr
    | length (ppr expr) < 60 = " = " ++ ppr expr
    | otherwise = " =\n" ++ indent (ind + 4) ++ ppr expr

-- | Pretty-print a case branch
ppCaseFull :: Int -> Expr -> String
ppCaseFull ind (CaseOf vars body _) =
    showListPlainSep ppVarCaseOf ", " vars ++ " -> " ++ ppr body
ppCaseFull ind (ExpandedCase checks body _) =
    showListPlainSep ppr ", " checks ++ " -> " ++ ppr body
ppCaseFull ind e = ppr e

pprAssocLocal :: Assoc -> String
pprAssocLocal AssocLeft  = "infixl"
pprAssocLocal AssocRight = "infixr"
pprAssocLocal AssocNone  = "infix"

-- | Indentation helper
indent :: Int -> String
indent n = replicate n ' '

-- | Join lines without trailing newline
unlines' :: [String] -> String
unlines' = intercalate "\n"

-- | The :inspect command — look up a name in all environments and pretty-print it
inspectName :: String -> IntState ()
inspectName name = do
    env <- gets currentEnvironment
    let foundType = Map.lookup name (types env)
        foundFunc = Map.lookup name (topLambdas env)
        foundCons = Map.lookup name (constructors env)
        foundInst = findInstances name env
        foundClm  = Map.lookup name (clmLambdas env)
    let noneFound = not (isJust' foundType) && not (isJust' foundFunc)
                  && not (isJust' foundCons) && Prelude.null foundInst
                  && not (isJust' foundClm)
    if noneFound
      then liftIO $ putStrLn $ TC.as [red] ("  Not found: " ++ name)
      else do
        -- Type definition
        case foundType of
          Just expr -> liftIO $ do
            putStrLn $ TC.as [bold, underlined] "Type"
            putStrLn $ ppExprFull 2 expr
            putStrLn ""
          Nothing -> return ()
        -- Top-level function
        case foundFunc of
          Just lam -> liftIO $ do
            putStrLn $ TC.as [bold, underlined] "Function"
            putStrLn $ ppLambdaFull 2 lam
            putStrLn ""
          Nothing -> return ()
        -- Constructor
        case foundCons of
          Just (lam, tag) -> liftIO $ do
            putStrLn $ TC.as [bold, underlined] "Constructor"
            putStrLn $ indent 2 ++ TC.as [bold, yellow] name
              ++ TC.as [dim] (" (tag " ++ show tag ++ ")")
              ++ " " ++ showListRoBr ppr (params lam)
              ++ pprTyp (lamType lam)
            putStrLn ""
          Nothing -> return ()
        -- Instance lambdas containing this name
        if not (Prelude.null foundInst)
          then liftIO $ do
            putStrLn $ TC.as [bold, underlined] "Instances"
            mapM_ (\(key, lam) -> do
              putStrLn $ indent 2 ++ TC.as [bold, green] (prettyInstanceKey key)
              putStrLn $ ppLambdaFull 4 lam
              ) foundInst
            putStrLn ""
          else return ()
        -- CLM lambda
        case foundClm of
          Just clm -> liftIO $ do
            putStrLn $ TC.as [bold, underlined] "CLM"
            putStrLn $ indent 2 ++ ppr clm
            putStrLn ""
          Nothing -> return ()
  where
    isJust' Nothing = False
    isJust' (Just _) = True

-- | Find instance lambdas whose key starts with the given function name
findInstances :: String -> Environment -> [(String, Lambda)]
findInstances name env =
    [(k, lam) | (k, lam) <- Map.toList (instanceLambdas env),
                name `isPrefixOf` k,
                -- make sure it's an exact function name match (followed by \0 or end)
                length k == length name || (k !! length name) == '\0']

-- | Format instance key for display: "func\0Type1\0Type2" -> "func(Type1, Type2)"
prettyInstanceKey :: String -> String
prettyInstanceKey key = case break (== '\0') key of
    (func, [])   -> func
    (func, rest) -> func ++ "(" ++ intercalate ", " (splitOn '\0' (Prelude.tail rest)) ++ ")"
  where
    splitOn _ [] = []
    splitOn c s  = let (w, rest) = break (== c) s
                   in w : case rest of
                            []    -> []
                            (_:r) -> splitOn c r

processCommand :: [String] -> IntState ()
processCommand (":help":_) = liftIO showHelp
processCommand (":quit":_) = liftIO $ putStrLn "Goodbye." >> exitSuccess
processCommand (":load":[]) = emitDiagnosticNow $
    addHelp "Use :load <file>." (mkDiagnostic "TLC-CLI-0001" stageDriver SeverityError
      GeneralDiagnostic SourceInteractive "missing file for :load" "No source file was provided.")
processCommand (":load":file:_) = loadFileNew file
processCommand (":set":s:xs) = processSet s xs
processCommand (":compile":"native":args) = compileNativeCmd args False
processCommand (":compile":"native-ir":args) = compileNativeCmd args True
processCommand (":compile":_) = liftIO $ putStrLn "Usage: :compile native [funcName] | :compile native-ir [funcName]"
processCommand (":bc":"run":args) = runBytecodeCmd args
processCommand (":bc":"disasm":args) = disasmBytecodeCmd args
processCommand (":bc":_) = liftIO $ putStrLn "Usage: :bc run <funcName> | :bc disasm <funcName>"
processCommand (":inspect":name:_) = inspectName name
processCommand (":inspect":_) = liftIO $ putStrLn "Usage: :inspect <name>"
processCommand (":explain":code:_) = case explainDiagnosticCode code of
    Just explanation -> liftIO $ putStrLn (code ++ ": " ++ explanation)
    Nothing -> emitDiagnosticNow $ addHelp "Use :stages to inspect pipeline coverage."
      (mkDiagnostic "TLC-CLI-0001" stageDriver SeverityError GeneralDiagnostic
        SourceInteractive "unknown diagnostic code" code)
processCommand (":explain":_) = emitDiagnosticNow $
    addHelp "Use :explain TLC-AREA-NNNN." (mkDiagnostic "TLC-CLI-0001" stageDriver
      SeverityError GeneralDiagnostic SourceInteractive "missing diagnostic code" "")
processCommand (":stages":_) = liftIO $ mapM_ printStage allStages
  where
    printStage descriptor = do
      putStrLn $ unStageId (stageId descriptor) ++ "\t" ++ show (stageStatus descriptor)
        ++ "\t" ++ stageLabel descriptor ++ "\t" ++ stageOwner descriptor
      mapM_ printPass [pass | pass <- allCompilerPasses, passStage pass == stageId descriptor]
    printPass descriptor = putStrLn $ "  " ++ unPassId (passId descriptor) ++ "\t"
      ++ show (passStatus descriptor) ++ "\t" ++ passLabel descriptor
processCommand (":report":_) = printCompilerReport

-- T1.5 diagnostic retained under its original command name for compatibility.
processCommand (":stage-r-holes":_) = do
    env <- gets currentEnvironment
    let allLams = Map.toList (topLambdasR env) ++ Map.toList (instanceLambdasR env)
        issues = [(n, issue) | (n, lam) <- allLams
                    , issue <- validateStageRExpr (elabLamBody lam)]
    case issues of
      [] -> liftIO $ putStrLn "Stage-R is closed and all executable-body invariants pass."
      _  -> do
        liftIO $ putStrLn $ "Stage-R invariant failures: " ++ show (Prelude.length issues)
        liftIO $ mapM_ (\(n, issue) -> putStrLn $ "  " ++ n ++ ": " ++ issue) (Prelude.take 30 issues)
        when (Prelude.length issues > 30) $
          liftIO $ putStrLn $ "  ... (" ++ show (Prelude.length issues - 30) ++ " more)"
processCommand (":list":"types":"-d":_) = do
    liftIO $ putStrLn "\n--------------- TYPES ----------------"
    types <- get >>= \s -> pure ( (types . currentEnvironment) s)
    liftIO $ mapM (\t -> pPrint t) types
    return ()
processCommand (":list":"functions":"-d":_) = do
    liftIO $ putStrLn "\n--------------- LAMBDAS ----------------"
    lambdas <- get >>= \s -> pure ( (topLambdas . currentEnvironment) s)
    liftIO $ mapM (\t -> pPrint t) lambdas
    return ()
processCommand (":list":"constructors":"-d":_) = do
    liftIO $ putStrLn "\n--------------- CONSTRUCTORS ----------------"
    cons <- get >>= \s -> pure ( (constructors . currentEnvironment) s)
    liftIO $ mapM (\t -> pPrint t) cons
    return ()
processCommand (":env":"-d":_) = do
    fl <- gets currentFlags
    liftIO $ print fl
    processCommand (":list":"types":"-d":[])
    processCommand (":list":"constructors":"-d":[])
    processCommand (":list":"functions":"-d":[])

processCommand (":list":"types":_) = listTypes
processCommand (":list":"functions":_) = listFunctions
processCommand (":list":"constructors":_) = listConstructors
processCommand (":list":"targets":_) = do
    env <- gets (currentEnvironment)
    let tInst = targetInstances env
        tHand = targetHandlers env
        tExtn = targetExterns env
    if Map.null tInst && Map.null tHand && Map.null tExtn
    then liftIO $ putStrLn "No target declarations loaded."
    else do
        forM_ (Map.toList tExtn) $ \(tgt, extMap) -> do
            liftIO $ putStrLn $ TC.as [bold, green] ("\nTarget: " ++ tgt ++ " — extern functions (" ++ show (Map.size extMap) ++ "):")
            forM_ (Map.toList extMap) $ \(nm, (_, _, spec)) ->
                liftIO $ putStrLn $ "  " ++ nm ++ case spec of
                    Nothing -> ""
                    Just (kind, s) -> " = " ++ kind ++ " \"" ++ s ++ "\""
        forM_ (Map.toList tInst) $ \(tgt, instMap) -> do
            liftIO $ putStrLn $ TC.as [bold, green] ("\nTarget: " ++ tgt ++ " — instances (" ++ show (Map.size instMap) ++ "):")
            forM_ (Map.keys instMap) $ \key ->
                liftIO $ putStrLn $ "  " ++ key
        forM_ (Map.toList tHand) $ \(tgt, handMap) -> do
            liftIO $ putStrLn $ TC.as [bold, green] ("\nTarget: " ++ tgt ++ " — handlers (" ++ show (Map.size handMap) ++ "):")
            forM_ (Map.toList handMap) $ \(nm, (eff, _, _)) ->
                liftIO $ putStrLn $ "  " ++ nm ++ " : " ++ eff

processCommand (":clm":"-d":_) = do
    liftIO $ putStrLn "\n--------------- CLM LAMBDAS ----------------"
    res <- get >>= \s -> pure ( (clmLambdas . currentEnvironment) s)
    let fkeys = Map.keys res
    liftIO $ mapM_ (fenv1 res) fkeys
    where fenv1 ts tk = do 
                        let (Just tt) = Map.lookup tk ts
                        putStrLn $ (TC.as [bold,green] (tk ++ ":")) ++ "\n  "
                        pPrint tt


processCommand (":clm":_) = do
    liftIO $ putStrLn "\n--------------- CLM LAMBDAS ----------------"
    res <- get >>= \s -> pure ( (clmLambdas . currentEnvironment) s)
    let fkeys = Map.keys res
    liftIO $ mapM_ (fenv1 res) fkeys
    where fenv1 ts tk = do
                        let (Just tt) = Map.lookup tk ts
                        putStrLn $ (TC.as [bold,green] (tk ++ ":"))
                        putStrLn $ ppr tt

processCommand (":clm-raw":_) = do
    liftIO $ putStrLn "\n--------------- RAW CLM LAMBDAS (pre-optimization) ----------------"
    res <- get >>= \s -> pure ( (rawCLMLambdas . currentEnvironment) s)
    if Map.null res
        then liftIO $ putStrLn "(no raw CLM snapshot — optimization may be disabled)"
        else do
            let fkeys = Map.keys res
            liftIO $ mapM_ (fenv1 res) fkeys
    where fenv1 ts tk = do
                        let (Just tt) = Map.lookup tk ts
                        putStrLn $ (TC.as [bold,green] (tk ++ ":"))
                        putStrLn $ ppr tt


processCommand (":env":_) = do
    fl <- gets currentFlags
    liftIO $ print fl
    processCommand (":list":"types":[])
    processCommand (":list":"constructors":[])
    processCommand (":list":"functions":[])
    
processCommand (":all":"-d":_) = do 
    mod <- get >>= \s -> pure (parsedModule s)
    liftIO (mapM_ (\(ex,_) -> pPrint ex ) mod )
    --processCommand ([":types"]) >> processCommand ([":functions"])
processCommand (":all":_) = do
    mod <- get >>= \s -> pure (parsedModule s)
    liftIO (mapM_ (\(ex,_) -> (putStrLn . ppr) ex ) mod )
    
   

{- 
liftIO $ putStrLn "\n--------------- JS REALM ----------------"
    jsp <- get >>= \s -> pure ( (outProgram . currentEnvironment) s)
    liftIO $ mapM_ putStrLn jsp
-}

processCommand (":cache":"status":_) = do
    let dir = ".tulam-cache/v" ++ show cacheVersion
    exists <- liftIO $ doesDirectoryExist dir
    if not exists then liftIO $ putStrLn "No cache directory found."
    else do
        files <- liftIO $ listDirectory dir
        let tliFiles = Prelude.filter (\f -> drop (Prelude.length f - 4) f == ".tli") files
        liftIO $ putStrLn $ "Cache: " ++ dir ++ "/"
        liftIO $ putStrLn $ "  " ++ show (length tliFiles) ++ " cached modules"
        st <- get
        let hashes = moduleSourceHashes st
        liftIO $ putStrLn $ "  " ++ show (Map.size hashes) ++ " source hashes tracked"

processCommand (":cache":"clear":_) = do
    let dir = ".tulam-cache"
    exists <- liftIO $ doesDirectoryExist dir
    if not exists then liftIO $ putStrLn "No cache to clear."
    else do
        liftIO $ removeDirectoryRecursive dir
        liftIO $ putStrLn "Cache cleared."

processCommand (":cache":"rebuild":_) = do
    liftIO $ putStrLn "Clearing cache and reloading all modules..."
    let dir = ".tulam-cache"
    exists <- liftIO $ doesDirectoryExist dir
    when exists $ liftIO $ removeDirectoryRecursive dir
    -- Reset state and reload from scratch
    modify (\s -> s { moduleSourceHashes = Map.empty })
    liftIO $ ensureCacheDir
    loadModuleTree baseModulePath
    liftIO $ putStrLn "Cache rebuilt."

processCommand (":cache":_) = liftIO $ do
    putStrLn ":cache status   -- show cache stats"
    putStrLn ":cache clear    -- delete all cached modules"
    putStrLn ":cache rebuild  -- clear cache and recompile all modules"

processCommand (":q":_) = processCommand [":quit"]
processCommand (":h":_) = processCommand [":help"]
processCommand (":a":"-d":_) = processCommand [":all","-d"]
processCommand (":a":_) = processCommand [":all"]
processCommand (":l":xs) = processCommand (":load":xs)
processCommand (":i":xs) = processCommand (":info":xs)
processCommand (":s":xs) = processCommand (":set":xs)
processCommand (":e":xs) = processCommand (":env":xs)

processCommand _ = liftIO $ putStrLn "Unknown command. Type :h[elp] to show available list."

printCompilerReport :: IntState ()
printCompilerReport = do
    state <- get
    let flags = currentFlags state
        countStatus wanted = length [stage | stage <- allStages, stageStatus stage == wanted]
    liftIO $ putStrLn $ unlines
      [ "Compiler feedback report"
      , "  diagnostic detail: " ++ show (diagnosticDetail flags)
      , "  verbosity: " ++ show (verbosity flags)
      , "  remarks: " ++ show (remarkLevel flags)
      , "  message format: " ++ show (messageFormat flags)
      , "  color: " ++ show (colorMode flags)
      , "  max errors: " ++ show (maxErrors flags)
      , "  floating-point contraction: " ++ fpContractModeName (fpContractMode flags)
      , "  compiler errors: " ++ show (tcErrorCount state)
      , "  artifact blocked: " ++ maybe "no" ("yes (" ++) (compilationBlocked state)
          ++ maybe "" (const ")") (compilationBlocked state)
      , "  stages: " ++ show (countStatus StageImplemented) ++ " implemented, "
          ++ show (countStatus StageFoundation) ++ " foundation, "
          ++ show (countStatus StagePlanned) ++ " planned"
      ]

-- | Compile function(s) to native binary via LLVM backend.
compileNativeCmd :: [String] -> Bool -> IntState ()
compileNativeCmd args emitIR = do
    st <- get
    let env = currentEnvironment st
    -- Check if Native.tl is loaded
    case Map.lookup "native" (targetExterns env) of
        Nothing -> emitDiagnosticNow $ addHelp "Run :load lib/Backend/LLVM/Native.tl."
          (mkDiagnostic "TLC-TARGET-0001" stageTargetPlanning SeverityError TargetDiagnostic
            SourceInteractive "native target is unavailable" "The native target provider is not loaded.")
        Just _ -> do
            let funcNames = args
                config = defaultNativeConfig
                    { ncEmitIR = emitIR
                    , ncFPContract = fpContractMode (currentFlags st)
                    , ncEntryPoint = case funcNames of
                        [f] -> Just f
                        _   -> Nothing
                    }
            result <- liftIO $ compileNative env st config funcNames
            case result of
                CompileOK path -> liftIO $ putStrLn $ TC.as [TC.bold, TC.green] "Compiled: " ++ path
                CompileIR ir   -> liftIO $ putStr ir
                CompileError e -> emitDiagnosticNow $ mkDiagnostic "TLC-LLVM-0001" stageLLVM
                  SeverityError TargetDiagnostic SourceInteractive "native compilation failed" e
                CompileDiagnostic diagnostic -> emitDiagnosticNow diagnostic

-- | Run function(s) via bytecode VM.
runBytecodeCmd :: [String] -> IntState ()
runBytecodeCmd [] = liftIO $ putStrLn "Usage: :bc run <funcName> [funcName2 ...]"
runBytecodeCmd args = do
    st <- get
    let env = currentEnvironment st
    result <- liftIO $ runBytecode env st args
    case result of
        BCRunOK val    -> liftIO $ putStrLn $ TC.as [TC.bold, TC.green] "Result: " ++ show val
        BCCompileError e -> emitDiagnosticNow $ mkDiagnostic "TLC-BC-0001" stageBytecode
          SeverityError TargetDiagnostic SourceInteractive "bytecode compilation failed" e
        BCRuntimeError e -> emitDiagnosticNow $ mkDiagnostic "TLC-RUN-0001" stageBytecodeRuntime
          SeverityError RuntimeDiagnostic SourceInteractive "bytecode execution failed" e
        BCDiagnostic diagnostic -> emitDiagnosticNow diagnostic
        BCDisassembly d  -> liftIO $ putStr d

-- | Disassemble function(s) to bytecode.
disasmBytecodeCmd :: [String] -> IntState ()
disasmBytecodeCmd [] = liftIO $ putStrLn "Usage: :bc disasm <funcName> [funcName2 ...]"
disasmBytecodeCmd args = do
    st <- get
    let env = currentEnvironment st
    case compileToBytecodeDiagnostic env st args of
        Left diagnostic -> emitDiagnosticNow diagnostic
        Right bm -> liftIO $ putStr (dumpModule bm)

-- various environment settings
-- processSet :: String -> IntState ()
processSet "strict" _ = do
    modify (\st -> st { currentFlags = (currentFlags st) { strict = True} } )
    liftIO $ putStrLn $ "Set interpretation mode to " ++ TC.as [TC.bold] "strict"

processSet "lazy" _ = do
    modify (\st -> st { currentFlags = (currentFlags st) { strict = False} } )
    liftIO $ putStrLn $ "Set interpretation mode to " ++ TC.as [TC.bold] "lazy"

processSet "pretty" _ = do
    modify (\st -> st { currentFlags = (currentFlags st) { pretty = True} } )
    liftIO $ putStrLn $ "Set " ++ TC.as [TC.bold] "pretty printing on"

processSet "show" _ = do
    modify (\st -> st { currentFlags = (currentFlags st) { pretty = False} } )
    liftIO $ putStrLn $ "Set " ++ TC.as [TC.bold] "pretty printing off"

processSet "trace" ("on":_) = do
    modify (\st -> st { currentFlags = (currentFlags st) { tracing = True} } )
    liftIO $ putStrLn $ "Set " ++ TC.as [TC.bold] "tracing on"
    
processSet "trace" ("off":_) = do
    modify (\st -> st { currentFlags = (currentFlags st) { tracing = False} } )
    liftIO $ putStrLn $ "Set " ++ TC.as [TC.bold] "tracing off"

processSet "verbose" ("on":_) = do
    modify (\st -> st { currentFlags = (currentFlags st) { verbosity = Verbose} } )
    liftIO $ putStrLn $ "Set " ++ TC.as [TC.bold] "verbosity verbose"

processSet "verbose" ("off":_) = do
    modify (\st -> st { currentFlags = (currentFlags st) { verbosity = Normal} } )
    liftIO $ putStrLn $ "Set " ++ TC.as [TC.bold] "verbosity normal"

processSet "verbosity" (level:_) = case level of
    "silent"   -> setV Silent
    "errors"   -> setV Errors
    "warnings" -> setV Warnings
    "normal"   -> setV Normal
    "verbose"  -> setV Verbose
    "trace"    -> setV Trace
    _          -> liftIO $ putStrLn "Usage: :s verbosity silent|errors|warnings|normal|verbose|trace"
  where
    setV v = do
        modify (\st -> st { currentFlags = (currentFlags st) { verbosity = v } })
        liftIO $ putStrLn $ "Set " ++ TC.as [TC.bold] ("verbosity " ++ show v)

processSet "errors" ("on":_) = do
    modify (\st -> st { currentFlags = (currentFlags st) { showErrors = True } })
    liftIO $ putStrLn $ "Set " ++ TC.as [TC.bold] "errors on"
processSet "errors" ("off":_) = do
    modify (\st -> st { currentFlags = (currentFlags st) { showErrors = False } })
    liftIO $ putStrLn $ "Set " ++ TC.as [TC.bold] "errors off"

processSet "warnings" ("on":_) = do
    modify (\st -> st { currentFlags = (currentFlags st) { showWarnings = True } })
    liftIO $ putStrLn $ "Set " ++ TC.as [TC.bold] "warnings on"
processSet "warnings" ("off":_) = do
    modify (\st -> st { currentFlags = (currentFlags st) { showWarnings = False } })
    liftIO $ putStrLn $ "Set " ++ TC.as [TC.bold] "warnings off"

processSet "diagnostic-detail" (value:_) = case parseDetail value of
    Just detail -> setFeedback (\f -> f { diagnosticDetail = detail }) "diagnostic detail" value
    Nothing -> feedbackUsage "diagnostic-detail concise|normal|detailed|explain"
processSet "message-format" (value:_) = case parseFormat value of
    Just format -> setFeedback (\f -> f { messageFormat = format }) "message format" value
    Nothing -> feedbackUsage "message-format human|short|jsonl|sarif"
processSet "color" (value:_) = case parseColor value of
    Just mode -> do
      enabled <- liftIO (resolveColor mode)
      modify (\st -> st { currentFlags = (currentFlags st)
        { colorMode = mode, diagnosticColorEnabled = enabled } })
      liftIO (TC.setAnsiEnabled enabled)
      liftIO $ putStrLn ("Set color " ++ value)
    Nothing -> feedbackUsage "color auto|always|never"
processSet "remarks" (value:_) = case parseRemarks value of
    Just remarks -> setFeedback (\f -> f { remarkLevel = remarks }) "remarks" value
    Nothing -> feedbackUsage "remarks off|summary|optimization|missed|all"
processSet "max-errors" (value:_) = case reads value of
    [(n, "")] | n >= (0 :: Int) -> setFeedback (\f -> f { maxErrors = n }) "max errors" value
    _ -> feedbackUsage "max-errors N (N >= 0; 0 means unlimited)"

processSet "positivity" (arg:_) = setSafetyPolicyCmd "positivity" arg (\p fs -> fs { safePositivity = p })
processSet "termination" (arg:_) = setSafetyPolicyCmd "termination" arg (\p fs -> fs { safeTermination = p })
processSet "coverage"    (arg:_) = setSafetyPolicyCmd "coverage"    arg (\p fs -> fs { safeCoverage = p })
processSet "purity"      (arg:_) = setSafetyPolicyCmd "purity"      arg (\p fs -> fs { safePurity = p })
processSet "orphan"      (arg:_) = setSafetyPolicyCmd "orphan"      arg (\p fs -> fs { safeOrphan = p })

-- New unified command: :s safety <key> error|warn|off
processSet "safety" (key:arg:_) = case key of
    "positivity"  -> setSafetyPolicyCmd "positivity"  arg (\p fs -> fs { safePositivity = p })
    "termination" -> setSafetyPolicyCmd "termination" arg (\p fs -> fs { safeTermination = p })
    "coverage"    -> setSafetyPolicyCmd "coverage"    arg (\p fs -> fs { safeCoverage = p })
    "purity"      -> setSafetyPolicyCmd "purity"      arg (\p fs -> fs { safePurity = p })
    "orphan"      -> setSafetyPolicyCmd "orphan"      arg (\p fs -> fs { safeOrphan = p })
    _             -> liftIO $ putStrLn $ "unknown safety key: " ++ key ++ " (positivity|termination|coverage|purity|orphan)"

processSet "residual-dispatch" ("on":_) = do
    modify (\st -> st { currentFlags = (currentFlags st) { failOnResidualDispatch = True } })
    liftIO $ putStrLn $ "Set " ++ TC.as [TC.bold] "fail-on-residual-dispatch on"
processSet "residual-dispatch" ("off":_) = do
    modify (\st -> st { currentFlags = (currentFlags st) { failOnResidualDispatch = False } })
    liftIO $ putStrLn $ "Set " ++ TC.as [TC.bold] "fail-on-residual-dispatch off"

processSet "allow-unresolved-metas" ("on":_) = do
    modify (\st -> st { currentFlags = (currentFlags st) { allowUnresolvedMetas = True } })
    liftIO $ putStrLn $ "Set " ++ TC.as [TC.bold] "allow-unresolved-metas on"
processSet "allow-unresolved-metas" ("off":_) = do
    modify (\st -> st { currentFlags = (currentFlags st) { allowUnresolvedMetas = False } })
    liftIO $ putStrLn $ "Set " ++ TC.as [TC.bold] "allow-unresolved-metas off"

processSet "stricttypes" ("on":_) = do
    modify (\st -> st { currentFlags = (currentFlags st) { strictTypes = True } })
    liftIO $ putStrLn $ "Set " ++ TC.as [TC.bold] "strict type checking on"

processSet "stricttypes" ("off":_) = do
    modify (\st -> st { currentFlags = (currentFlags st) { strictTypes = False } })
    liftIO $ putStrLn $ "Set " ++ TC.as [TC.bold] "strict type checking off"

processSet "debug" ("on":_) = do
    modify (\st -> st { currentFlags = (currentFlags st) { debugTrace = True } })
    liftIO $ putStrLn $ "Set " ++ TC.as [TC.bold] "debug tracing on"
processSet "debug" ("off":_) = do
    modify (\st -> st { currentFlags = (currentFlags st) { debugTrace = False } })
    liftIO $ putStrLn $ "Set " ++ TC.as [TC.bold] "debug tracing off"
processSet "debug" _ = liftIO $ putStrLn "Usage: :s debug on|off"

processSet "mono" ("off":_) = do
    modify (\st -> st { currentFlags = (currentFlags st) { monomorphLevel = MonoNone } })
    liftIO $ putStrLn $ "Set " ++ TC.as [TC.bold] "monomorphization off" ++ " (dynamic dispatch)"
processSet "mono" ("target":_) = do
    modify (\st -> st { currentFlags = (currentFlags st) { monomorphLevel = MonoTargetOnly } })
    liftIO $ putStrLn $ "Set " ++ TC.as [TC.bold] "monomorphization target-only"
processSet "mono" ("full":_) = do
    modify (\st -> st { currentFlags = (currentFlags st) { monomorphLevel = MonoFull } })
    liftIO $ putStrLn $ "Set " ++ TC.as [TC.bold] "monomorphization full" ++ " (all instance dispatch resolved)"
processSet "mono" _ = liftIO $ putStrLn "Usage: :s mono off|target|full"

processSet "spec" ("none":_) = do
    modify (\st -> st { currentFlags = (currentFlags st) { specLevel = SpecNone } })
    liftIO $ putStrLn $ "Set " ++ TC.as [TC.bold] "specialization off" ++ " (generic instances stay generic)"
processSet "spec" ("full":_) = do
    modify (\st -> st { currentFlags = (currentFlags st) { specLevel = SpecFull } })
    liftIO $ putStrLn $ "Set " ++ TC.as [TC.bold] "specialization full" ++ " (all generic instances specialized)"
processSet "spec" _ = liftIO $ putStrLn "Usage: :s spec none|full"

processSet "newstrings" ("on":_) = do
    modify (\st -> st { currentFlags = (currentFlags st) { newStrings = True} } )
    liftIO $ putStrLn $ "Set " ++ TC.as [TC.bold] "newstrings on" ++ " (string literals desugar to fromStringLiteral)"

processSet "newstrings" ("off":_) = do
    modify (\st -> st { currentFlags = (currentFlags st) { newStrings = False} } )
    liftIO $ putStrLn $ "Set " ++ TC.as [TC.bold] "newstrings off" ++ " (string literals pass through as primitive)"

processSet "optimize" ("on":_) = do
    modify (\st -> st { currentFlags = (currentFlags st) { optSettings = defaultOptFlags } })
    liftIO $ putStrLn $ "Set " ++ TC.as [TC.bold] "optimization on (all passes)"

processSet "optimize" ("off":_) = do
    modify (\st -> st { currentFlags = (currentFlags st) { optSettings = (optSettings (currentFlags st)) { optimizeEnabled = False } } })
    liftIO $ putStrLn $ "Set " ++ TC.as [TC.bold] "optimization off"

processSet "opt:list" _ = do
    flags <- gets (optSettings . currentFlags)
    liftIO $ putStrLn $ TC.as [TC.bold, TC.underlined] "Optimization passes:"
    liftIO $ putStrLn $ "  Master toggle: " ++ showOnOff (optimizeEnabled flags)
    liftIO $ mapM_ (\pass ->
        putStrLn $ "  " ++ TC.as [TC.bold] (passName pass) ++ ": "
            ++ showOnOff (isPassEnabledMain (passName pass) flags)
            ++ " — " ++ passDescr pass
        ) allCLMPasses
  where
    showOnOff True  = TC.as [TC.green] "on"
    showOnOff False = TC.as [TC.red] "off"
    isPassEnabledMain nm flags
        | not (optimizeEnabled flags) = False
        | otherwise = case nm of
            "eta-reduce"        -> optEtaReduce flags
            "constant-fold"     -> optConstantFold flags
            "known-constructor" -> optKnownConstructor flags
            "dead-code-elim"    -> optDeadCodeElim flags
            "inline-small"      -> optInlineSmall flags
            _                   -> True

processSet "opt:none" _ = do
    modify (\st -> st { currentFlags = (currentFlags st) { optSettings = OptFlags False False False False False False } })
    liftIO $ putStrLn $ "Set " ++ TC.as [TC.bold] "all optimization passes off"

processSet s xs | take 4 s == "opt:" = do
    let passNm = drop 4 s
    case xs of
        ("on":_)  -> setOptPass passNm True
        ("off":_) -> setOptPass passNm False
        _         -> liftIO $ putStrLn $ "Usage: :s opt:" ++ passNm ++ " on/off"

processSet _ _ = liftIO $ putStrLn "Unknown :set command. Type :h[elp] to show available list."

setFeedback :: (CurrentFlags -> CurrentFlags) -> String -> String -> IntState ()
setFeedback update label value = do
    modify (\st -> st { currentFlags = update (currentFlags st) })
    liftIO $ putStrLn ("Set " ++ label ++ " " ++ value)

feedbackUsage :: String -> IntState ()
feedbackUsage usage = emitDiagnosticNow $
    addHelp ("Use :set " ++ usage ++ ".")
      (mkDiagnostic "TLC-CLI-0001" stageDriver SeverityError GeneralDiagnostic
        SourceInteractive "invalid feedback setting" usage)

-- | Parse a SafetyPolicy argument from REPL. Accepts error|warn|off, plus
-- on (→error) and off (→off) for back-compat with the old Bool-style flags.
parseSafetyArg :: String -> Maybe SafetyPolicy
parseSafetyArg s = case s of
    "error" -> Just PolicyError
    "warn"  -> Just PolicyWarn
    "off"   -> Just PolicyOff
    "on"    -> Just PolicyError
    _       -> Nothing

-- | Apply a safety-policy setter to CurrentFlags, parsing the argument string.
setSafetyPolicyCmd :: String -> String -> (SafetyPolicy -> CurrentFlags -> CurrentFlags) -> IntState ()
setSafetyPolicyCmd label arg setter = case parseSafetyArg arg of
    Just p -> do
        modify (\st -> st { currentFlags = setter p (currentFlags st) })
        liftIO $ putStrLn $ "Set " ++ TC.as [TC.bold] (label ++ " = " ++ show p)
    Nothing ->
        liftIO $ putStrLn $ "Usage: :s " ++ label ++ " error|warn|off (also accepts on=error)"

-- | Toggle a specific optimization pass by name
setOptPass :: String -> Bool -> IntState ()
setOptPass nm val = do
    modify (\st -> st { currentFlags = (currentFlags st) {
        optSettings = updatePass nm val (optSettings (currentFlags st)) } })
    liftIO $ putStrLn $ "Set opt:" ++ TC.as [TC.bold] nm ++ " " ++ if val then "on" else "off"
  where
    updatePass "eta-reduce" v f        = f { optEtaReduce = v }
    updatePass "constant-fold" v f     = f { optConstantFold = v }
    updatePass "known-constructor" v f = f { optKnownConstructor = v }
    updatePass "dead-code-elim" v f    = f { optDeadCodeElim = v }
    updatePass "inline-small" v f      = f { optInlineSmall = v }
    updatePass _ _ f                   = f

loadFileNew :: String -> IntState ()
loadFileNew nm = do
    -- Check if module is already loaded (skip re-compilation)
    st0Pre <- get
    let modKey0 = filePathToModuleKey nm
        loaded0 = loadedModules (currentModuleEnv st0Pre)
    if Map.member modKey0 loaded0
      then logProgress $ "Module already loaded: " ++ nm
      else loadFileNewImpl nm

loadFileNewImpl :: String -> IntState ()
loadFileNewImpl nm = do
    -- Entry-module loading is transactional. A failed declaration must not
    -- remain visible in the REPL, and a later corrected load starts with fresh
    -- per-compilation failure state.
    loadSnapshot <- get
    modify (\s -> s { tcErrorCount = 0, compilationBlocked = Nothing })
    logProgress $ "Loading file: " ++ nm
    -- Add the file's directory AND its parent to search paths so imports resolve.
    -- The parent is needed for module-qualified imports: if loading P05/Main.tl
    -- with `import P05.Stack`, the parent directory is where P05/Stack.tl lives.
    let fileDir = takeDirectory nm
        parentDir = takeDirectory fileDir
    st0 <- get
    let paths = libSearchPaths st0
    when (fileDir /= "" && fileDir `notElem` paths) $
        modify (\s -> s { libSearchPaths = fileDir : libSearchPaths s })
    when (parentDir /= "" && parentDir /= fileDir && parentDir `notElem` paths) $
        modify (\s -> s { libSearchPaths = parentDir : libSearchPaths s })
    fileText <- liftIO (T.readFile nm)
    -- Save and clear parsedModule so we only parse/check THIS file's expressions
    stPre <- get
    let prevParsedModule = parsedModule stPre
    let srcs = Map.insert nm fileText (loadedSources stPre)
    put $ stPre { parsedModule = []
                , currentSource = fileText
                , currentSourceFile = nm
                , loadedSources = srcs
                }
    emitDetailedCompilerEvent stageModule EventProgress nm
      ("compiling entry module source " ++ nm) Nothing [("source", nm)]
    res <- timedPass (PassId "parse") (parseWholeFile fileText nm)
    st <- get
    put $ st { currentSource = fileText, currentSourceFile = nm }
    -- liftIO $ print st
    case res of
        Left err -> do
            modify (\s -> s { parsedModule = prevParsedModule })
            modify (\s -> s { tcErrorCount = tcErrorCount s + 1
                             , compilationBlocked = Just ("parse failed in " ++ nm) })
            emitDiagnosticNow $ addHelp "Correct the highlighted syntax and run the command again."
              (mkDiagnostic "TLC-PARSE-0001" stageParser SeverityError SyntaxDiagnostic
                (parseErrorSourceInfo err) "could not parse source file"
                (parseErrorMessage err))
        Right exprs -> do
                -- Save this module's parsedModule BEFORE loading deps
                -- (dep loading adds to parsedModule via loadFileQuiet)
                st1 <- get
                let thisModuleOnly = parsedModule st1
                let deps = extractDependencies exprs
                emitDetailedCompilerEvent stageModule EventSummary nm
                  ("parsed entry module " ++ nm) Nothing
                  [("source", nm)
                  , ("declarations", show (Prelude.length thisModuleOnly))
                  , ("imports", show (Prelude.length deps))]
                when (not (Prelude.null deps)) $ do
                    let searchPaths = libSearchPaths st1
                    depFiles <- liftIO $ mapM (resolveModulePath searchPaths) deps
                    let validDeps = [(d, fp) | (d, Just fp) <- zip deps depFiles]
                    forM_ validDeps $ \(depPath, depFile) -> do
                        let depKey = intercalate "." depPath
                        loaded <- gets (loadedModules . currentModuleEnv)
                        when (not (Map.member depKey loaded)) $ do
                            emitDetailedCompilerEvent stageModule EventProgress depKey
                              ("compiling imported module " ++ depKey) Nothing
                              [("source", depFile), ("importedBy", nm)]
                            loadFileQuiet depFile
                -- Restore parsedModule to ONLY this module's expressions for passes
                modify (\s -> s { parsedModule = thisModuleOnly
                                , currentSource = fileText
                                , currentSourceFile = nm })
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
                -- T1.2: run positivity + coverage checks in the REPL load path
                -- too (previously only runModulePasses did this). They share the
                -- tcErrorCount counter with the TC, and the halt check below
                -- picks up their PolicyError diagnostics.
                timedPass (PassId "safety.positivity") positivityCheckPass
                timedPass (PassId "safety.coverage") coverageCheckPass
                flushLogs
                -- T1.2: if safety passes (positivity/coverage) emitted errors
                -- under PolicyError, halt before the type checker runs. The
                -- file is still registered as "loaded" so the user can inspect
                -- the error in the REPL; the rest of the pipeline is skipped.
                stSafety <- get
                let safetyErrs = tcErrorCount stSafety
                    safetyStrict = strictTypes (currentFlags stSafety)
                    phase1Blocked = compilationBlocked stSafety
                if safetyStrict && (safetyErrs > 0 || phase1Blocked /= Nothing)
                  then do
                    when (phase1Blocked == Nothing) $
                      modify (\s -> s { compilationBlocked = Just
                          ("safety checks failed in " ++ nm) })
                    compilerMsg Errors $ "[environment] compilation blocked in " ++ nm
                        ++ maybe (": " ++ show safetyErrs ++ " safety error(s)")
                          (": " ++) phase1Blocked
                        ++ "; halting before type checking (strict mode)."
                    flushLogs
                  else do
                    -- Check if all imported modules are loaded; defer TC if not
                    stPreTC <- get
                    let importedKeys = [intercalate "." d | d <- deps]
                        loadedKeys = loadedModules (currentModuleEnv stPreTC)
                        missingKeys = [k | k <- importedKeys, not (Map.member k loadedKeys)]
                        thisModuleParsed = parsedModule stPreTC
                    if Prelude.null missingKeys
                      then void $ runCurrentModulePhase2 nm
                      else do
                        logProgress $ "  Deferring type check: imports not yet loaded: " ++ intercalate ", " missingKeys
                        modify (\s -> s { deferredTCModules =
                            (nm, thisModuleParsed, missingKeys) : deferredTCModules s })
                -- Restore accumulated parsedModule (this module's + previous)
                stAfterPasses <- get
                let allParsed = parsedModule stAfterPasses ++ prevParsedModule
                put $ stAfterPasses { parsedModule = allParsed }
                -- Register this module so subsequent loads don't re-load it
                let modPath = extractModulePath exprs
                    modKey = case modPath of
                        [] -> nm
                        path -> intercalate "." path
                stFinal <- get
                let menv = currentModuleEnv stFinal
                    newNames = allEnvNames (currentEnvironment stFinal)
                    entry = ModuleEnv modPath newNames Set.empty [] [] Map.empty
                    menv' = menv { loadedModules = Map.insert modKey entry (loadedModules menv) }
                    moduleSucceeded = tcErrorCount stFinal == 0
                        && compilationBlocked stFinal == Nothing
                if moduleSucceeded
                  then do
                    put $ stFinal { currentModuleEnv = menv' }
                    -- Run deferred TC for any modules whose deps are now all loaded.
                    runDeferredTC
                  else do
                    -- Keep the diagnostics and failure status, but restore all
                    -- semantic compiler state from before this load.
                    put $ loadSnapshot
                      { currentFlags = currentFlags stFinal
                      , currentSource = currentSource stFinal
                      , currentSourceFile = currentSourceFile stFinal
                      , loadedSources = loadedSources stFinal
                      , tcErrorCount = tcErrorCount stFinal
                      , compilationBlocked = compilationBlocked stFinal
                      , diagnosticBuffer = diagnosticBuffer stFinal
                      }
                -- compile2JSpass
                -- showAllLogsWSource
                -- clearAllLogs
                -- mod <- get >>= \s -> pure (parsedModule s)
                -- liftIO (mapM_ (\(ex,_) -> (putStrLn . show) ex ) mod )


-- | Run deferred type checking for modules whose imports are now all loaded.
-- Uses a fixpoint loop: newly registered modules may unblock other deferred modules.
runDeferredTC :: IntState ()
runDeferredTC = do
    st <- get
    let deferred = deferredTCModules st
        loaded = loadedModules (currentModuleEnv st)
        (ready, stillDeferred) = partition
            (\(_, _, missing) -> Prelude.all (`Map.member` loaded) missing)
            deferred
    put $ st { deferredTCModules = stillDeferred }
    forM_ ready $ \(modNm, modParsed, _) -> do
        logProgress $ "  Running deferred type check: " ++ modNm
        -- Temporarily set parsedModule to this module's expressions
        stBefore <- get
        let prevPM = parsedModule stBefore
        put $ stBefore { parsedModule = modParsed }
        compiled <- runCurrentModulePhase2 modNm
        -- Restore parsedModule
        modify (\s -> s { parsedModule = prevPM })
        -- Register module so other deferred modules can proceed
        when compiled $ registerModuleByPath modNm
    -- Fixpoint: re-check if newly registered modules unblock others
    st' <- get
    when (not (Prelude.null ready) && not (Prelude.null (deferredTCModules st'))) $
        runDeferredTC

-- | Run type checking and downstream CLM passes for the current parsed module.
-- In strict mode, no code generation is allowed after a type error.
runCurrentModulePhase2 :: String -> IntState Bool
runCurrentModulePhase2 modNm = do
    stStart <- get
    let sourceText = case Map.lookup modNm (loadedSources stStart) of
          Just text -> text
          Nothing -> currentSource stStart
    put $ stStart { tcErrorCount = 0
                  , currentSource = sourceText
                  , currentSourceFile = modNm
                  }
    -- Conversion transparency must be established before annotation and type
    -- checking so definitional equality can unfold current-module functions.
    timedPass (PassId "safety.termination") terminationCheckPass
    flushLogs
    timedPass (PassId "types.annotate") typeAnnotatePass
    timedPass (PassId "types.check") typeCheckPass
    timedPass (PassId "types.elaborate") typeElaboratePass
    flushLogs
    st <- get
    let errs = tcErrorCount st
        shouldHalt = strictTypes (currentFlags st)
          && (errs > 0 || compilationBlocked st /= Nothing)
    if shouldHalt
      then do
        modify (\s -> s { compilationBlocked = Just
            (show errs ++ " type error(s) in " ++ modNm) })
        compilerMsg Errors $ "[TC] " ++ show errs ++ " type error(s) in " ++ modNm
            ++ ". Halting before CLM generation (strict mode)."
        flushLogs
        pure False
      else do
        timedPass (PassId "clm.lower") lamToCLMPass
        flushLogs
        timedPass (PassId "effects.elaborate") effectElaborationPass
        flushLogs
        timedPass (PassId "clm.optimize") runCLMOptPasses
        flushLogs
        completed <- get
        let env = currentEnvironment completed
        emitDetailedCompilerEvent stageModule EventSummary modNm
          ("checked and lowered module " ++ modNm ++ " successfully") Nothing
          [("source", modNm)
          , ("errors", "0")
          , ("environmentTypedFunctions", show (Map.size (topLambdasR env)))
          , ("environmentCLMFunctions", show (Map.size (clmLambdas env)))]
        pure True

-- | Register a module in loadedModules by its file path.
-- Extracts the module key from the file path and registers it.
registerModuleByPath :: String -> IntState ()
registerModuleByPath nm = do
    st <- get
    let modKey = filePathToModuleKey nm
        menv = currentModuleEnv st
        newNames = allEnvNames (currentEnvironment st)
        entry = ModuleEnv [] newNames Set.empty [] [] Map.empty
        menv' = menv { loadedModules = Map.insert modKey entry (loadedModules menv) }
    put $ st { currentModuleEnv = menv' }

-- | Convert a file path to a module key.
-- e.g. "lib/Reflection.tl" -> "Reflection", "lib/Instances/Nat.tl" -> "Instances.Nat"
filePathToModuleKey :: String -> String
filePathToModuleKey path =
    let stripped = stripPrefix "lib/" path
        noExt = stripSuffix ".tl" stripped
    in Prelude.map (\c -> if c == '/' then '.' else c) noExt
  where
    stripPrefix pfx s = if pfx `isPrefixOf` s then drop (length pfx) s else s
    stripSuffix sfx s =
        let rs = reverse s
            rsfx = reverse sfx
        in if rsfx `isPrefixOf` rs then reverse (drop (length sfx) rs) else s

-- Haskeline loop stacked into 3-monad stack
loop :: InputTState ()
loop = do
        minput <- getInputLine  (TC.as [TC.bold] "λtulam. ")
        case minput of
            Nothing -> outputStrLn "Goodbye."
            Just input -> case input of
                [] -> loop  -- empty line, just continue
                -- if starts with ":" - then it's a command
                (':':_) -> lift (processCommand (words input)) >> loop
                -- otherwise parsing our language input
                _ -> lift (processNew $ T.pack input) >> loop

runInterpreter :: Bool -> InputTState ()
runInterpreter noStdlib = do
    if noStdlib
        then do
            liftIO $ putStrLn "Skipping standard library (--nostdlib)."
            liftIO $ putStrLn "Ready."
        else do
            liftIO $ putStrLn "Loading standard library..."
            lift $ loadModuleTree baseModulePath
            lift $ installDefaultHandlers
            liftIO $ putStrLn "Ready."
    loop

data DriverMode
    = DriverRepl
    | DriverCheck FilePath
    | DriverRun FilePath
    | DriverBuild FilePath
    | DriverProject ProjectCommand (Maybe String)
    | DriverExplain String
    | DriverStages
    | DriverHelp
    deriving (Show, Eq)

data ProjectCommand
    = ProjectCheck | ProjectRun | ProjectBuild | ProjectTest
    | ProjectShow | ProjectGraph | ProjectWriteLock
    deriving (Show, Eq)

data DriverOptions = DriverOptions
    { driverMode :: DriverMode
    , driverNoStdlib :: Bool
    , driverBackend :: String
    , driverEntry :: String
    , driverOutput :: Maybe FilePath
    , driverDetail :: DiagnosticDetail
    , driverVerbosity :: Verbosity
    , driverRemarks :: RemarkLevel
    , driverFormat :: MessageFormat
    , driverColor :: ColorMode
    , driverMaxErrors :: Int
    , driverFPContract :: FPContractMode
    , driverFPContractOverride :: Bool
    , driverProjectPath :: Maybe FilePath
    , driverProduct :: Maybe String
    , driverProfile :: Maybe String
    , driverLocked :: Bool
    , driverOffline :: Bool
    } deriving Show

defaultDriverOptions :: DriverOptions
defaultDriverOptions = DriverOptions DriverRepl False "native" "main" Nothing
    DetailNormal Normal RemarksOff FormatHuman ColorAuto 100 FPContractOff False
    Nothing Nothing Nothing False False

main :: IO ()
main = mainImpl `catches`
    [ Handler (\(exitCode :: ExitCode) -> throwIO exitCode)
    , Handler handleInternalError
    ]

mainImpl :: IO ()
mainImpl = do
    args <- getArgs
    case parseDriverOptions args of
      Left problem -> do
        enabled <- resolveColor ColorAuto
        hPutStrLn stderr $ renderDiagnostic
          (defaultRenderOptions { renderColor = enabled }) Nothing
          (addHelp "Run tulam --help for accepted commands and options."
            (mkDiagnostic "TLC-CLI-0001" stageDriver SeverityError GeneralDiagnostic
              SourceInteractive "invalid command line" problem))
        exitFailure
      Right options -> runDriver options

runDriver :: DriverOptions -> IO ()
runDriver options
  | not (Prelude.null registryProblems) = reportRegistryFailure options registryProblems
  | otherwise = dispatch
  where
    registryProblems = validateStageRegistry ++ validateDiagnosticRegistry
    dispatch = case driverMode options of
      DriverHelp -> printDriverHelp
      DriverExplain code -> case explainDiagnosticCode code of
        Just explanation -> putStrLn (code ++ ": " ++ explanation)
        Nothing -> hPutStrLn stderr ("unknown diagnostic code: " ++ code) >> exitFailure
      DriverStages -> mapM_ printStage allStages
      DriverRepl -> do
        state <- configuredState options
        greetings
        runIntState (runInputT defaultSettings {historyFile=Just "./.tulam_history"}
          (runInterpreter (driverNoStdlib options))) state
      DriverProject command requested -> runProjectCommand options command
        (driverProduct options `orElse` requested)
      mode -> runBatch options mode
    printStage descriptor = do
      putStrLn $ unStageId (stageId descriptor) ++ "\t" ++ show (stageStatus descriptor)
        ++ "\t" ++ stageLabel descriptor ++ "\t" ++ stageOwner descriptor
      mapM_ printPass [pass | pass <- allCompilerPasses, passStage pass == stageId descriptor]
    printPass descriptor = putStrLn $ "  " ++ unPassId (passId descriptor) ++ "\t"
      ++ show (passStatus descriptor) ++ "\t" ++ passLabel descriptor
    orElse (Just value) _ = Just value
    orElse Nothing fallback = fallback

reportRegistryFailure :: DriverOptions -> [String] -> IO ()
reportRegistryFailure options problems = do
    enabled <- resolveColor (driverColor options)
    let renderOptions = defaultRenderOptions
          { renderDetail = driverDetail options
          , renderFormat = driverFormat options
          , renderColor = enabled && driverFormat options == FormatHuman
          }
        diagnostics = [mkDiagnostic "TLC-INTERNAL-0001" stageInternal SeverityError
          InternalDiagnostic SourceInteractive "invalid compiler registry" problem
          | problem <- problems]
    case driverFormat options of
      FormatSARIF -> hPutStrLn stderr (renderSARIF diagnostics)
      _ -> mapM_ (hPutStrLn stderr . renderDiagnostic renderOptions Nothing) diagnostics
    exitFailure

configuredState :: DriverOptions -> IO InterpreterState
configuredState options = do
    state <- initializeInterpreter
    colorEnabled <- resolveColor (driverColor options)
    TC.setAnsiEnabled colorEnabled
    let flags = (currentFlags state)
          { diagnosticDetail = driverDetail options
          , verbosity = driverVerbosity options
          , remarkLevel = driverRemarks options
          , messageFormat = driverFormat options
          , colorMode = driverColor options
          , diagnosticColorEnabled = colorEnabled
          , maxErrors = driverMaxErrors options
          , fpContractMode = driverFPContract options
          }
    pure state { currentFlags = flags }

runProjectCommand :: DriverOptions -> ProjectCommand -> Maybe String -> IO ()
runProjectCommand options command requestedProduct = do
    initial <- configuredState options
    let batchInitial = initial
          { currentFlags = (currentFlags initial) { aggregateSARIF = True } }
    (succeeded, final) <- runIntStateResult
      (projectBatchAction options command requestedProduct) batchInitial
    when (driverFormat options == FormatSARIF) $
      hPutStrLn stderr (renderSARIF (diagnosticBuffer final))
    let frontOK = tcErrorCount final == 0 && compilationBlocked final == Nothing
    unless (frontOK && succeeded) exitFailure

projectBatchAction :: DriverOptions -> ProjectCommand -> Maybe String -> IntState Bool
projectBatchAction options command requestedProduct = do
    when (driverNoStdlib options) $
      emitDiagnosticNow $ addHelp "Project compilation currently requires the compiler-shipped schema and standard library."
        (mkDiagnostic "TLC-CLI-0001" stageDriver SeverityError GeneralDiagnostic
          SourceInteractive "--nostdlib is unavailable for project commands" "")
    if driverNoStdlib options then pure False else do
      discovered <- runRegisteredPass (PassId "project.discover") $
        liftIO (discoverProjectManifest (driverProjectPath options))
      case discovered of
        Left issue -> projectFailure issue
        Right projectPath -> do
          emitDetailedCompilerEvent stageProject EventProgress "project.discover"
            ("discovered project manifest " ++ projectPath) Nothing [("manifest", projectPath)]
          compilerRootResult <- runRegisteredPass (PassId "project.discover") $
            liftIO discoverTulamRoot
          case compilerRootResult of
            Left issue -> projectFailure issue
            Right compilerRoot -> do
              flags <- currentFlags <$> get
              loaded <- runRegisteredPass (PassId "project.manifest") $
                liftIO (loadProjectManifest flags compilerRoot projectPath)
              case loaded of
                Left issue -> projectFailure issue
                Right manifest -> do
                  let config = projectConfig manifest
                  case (selectProjectProduct command config requestedProduct,
                        selectProfile config (driverProfile options)) of
                    (Left issue, _) -> projectFailure issue
                    (_, Left issue) -> projectFailure issue
                    (Right product, Right profile) -> do
                      planned <- runRegisteredPass (PassId "project.resolve") $
                        liftIO (resolveProjectBuild flags compilerRoot manifest product profile
                          (driverOffline options))
                      case planned of
                        Left issue -> projectFailure issue
                        Right plan -> do
                          _ <- runRegisteredPass (PassId "project.graph") (pure ())
                          _ <- runRegisteredPass (PassId "project.plan") (pure ())
                          emitDetailedCompilerEvent stageProject EventSummary "project.plan"
                            ("planned " ++ projectName config ++ ":" ++ productName product)
                            Nothing
                            [("profile", profileName profile)
                            , ("modules", show (length (planModules plan)))
                            , ("dependencies", show (length (planDependencies plan)))]
                          projectDispatch options command compilerRoot plan

selectProjectProduct :: ProjectCommand -> ProjectConfig -> Maybe String
                     -> Either ProjectProblem Product
selectProjectProduct command config requested = case (command, requested) of
    (ProjectTest, Nothing) ->
      let tests = Prelude.filter ((== ProductTest) . productKind) (projectProducts config)
          defaultTest = findProduct (projectDefaultProduct config) tests
      in case defaultTest of
          Just product -> Right product
          Nothing -> case tests of
            [product] -> Right product
            [] -> Left $ ProjectProblem "TLC-PROJECT-0010" "no test-suite product"
              "The project declares no TestSuite product." ""
            _ -> Left $ ProjectProblem "TLC-PROJECT-0010" "test-suite product is ambiguous"
              "Select one with --product NAME." ""
    _ -> selectProduct config requested
  where
    findProduct _ [] = Nothing
    findProduct wanted (product:rest)
      | productName product == wanted = Just product
      | otherwise = findProduct wanted rest

projectDispatch :: DriverOptions -> ProjectCommand -> FilePath -> ProjectBuildPlan
                -> IntState Bool
projectDispatch options command compilerRoot plan = case command of
    ProjectShow -> liftIO (printProjectSummary plan) >> pure True
    ProjectGraph -> liftIO (printProjectGraph plan) >> pure True
    ProjectWriteLock -> projectLockThen options plan (pure True)
    _ -> projectLockThen options plan (compileProject options command compilerRoot plan)

projectLockThen :: DriverOptions -> ProjectBuildPlan -> IntState Bool -> IntState Bool
projectLockThen options plan continuation = do
    locked <- runRegisteredPass (PassId "project.lock") $
      liftIO (updateProjectLock (driverLocked options) plan)
    case locked of
      Left issue -> projectFailure issue
      Right lockPath -> do
        emitDetailedCompilerEvent stageProject EventCache "project.lock"
          (if driverLocked options then "verified " ++ lockPath else "updated " ++ lockPath)
          Nothing [("lockfile", lockPath)]
        continuation

compileProject :: DriverOptions -> ProjectCommand -> FilePath -> ProjectBuildPlan
               -> IntState Bool
compileProject options command compilerRoot plan = do
    let profile = planProfile plan
        availableTarget = any (`elem` ["llvm.native", "native"])
          (profileTargets profile)
    if driverBackend options /= "native"
      then projectFailure $ ProjectProblem "TLC-PROJECT-0020"
        "project backend is unavailable"
        "Project products currently compile through the LLVM native reference target; single-file bytecode remains a legacy debug option."
        (manifestPath (planManifest plan))
      else if not availableTarget
      then projectFailure $ ProjectProblem "TLC-PROJECT-0020"
        "project target profile is unavailable"
        ("Profile " ++ profileName profile ++ " requests "
          ++ intercalate ", " (profileTargets profile)
          ++ "; this compiler currently provides llvm.native.")
        (manifestPath (planManifest plan))
      else do
        state <- get
        let profileFP = case profileFPContract profile of
              ProjectFPContractOff -> FPContractOff
              ProjectFPContractFast -> FPContractFast
            selectedFP = if driverFPContractOverride options
              then driverFPContract options else profileFP
            flags = (currentFlags state)
              { optSettings = optimizationFlags (profileOptimization profile)
              , fpContractMode = selectedFP
              }
            libRoot = compilerRoot </> "lib"
        put state
          { currentFlags = flags
          , libSearchPaths = planSourceRoots plan ++ [libRoot]
          }
        loadModuleTree (libRoot </> "Base.tl")
        loadResolvedModules
          [(projectModuleName sourceModule, projectModulePath sourceModule)
          | sourceModule <- planModules plan]
        compiledState <- get
        let frontOK = tcErrorCount compiledState == 0
              && compilationBlocked compiledState == Nothing
        if not frontOK then pure False else case command of
          ProjectCheck -> do
            emitCompilerEvent Normal stageDriver EventSummary "project-check"
              ("checked project product " ++ productName (planProduct plan) ++ " successfully")
              Nothing [("modules", show (length (planModules plan)))]
            pure True
          _ -> case planEntryPoint plan of
            Nothing -> projectFailure $ ProjectProblem "TLC-PROJECT-0021"
              "native library artifacts are not implemented yet"
              "Library products can be checked and consumed as dependencies; serialized library artifacts belong to the separate-compilation phase."
              (manifestPath (planManifest plan))
            Just entry -> compileProjectNative options command compilerRoot plan selectedFP entry compiledState

compileProjectNative :: DriverOptions -> ProjectCommand -> FilePath -> ProjectBuildPlan
                     -> FPContractMode -> EntryPoint -> InterpreterState -> IntState Bool
compileProjectNative options command compilerRoot plan selectedFP entry compiledState = do
    let output = maybe (planOutputPath plan) id (driverOutput options)
        optimization = optimizationNumber (profileOptimization (planProfile plan))
        debugInfo = case profileDebugInfo (planProfile plan) of
          DebugNone -> NativeDebugNone
          DebugLineTables -> NativeDebugLineTables
          DebugFull -> NativeDebugFull
        entryName = entryDefinition entry
        config = defaultNativeConfig
          { ncOptLevel = optimization
          , ncEntryPoint = Just entryName
          , ncOutputPath = output
          , ncRuntimePath = compilerRoot </> "runtime" </> "LLVM" </> "tlm_runtime.cpp"
          , ncFPContract = selectedFP
          , ncDebugInfo = debugInfo
          }
    liftIO $ createDirectoryIfMissing True (takeDirectory output)
    emitCompilerEvent Normal stageTargetPlanning EventTargetDecision "project-target"
      ("selected llvm.native for " ++ productName (planProduct plan)) Nothing
      [("profile", profileName (planProfile plan))
      , ("optimization", show optimization)
      , ("fpContract", fpContractModeName selectedFP)
      , ("debugInfo", show debugInfo)]
    result <- liftIO $ compileNative (currentEnvironment compiledState) compiledState config [entryName]
    case result of
      CompileError problemText -> projectBackendFailure stageLLVM "TLC-LLVM-0001"
        "native project compilation failed" problemText
      CompileDiagnostic diagnostic -> emitDiagnosticNow diagnostic >> pure False
      CompileIR _ -> projectBackendFailure stageLLVM "TLC-LLVM-0001"
        "unexpected LLVM-only project result" ""
      CompileOK path
        | command == ProjectBuild -> do
            emitCompilerEvent Normal stageToolchain EventArtifact "project-native"
              ("wrote " ++ path) Nothing [("path", path)]
            pure True
        | otherwise -> do
            (code, out, err) <- liftIO $ readProcessWithExitCode path [] ""
            liftIO $ putStr out
            unless (Prelude.null err) (liftIO $ hPutStrLn stderr err)
            case code of
              ExitSuccess -> pure True
              ExitFailure status -> projectBackendFailure stageNativeRuntime "TLC-RUN-0001"
                "project program failed" ("exit status " ++ show status)

projectBackendFailure :: StageId -> String -> String -> String -> IntState Bool
projectBackendFailure stage code title body = do
    emitDiagnosticNow $ mkDiagnostic code stage SeverityError TargetDiagnostic
      SourceInteractive title body
    pure False

projectFailure :: ProjectProblem -> IntState Bool
projectFailure issue = do
    let source = if Prelude.null (projectProblemPath issue)
          then SourceInteractive
          else SourceInfo 0 0 (projectProblemPath issue) ""
    emitDiagnosticNow $ mkDiagnostic (projectProblemCode issue) stageProject SeverityError
      GeneralDiagnostic source (projectProblemTitle issue) (projectProblemMessage issue)
    modify (\state -> state
      { tcErrorCount = tcErrorCount state + 1
      , compilationBlocked = Just (projectProblemTitle issue)
      })
    pure False

optimizationNumber :: OptimizationLevel -> Int
optimizationNumber ProjectO0 = 0
optimizationNumber ProjectO1 = 1
optimizationNumber ProjectO2 = 2
optimizationNumber ProjectO3 = 3

optimizationFlags :: OptimizationLevel -> OptFlags
optimizationFlags ProjectO0 = OptFlags False False False False False False
optimizationFlags ProjectO1 = OptFlags True True True True True False
optimizationFlags ProjectO2 = defaultOptFlags
optimizationFlags ProjectO3 = defaultOptFlags

printProjectSummary :: ProjectBuildPlan -> IO ()
printProjectSummary plan = do
    let manifest = planManifest plan
        config = projectConfig manifest
    putStrLn (projectName config ++ " (" ++ manifestPath manifest ++ ")")
    putStrLn ("product: " ++ productName (planProduct plan)
      ++ " [" ++ show (productKind (planProduct plan)) ++ "]")
    putStrLn ("profile: " ++ profileName (planProfile plan)
      ++ " targets=" ++ intercalate "," (profileTargets (planProfile plan)))
    putStrLn ("modules: " ++ show (length (planModules plan)))
    putStrLn ("dependencies: " ++ if Prelude.null (planDependencies plan)
      then "none" else intercalate ", " (Prelude.map resolvedDependencyName (planDependencies plan)))

printProjectGraph :: ProjectBuildPlan -> IO ()
printProjectGraph plan = forM_ (planModules plan) $ \sourceModule ->
    putStrLn (projectModuleName sourceModule ++ " [" ++ projectModuleOwner sourceModule ++ "]"
      ++ case projectModuleImports sourceModule of
          [] -> ""
          imports -> " <- " ++ intercalate ", " imports)

runBatch :: DriverOptions -> DriverMode -> IO ()
runBatch options mode = do
    initial <- configuredState options
    let batchInitial = initial { currentFlags = (currentFlags initial) { aggregateSARIF = True } }
    (backendOK, final) <- runIntStateResult (batchAction options mode) batchInitial
    when (driverFormat options == FormatSARIF) $
      hPutStrLn stderr (renderSARIF (diagnosticBuffer final))
    let frontOK = tcErrorCount final == 0 && compilationBlocked final == Nothing
    unless (frontOK && backendOK) exitFailure

batchAction :: DriverOptions -> DriverMode -> IntState Bool
batchAction options mode = do
    unless (driverNoStdlib options) $ do
      loadModuleTree baseModulePath
      installDefaultHandlers
    let sourceFile = case mode of
          DriverCheck file -> file
          DriverRun file -> file
          DriverBuild file -> file
          _ -> ""
    when (driverBackend options == "native" && not (driverNoStdlib options)) $ do
      state <- get
      let nativeLoaded = Map.member "Backend.LLVM.Native"
            (loadedModules (currentModuleEnv state))
      unless nativeLoaded $ loadFileQuiet "lib/Backend/LLVM/Native.tl"
    loadFileNew sourceFile
    state <- get
    let frontOK = tcErrorCount state == 0 && compilationBlocked state == Nothing
    if not frontOK then pure False else case mode of
      DriverCheck _ -> do
        emitCompilerEvent Normal stageDriver EventSummary "check"
          ("checked " ++ sourceFile ++ " successfully") Nothing []
        pure True
      DriverRun _ -> runBatchBackend options True state
      DriverBuild _ -> runBatchBackend options False state
      _ -> pure True

runBatchBackend :: DriverOptions -> Bool -> InterpreterState -> IntState Bool
runBatchBackend options execute state = case driverBackend options of
    "bytecode" | execute -> do
      result <- liftIO $ runBytecode (currentEnvironment state) state [driverEntry options]
      case result of
        BCRunOK value -> liftIO (putStrLn (T.unpack (valToString value))) >> pure True
        BCCompileError problem -> backendFailure stageBytecode "TLC-BC-0001" "bytecode compilation failed" problem
        BCRuntimeError problem -> backendFailure stageBytecodeRuntime "TLC-RUN-0001" "bytecode execution failed" problem
        BCDiagnostic diagnostic -> emitDiagnosticNow diagnostic >> pure False
        BCDisassembly _ -> pure True
    "bytecode" -> backendFailure stageBytecode "TLC-BC-0001"
      "bytecode artifact serialization is not implemented"
      "Use `tulam run` for bytecode or `tulam build --backend native`."
    "native" -> do
      emitCompilerEvent Normal stageTargetPlanning EventTargetDecision
        "floating-point contraction"
        (case driverFPContract options of
          FPContractOff -> "preserving separate floating multiply and add operations"
          FPContractFast -> "permitting floating multiply-add contraction")
        Nothing [("fpContract", fpContractModeName (driverFPContract options))]
      let config = defaultNativeConfig
            { ncOutputPath = maybe (ncOutputPath defaultNativeConfig) id (driverOutput options)
            , ncEntryPoint = Just (driverEntry options)
            , ncFPContract = driverFPContract options
            }
      result <- liftIO $ compileNative (currentEnvironment state) state config [driverEntry options]
      case result of
        CompileError problem -> backendFailure stageLLVM "TLC-LLVM-0001" "native compilation failed" problem
        CompileDiagnostic diagnostic -> emitDiagnosticNow diagnostic >> pure False
        CompileIR _ -> backendFailure stageLLVM "TLC-LLVM-0001" "unexpected LLVM-only result" ""
        CompileOK path
          | not execute -> emitCompilerEvent Normal stageToolchain EventArtifact "native"
              ("wrote " ++ path) Nothing [("path", path)] >> pure True
          | otherwise -> do
              (code, out, err) <- liftIO $ readProcessWithExitCode path [] ""
              liftIO $ putStr out
              unless (Prelude.null err) (liftIO $ hPutStrLn stderr err)
              case code of
                ExitSuccess -> pure True
                ExitFailure n -> backendFailure stageNativeRuntime "TLC-RUN-0001"
                  "native program failed" ("exit status " ++ show n)
    other -> backendFailure stageTargetPlanning "TLC-TARGET-0001"
      "unknown backend" other
  where
    backendFailure stage code title problem = do
      emitDiagnosticNow $ mkDiagnostic code stage SeverityError TargetDiagnostic
        SourceInteractive title problem
      pure False

resolveColor :: ColorMode -> IO Bool
resolveColor ColorAlways = pure True
resolveColor ColorNever = pure False
resolveColor ColorAuto = do
    noColor <- lookupEnv "NO_COLOR"
    term <- lookupEnv "TERM"
    terminal <- hIsTerminalDevice stderr
    pure (terminal && noColor == Nothing && term /= Just "dumb")

parseDriverOptions :: [String] -> Either String DriverOptions
parseDriverOptions args = do
    (options, positional) <- parseOptions defaultDriverOptions [] args
    mode <- case positional of
      [] -> Right DriverRepl
      ["help"] -> Right DriverHelp
      ["check"] -> Right (DriverProject ProjectCheck Nothing)
      ["run"] -> Right (DriverProject ProjectRun Nothing)
      ["build"] -> Right (DriverProject ProjectBuild Nothing)
      ["test"] -> Right (DriverProject ProjectTest Nothing)
      ["lock"] -> Right (DriverProject ProjectWriteLock Nothing)
      ["project", "show"] -> Right (DriverProject ProjectShow Nothing)
      ["project", "graph"] -> Right (DriverProject ProjectGraph Nothing)
      ["check", file] | ".tl" `isExtensionOf` file -> Right (DriverCheck file)
      ["run", file] | ".tl" `isExtensionOf` file -> Right (DriverRun file)
      ["build", file] | ".tl" `isExtensionOf` file -> Right (DriverBuild file)
      ["test", product] -> Right (DriverProject ProjectTest (Just product))
      [command, product]
        | command `elem` ["check", "run", "build"]
        , not (".tl" `isExtensionOf` product) -> Right (DriverProject
            (case command of
              "check" -> ProjectCheck
              "run" -> ProjectRun
              _ -> ProjectBuild)
            (Just product))
      ["explain", code] -> Right (DriverExplain code)
      ["stages"] -> Right DriverStages
      _ -> Left ("unexpected arguments: " ++ unwords positional)
    pure options { driverMode = mode }
  where
    parseOptions opts positional [] = Right (opts, reverse positional)
    parseOptions opts positional ("--help":rest) = parseOptions opts ("help":positional) rest
    parseOptions opts positional ("--nostdlib":rest) = parseOptions opts { driverNoStdlib = True } positional rest
    parseOptions opts positional ("--diagnostic-detail":value:rest) =
      require "diagnostic detail" parseDetail value (\x -> opts { driverDetail = x }) positional rest
    parseOptions opts positional ("--verbosity":value:rest) =
      require "verbosity" parseVerbosity value (\x -> opts { driverVerbosity = x }) positional rest
    parseOptions opts positional ("--remarks":value:rest) =
      require "remarks" parseRemarks value (\x -> opts { driverRemarks = x }) positional rest
    parseOptions opts positional ("--message-format":value:rest) =
      require "message format" parseFormat value (\x -> opts { driverFormat = x }) positional rest
    parseOptions opts positional ("--color":value:rest) =
      require "color" parseColor value (\x -> opts { driverColor = x }) positional rest
    parseOptions opts positional ("--fp-contract":value:rest) =
      require "fp-contract" parseFPContractMode value
        (\x -> opts { driverFPContract = x, driverFPContractOverride = True }) positional rest
    parseOptions opts positional (flag:rest)
      | "--fp-contract=" `isPrefixOf` flag =
          require "fp-contract" parseFPContractMode
            (drop (length ("--fp-contract=" :: String)) flag)
            (\x -> opts { driverFPContract = x, driverFPContractOverride = True }) positional rest
    parseOptions opts positional ("--backend":value:rest) = parseOptions opts { driverBackend = value } positional rest
    parseOptions opts positional ("--entry":value:rest) = parseOptions opts { driverEntry = value } positional rest
    parseOptions opts positional ("--output":value:rest) = parseOptions opts { driverOutput = Just value } positional rest
    parseOptions opts positional ("--project":value:rest) = parseOptions opts { driverProjectPath = Just value } positional rest
    parseOptions opts positional ("--product":value:rest) = parseOptions opts { driverProduct = Just value } positional rest
    parseOptions opts positional ("--profile":value:rest) = parseOptions opts { driverProfile = Just value } positional rest
    parseOptions opts positional ("--locked":rest) = parseOptions opts { driverLocked = True } positional rest
    parseOptions opts positional ("--offline":rest) = parseOptions opts { driverOffline = True } positional rest
    parseOptions opts positional ("--max-errors":value:rest) = case reads value of
      [(n, "")] | n >= (0 :: Int) -> parseOptions opts { driverMaxErrors = n } positional rest
      _ -> Left ("invalid max-errors: " ++ value)
    parseOptions _ _ [flag] | "--" `isPrefixOf` flag = Left ("missing value for " ++ flag)
    parseOptions _ _ (flag:_) | "--" `isPrefixOf` flag = Left ("unknown option: " ++ flag)
    parseOptions opts positional (value:rest) = parseOptions opts (value:positional) rest
    require :: String -> (String -> Maybe a) -> String
            -> (a -> DriverOptions) -> [String] -> [String]
            -> Either String (DriverOptions, [String])
    require label parser value setter positional rest = case parser value of
      Just parsed -> parseOptions (setter parsed) positional rest
      Nothing -> Left ("invalid " ++ label ++ ": " ++ value)

parseDetail :: String -> Maybe DiagnosticDetail
parseDetail "concise" = Just DetailConcise
parseDetail "normal" = Just DetailNormal
parseDetail "detailed" = Just DetailDetailed
parseDetail "explain" = Just DetailExplain
parseDetail _ = Nothing

parseVerbosity :: String -> Maybe Verbosity
parseVerbosity "silent" = Just Silent
parseVerbosity "errors" = Just Errors
parseVerbosity "warnings" = Just Warnings
parseVerbosity "normal" = Just Normal
parseVerbosity "verbose" = Just Verbose
parseVerbosity "trace" = Just Trace
parseVerbosity _ = Nothing

parseRemarks :: String -> Maybe RemarkLevel
parseRemarks "off" = Just RemarksOff
parseRemarks "summary" = Just RemarksSummary
parseRemarks "optimization" = Just RemarksOptimization
parseRemarks "missed" = Just RemarksMissed
parseRemarks "all" = Just RemarksAll
parseRemarks _ = Nothing

parseFormat :: String -> Maybe MessageFormat
parseFormat "human" = Just FormatHuman
parseFormat "short" = Just FormatShort
parseFormat "jsonl" = Just FormatJSONLines
parseFormat "sarif" = Just FormatSARIF
parseFormat _ = Nothing

parseColor :: String -> Maybe ColorMode
parseColor "auto" = Just ColorAuto
parseColor "always" = Just ColorAlways
parseColor "never" = Just ColorNever
parseColor _ = Nothing

printDriverHelp :: IO ()
printDriverHelp = putStrLn $ unlines
    [ "Usage: tulam [COMMAND] [OPTIONS]"
    , ""
    , "Commands:"
    , "  check [PRODUCT|FILE]   Check a project product, or one .tl file"
    , "  run [PRODUCT|FILE]     Build and run a project product, or one .tl file"
    , "  build [PRODUCT|FILE]   Build a project product, or one .tl file"
    , "  test [PRODUCT]         Build and run a TestSuite product"
    , "  lock                   Resolve dependencies and write tulam.lock"
    , "  project show           Show the selected project configuration"
    , "  project graph          Show the dependency-first source module graph"
    , "  explain CODE           Explain a stable diagnostic code"
    , "  stages                 List registered compiler stages"
    , ""
    , "Feedback options:"
    , "  --diagnostic-detail concise|normal|detailed|explain"
    , "  --verbosity silent|errors|warnings|normal|verbose|trace"
    , "  --remarks off|summary|optimization|missed|all"
    , "  --message-format human|short|jsonl|sarif"
    , "  --color auto|always|never"
    , "  --max-errors N"
    , "  --project PATH  --product NAME  --profile NAME"
    , "  --locked  --offline"
    , "  --backend bytecode|native  --entry NAME  --output PATH"
    , "  --fp-contract=off|fast  (default: off)"
    ]

handleInternalError :: SomeException -> IO ()
handleInternalError exception = do
    enabled <- resolveColor ColorAuto
    hPutStrLn stderr $ renderDiagnostic
      (defaultRenderOptions { renderColor = enabled, renderDetail = DetailDetailed }) Nothing
      (addHelp "Please report this compiler defect with the command and source file."
        (mkDiagnostic "TLC-INTERNAL-0001" stageInternal SeverityError InternalDiagnostic
          SourceInteractive "internal compiler error" (show exception)))
    exitFailure

greetings = do
    putStrLn "Welcome to tulam!"
    putStrLn $ "Version " ++ showVersion version
    putStrLn "(c) Copyright 2016-2026 by Anton Antich (anton@everworker.ai)\n"
    putStrLn "Type :help for help on commands or :load a file.\n"
    
