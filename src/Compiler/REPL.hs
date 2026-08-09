{-# LANGUAGE OverloadedStrings #-}

-- | Interactive compilation over the canonical native artifact pipeline.
-- This module owns session transactions and worker orchestration; it contains
-- no evaluator and no Surface-to-runtime lowering path.
module Compiler.REPL
  ( ReplResult(..)
  , submitReplInput
  , typeReplInput
  , replWorkerStatus
  , shutdownReplWorker
  ) where

import Backends.LLVM.NativeCompile
import Compiler.JITProtocol
import Compiler.JITWorker
import Compiler.Toolchain
import Logs
import ModuleSystem (runModulePasses)
import Parser
  ( parseErrorMessage, parseErrorSourceInfo, parseExpr, parseToplevel
  , parseWholeFile )
import State
import Surface
import TypeCheck
  ( TCMode(..), buildTCEnvFromEnvironment, infer, initTCState, resolveConstraints
  , runTC, showTCError, tcBind, zonk )

import Control.Exception (onException)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.State.Strict (get, modify, put)
import qualified Data.Text as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)

data ReplResult
  = ReplDeclarations [Name]
  | ReplValue
      { replStandardOutput :: String
      , replStandardError :: String
      , replValueType :: Expr
      , replValueDisplay :: NativeJITDisplay
      , replLoadedModuleCount :: Int
      , replExecutionMicros :: Integer
      }
  deriving (Show, Eq)

submitReplInput :: Text.Text -> IntState (Either Diagnostic ReplResult)
submitReplInput source = do
  snapshot <- get
  declarations <- parseInteractiveDeclarations snapshot source
  case declarations of
    Right entries -> installDeclarations snapshot source entries
    Left _ -> executeExpression snapshot source

typeReplInput :: Text.Text -> IntState (Either Diagnostic Expr)
typeReplInput source = do
  snapshot <- get
  parsed <- runRegisteredPass (PassId "parse") (parseExpr source)
  put snapshot
  pure $ case parsed of
    Left problem -> Left $ mkDiagnostic "TLC-PARSE-0001" stageParser
      SeverityError SyntaxDiagnostic (parseErrorSourceInfo problem)
      "could not parse type query" (parseErrorMessage problem)
    Right expression ->
      let environment = buildTCEnvFromEnvironment (currentEnvironment snapshot)
          action = infer expression `tcBind` \inferred ->
            resolveConstraints `tcBind` \_ -> zonk inferred
      in case runTC action environment (initTCState TCStrict) of
          Left problems -> Left $ mkDiagnostic "TLC-TYPE-0001" stageTypeCheck
            SeverityError StaticDiagnostic SourceInteractive
            "type query failed" (unlines (map showTCError problems))
          Right (resultType, _) -> Right resultType

replWorkerStatus :: IntState (Either JITWorkerFailure Int)
replWorkerStatus = do
  state <- get
  case replWorker state of
    Nothing -> pure (Right 0)
    Just worker -> do
      status <- liftIO (pingJITWorker worker)
      case status of
        Left _ -> invalidateWorker worker
        Right _ -> pure ()
      pure status

shutdownReplWorker :: IntState ()
shutdownReplWorker = do
  state <- get
  case replWorker state of
    Nothing -> pure ()
    Just worker -> liftIO (stopJITWorker worker)
  modify $ \current -> current { replWorker = Nothing }

parseInteractiveDeclarations
  :: InterpreterState
  -> Text.Text
  -> IntState (Either String [(Expr, SourceInfo)])
parseInteractiveDeclarations snapshot source = do
  put snapshot { parsedModule = [], currentSource = source
               , currentSourceFile = "<interactive>" }
  whole <- runRegisteredPass (PassId "parse") $
    parseWholeFile source "<interactive>"
  case whole of
    Right expressions | not (null expressions) -> do
      state <- get
      pure (Right (parsedModule state))
    _ -> do
      put snapshot { parsedModule = [], currentSource = source
                   , currentSourceFile = "<interactive>" }
      single <- runRegisteredPass (PassId "parse") (parseToplevel source)
      case single of
        Right expression -> pure (Right [(expression, SourceInteractive)])
        Left problem -> put snapshot >> pure (Left (parseErrorMessage problem))

installDeclarations
  :: InterpreterState
  -> Text.Text
  -> [(Expr, SourceInfo)]
  -> IntState (Either Diagnostic ReplResult)
installDeclarations snapshot source entries = do
  put snapshot
    { parsedModule = entries
    , currentSource = source
    , currentSourceFile = "<interactive>"
    , tcErrorCount = 0
    , compilationBlocked = Nothing
    }
  runModulePasses
  completed <- get
  if transactionSucceeded completed
    then do
      let accepted = parsedModule completed
          declarationNames = concatMap (expressionNames . fst) accepted
      put completed
        { parsedModule = accepted ++ parsedModule snapshot
        , currentSource = currentSource snapshot
        , currentSourceFile = currentSourceFile snapshot
        , tcErrorCount = 0
        , compilationBlocked = compilationBlocked snapshot
        }
      pure (Right (ReplDeclarations declarationNames))
    else do
      restoreTransaction snapshot completed
      pure $ Left $ replDiagnostic "interactive declaration was rejected"
        "The previous valid session remains active; see the diagnostics above."

executeExpression
  :: InterpreterState
  -> Text.Text
  -> IntState (Either Diagnostic ReplResult)
executeExpression snapshot source = do
  let hiddenName = nextHiddenName snapshot
      generation = show (replSubmissionCount snapshot + 1)
  installed <- installHiddenExpression snapshot source hiddenName
  case installed of
    Left diagnostic -> pure (Left diagnostic)
    Right compiledState -> do
      artifactDirectory <- ensureArtifactDirectory
      current <- get
      let config = defaultNativeConfig
            { ncOutputPath = artifactDirectory </> ("module-" ++ generation)
            , ncFPContract = fpContractMode (currentFlags compiledState)
            , ncMemoryProfile = memoryProfileMode (currentFlags compiledState)
            , ncToolchainBundle = replToolchainBundle current
            }
      compiled <- compileNativeJITModule
        (currentEnvironment compiledState) compiledState config generation hiddenName
      afterCompilation <- get
      restoreTransaction snapshot afterCompilation
      modify $ \state -> state
        { replSubmissionCount = replSubmissionCount snapshot + 1
        , replArtifactDirectory = Just artifactDirectory
        }
      case compiled of
        Left diagnostic -> pure (Left diagnostic)
        Right jitModule -> executeJITModule config jitModule

installHiddenExpression
  :: InterpreterState
  -> Text.Text
  -> Name
  -> IntState (Either Diagnostic InterpreterState)
installHiddenExpression snapshot source hiddenName = do
  put snapshot { parsedModule = [], currentSource = source
               , currentSourceFile = "<interactive>"
               , tcErrorCount = 0, compilationBlocked = Nothing }
  parsedExpression <- runRegisteredPass (PassId "parse") (parseExpr source)
  case parsedExpression of
    Left problem -> do
      put snapshot
      pure $ Left $ addHelp
        "Enter a complete declaration or expression. Use :{ and :} for multiline input."
        (mkDiagnostic "TLC-PARSE-0001" stageParser SeverityError
          SyntaxDiagnostic (parseErrorSourceInfo problem)
          "could not parse interactive input" (parseErrorMessage problem))
    Right _ -> do
      let wrapper = Text.concat
            ["function ", Text.pack hiddenName, "() = ", source]
      parsedWrapper <- runRegisteredPass (PassId "parse") (parseToplevel wrapper)
      case parsedWrapper of
        Left problem -> do
          put snapshot
          pure $ Left $ mkDiagnostic "TLC-PARSE-0001" stageParser SeverityError
            SyntaxDiagnostic (parseErrorSourceInfo problem)
            "could not construct interactive entry" (parseErrorMessage problem)
        Right expression -> do
          modify $ \state -> state
            { parsedModule = [(expression, SourceInteractive)] }
          runModulePasses
          completed <- get
          if transactionSucceeded completed
            then pure (Right completed)
            else do
              restoreTransaction snapshot completed
              pure $ Left $ replDiagnostic "interactive expression was rejected"
                "The previous valid session remains active; see the diagnostics above."

executeJITModule
  :: NativeConfig
  -> NativeJITModule
  -> IntState (Either Diagnostic ReplResult)
executeJITModule config jitModule = do
  workerResult <- ensureWorker
  case workerResult of
    Left workerDiagnostic -> executeAOTFallback config jitModule workerDiagnostic
    Right worker -> do
      execution <- runRegisteredPass (PassId "jit.execute") $ liftIO $
        runJITModule 30000 worker (njmModulePath jitModule)
          (njmEntrySymbol jitModule) `onException` stopJITWorker worker
      case execution of
        Right JITCompleted
          { jitStdout = standardOutput
          , jitStderr = standardError
          , jitLoadedModules = moduleCount
          , jitExecutionMicros = elapsed
          } -> pure $ Right ReplValue
              { replStandardOutput = standardOutput
              , replStandardError = standardError
              , replValueType = njmResultType jitModule
              , replValueDisplay = njmDisplay jitModule
              , replLoadedModuleCount = moduleCount
              , replExecutionMicros = elapsed
              }
        Right response -> pure $ Left $ replDiagnostic
          "unexpected JIT worker response" (show response)
        Left failure -> do
          invalidateWorker worker
          pure $ Left $ addHelp
            "The worker was discarded. The compiler session is intact and the next expression will start a fresh worker."
            (mkDiagnostic "TLC-RUN-0001" stageNativeRuntime SeverityError
              RuntimeDiagnostic SourceInteractive "isolated JIT execution failed"
              (show failure))

executeAOTFallback
  :: NativeConfig
  -> NativeJITModule
  -> Diagnostic
  -> IntState (Either Diagnostic ReplResult)
executeAOTFallback config jitModule workerDiagnostic = do
  emitCompilerEvent Warnings stageNativeRuntime EventSummary "repl-aot-fallback"
    "ORC worker did not start; using the isolated AOT correctness fallback"
    Nothing [("reason", message workerDiagnostic)]
  state <- get
  let fallbackConfig = config
        { ncOutputPath = ncOutputPath config ++ "-aot"
        , ncToolchainBundle = replToolchainBundle state
        }
  compiled <- compileJITModuleAOT fallbackConfig jitModule
  case compiled of
    CompileDiagnostic diagnostic -> pure (Left diagnostic)
    CompileError problem -> pure $ Left $ mkDiagnostic "TLC-TOOL-0001"
      stageToolchain SeverityError ToolchainDiagnostic SourceInteractive
      "AOT REPL fallback failed" problem
    CompileIR _ -> pure $ Left $ replDiagnostic "AOT REPL fallback failed"
      "The fallback unexpectedly returned LLVM text instead of an executable."
    CompileOK executable -> do
      started <- liftIO getPOSIXTime
      (exitCode, standardOutput, standardError) <- liftIO $
        readProcessWithExitCode executable [] ""
      finished <- liftIO getPOSIXTime
      let elapsed = floor ((finished - started) * 1000000)
      pure $ case exitCode of
        ExitSuccess -> Right ReplValue
          { replStandardOutput = standardOutput
          , replStandardError = standardError
          , replValueType = njmResultType jitModule
          , replValueDisplay = njmDisplay jitModule
          , replLoadedModuleCount = 0
          , replExecutionMicros = elapsed
          }
        ExitFailure status -> Left $ mkDiagnostic "TLC-RUN-0001"
          stageNativeRuntime SeverityError RuntimeDiagnostic SourceInteractive
          "AOT REPL fallback program failed" ("exit status " ++ show status)

ensureWorker :: IntState (Either Diagnostic JITWorker)
ensureWorker = do
  state <- get
  case replWorker state of
    Just worker -> do
      alive <- liftIO (pingJITWorker worker)
      case alive of
        Right _ -> pure (Right worker)
        Left _ -> invalidateWorker worker >> ensureWorker
    Nothing -> do
      bundleResult <- case replToolchainBundle state of
        Just bundle -> pure (Right bundle)
        Nothing -> liftIO discoverToolchainBundle
      case bundleResult of
        Left problem -> pure $ Left $ mkDiagnostic "TLC-TOOL-0001"
          stageToolchain SeverityError ToolchainDiagnostic SourceInteractive
          "compiler-shipped JIT worker is unavailable" problem
        Right bundle -> do
          modify $ \current -> current { replToolchainBundle = Just bundle }
          started <- runRegisteredPass (PassId "jit.worker.start") $ liftIO $
            startJITWorker (toolchainJITWorker bundle)
          case started of
            Left failure -> pure $ Left $ mkDiagnostic "TLC-TOOL-0001"
              stageToolchain SeverityError ToolchainDiagnostic SourceInteractive
              "could not start the isolated JIT worker" (show failure)
            Right worker -> do
              modify $ \current -> current
                { replWorker = Just worker
                , replToolchainBundle = Just bundle
                }
              pure (Right worker)

invalidateWorker :: JITWorker -> IntState ()
invalidateWorker worker = do
  liftIO (stopJITWorker worker)
  modify $ \state -> state { replWorker = Nothing }

ensureArtifactDirectory :: IntState FilePath
ensureArtifactDirectory = do
  state <- get
  case replArtifactDirectory state of
    Just directory -> pure directory
    Nothing -> do
      temporary <- liftIO getTemporaryDirectory
      timestamp <- liftIO getPOSIXTime
      let token = filter (`elem` ['0'..'9']) (show timestamp)
          directory = temporary </> ("tulam-repl-" ++ token)
      liftIO $ createDirectoryIfMissing True directory
      modify $ \current -> current { replArtifactDirectory = Just directory }
      pure directory

restoreTransaction :: InterpreterState -> InterpreterState -> IntState ()
restoreTransaction snapshot attempted = put snapshot
  { currentFlags = currentFlags attempted
  , diagnosticBuffer = diagnosticBuffer attempted
  , replWorker = replWorker attempted
  , replToolchainBundle = replToolchainBundle attempted
  , replSubmissionCount = replSubmissionCount attempted
  , replArtifactDirectory = replArtifactDirectory attempted
  , replLoadedFiles = replLoadedFiles attempted
  , replCompilerRoot = replCompilerRoot attempted
  , replNoStdlib = replNoStdlib attempted
  , replProjectModules = replProjectModules attempted
  , replProjectSourceRoots = replProjectSourceRoots attempted
  , replProjectLabel = replProjectLabel attempted
  }

transactionSucceeded :: InterpreterState -> Bool
transactionSucceeded state = tcErrorCount state == 0
  && compilationBlocked state == Nothing

nextHiddenName :: InterpreterState -> Name
nextHiddenName state = "tulamReplValue" ++ show (replSubmissionCount state + 1)

replDiagnostic :: String -> String -> Diagnostic
replDiagnostic title detail = mkDiagnostic "TLC-CLI-0001" stageDriver
  SeverityError GeneralDiagnostic SourceInteractive title detail

expressionNames :: Expr -> [Name]
expressionNames expression = case expression of
  Function lambda -> [lamName lambda]
  Action lambda -> [lamName lambda]
  Value variable _ -> [name variable]
  SumType lambda -> [lamName lambda]
  Primitive lambda -> [lamName lambda]
  Structure lambda _ -> [lamName lambda]
  ClassDecl lambda _ -> [lamName lambda]
  EffectDecl name _ _ _ -> [name]
  Repr userType _ _ _ _ -> maybe [] (:[]) (typeHeadName userType)
  Instance name _ _ _ _ -> [name]
  _ -> []

typeHeadName :: Expr -> Maybe Name
typeHeadName expression = case expression of
  Id typeName -> Just typeName
  App constructor _ -> typeHeadName constructor
  _ -> Nothing
