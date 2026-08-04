{-# LANGUAGE OverloadedStrings #-}

module Logs
  ( module Compiler.Source
  , module Compiler.Stage
  , module Compiler.Diagnostic
  , LogPayload
  , LambdaLoggerMonad
  , showAllLogsWSource
  , showAllLogsWSourceMap
  , showErrorWithSource
  , showErrorWithSourceOptions
  , mkLogPayload
  , mkLogPayloadP
  ) where

import Compiler.Diagnostic
import Compiler.Source
import Compiler.Stage
import Control.Monad.IO.Class (liftIO)
import qualified Data.HashMap.Strict as HM
import Data.Text (Text)
import qualified Util.IOLogger as IOLog
import Util.IOLogger (LogMessage(..), LoggerMonadIO)
import Util.PrettyPrinting

type LogPayload = Diagnostic
type LambdaLoggerMonad = LoggerMonadIO LogPayload

showAllLogsWSource :: Text -> LambdaLoggerMonad ()
showAllLogsWSource src = do
  logs <- IOLog.getAllLogs
  liftIO $ mapM_ (putStrLn . showErrorWithSource src) logs

showAllLogsWSourceMap :: HM.HashMap FilePath Text -> Text -> LambdaLoggerMonad ()
showAllLogsWSourceMap srcMap currentSrc = do
  logs <- IOLog.getAllLogs
  liftIO $ mapM_ (\entry ->
    let src = maybe currentSrc id (HM.lookup (filename (payload entry)) srcMap)
    in putStrLn (showErrorWithSource src entry)) logs

showErrorWithSource :: Text -> LogMessage LogPayload -> String
showErrorWithSource = showErrorWithSourceOptions defaultRenderOptions

showErrorWithSourceOptions :: RenderOptions -> Text -> LogMessage LogPayload -> String
showErrorWithSourceOptions opts src entry =
  renderDiagnostic opts (Just src) (withSeverity (severityFor (IOLog.level entry)) (payload entry))
  where
    severityFor IOLog.LogError = SeverityError
    severityFor IOLog.LogWarning = SeverityWarning
    severityFor IOLog.LogInfo = SeverityNote
    severityFor IOLog.LogVerbose = SeverityRemark
    severityFor IOLog.LogDebug = SeverityDebug
    severityFor IOLog.LogTrace = SeverityTrace
    severityFor _ = SeverityNote

mkLogPayload :: SourceInfo -> String -> LogPayload
mkLogPayload = mkLegacyDiagnostic

mkLogPayloadP :: String -> SourceInfo -> String -> LogPayload
mkLogPayloadP prefix si body = mkLegacyDiagnostic si ("[" ++ prefix ++ "] " ++ body)

instance PrettyPrint Diagnostic where
  ppr = renderDiagnostic defaultRenderOptions Nothing
  pprP = renderDiagnostic (defaultRenderOptions { renderColor = False }) Nothing
