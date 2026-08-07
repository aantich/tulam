{-# LANGUAGE OverloadedStrings #-}

-- | Versioned wire contract between the compiler shell and its isolated
-- native loader.  Keeping this contract data-only prevents the worker from
-- becoming a second compiler pipeline.
module Compiler.JITProtocol
  ( jitProtocolVersion
  , JITRequest(..)
  , JITResponse(..)
  ) where

import Data.Aeson
  ( FromJSON(..), ToJSON(..), object, withObject, (.:), (.=) )
import qualified Data.Aeson.Types as Aeson

jitProtocolVersion :: Int
jitProtocolVersion = 1

data JITRequest
  = JITLoadAndRun
      { jitRequestId :: Int
      , jitModulePath :: FilePath
      , jitEntrySymbol :: String
      }
  | JITPing
      { jitRequestId :: Int
      }
  | JITShutdown
      { jitRequestId :: Int
      }
  deriving (Show, Eq)

instance ToJSON JITRequest where
  toJSON request = case request of
    JITLoadAndRun requestId modulePath entrySymbol -> object
      [ "protocol" .= jitProtocolVersion
      , "id" .= requestId
      , "command" .= ("load-run" :: String)
      , "modulePath" .= modulePath
      , "entrySymbol" .= entrySymbol
      ]
    JITPing requestId -> object
      [ "protocol" .= jitProtocolVersion
      , "id" .= requestId
      , "command" .= ("ping" :: String)
      ]
    JITShutdown requestId -> object
      [ "protocol" .= jitProtocolVersion
      , "id" .= requestId
      , "command" .= ("shutdown" :: String)
      ]

instance FromJSON JITRequest where
  parseJSON = withObject "JITRequest" $ \value -> do
    protocol <- value .: "protocol"
    if protocol /= jitProtocolVersion
      then fail "unsupported JIT protocol version"
      else do
        requestId <- value .: "id"
        command <- value .: "command" :: Aeson.Parser String
        case command of
          "load-run" -> JITLoadAndRun requestId
            <$> value .: "modulePath" <*> value .: "entrySymbol"
          "ping" -> pure (JITPing requestId)
          "shutdown" -> pure (JITShutdown requestId)
          _ -> fail "unknown JIT command"

data JITResponse
  = JITReady
      { jitProtocol :: Int
      , jitWorkerPid :: Int
      }
  | JITCompleted
      { jitResponseId :: Int
      , jitStdout :: String
      , jitStderr :: String
      , jitLoadedModules :: Int
      , jitExecutionMicros :: Integer
      }
  | JITPong
      { jitResponseId :: Int
      , jitLoadedModules :: Int
      }
  | JITStopped
      { jitResponseId :: Int
      }
  | JITFailed
      { jitResponseId :: Int
      , jitFailure :: String
      , jitLoadedModules :: Int
      }
  deriving (Show, Eq)

instance ToJSON JITResponse where
  toJSON response = case response of
    JITReady protocol workerPid -> object
      [ "kind" .= ("ready" :: String)
      , "protocol" .= protocol
      , "workerPid" .= workerPid
      ]
    JITCompleted responseId standardOutput standardError modules micros -> object
      [ "kind" .= ("completed" :: String)
      , "id" .= responseId
      , "stdout" .= standardOutput
      , "stderr" .= standardError
      , "loadedModules" .= modules
      , "executionMicros" .= micros
      ]
    JITPong responseId modules -> object
      [ "kind" .= ("pong" :: String)
      , "id" .= responseId
      , "loadedModules" .= modules
      ]
    JITStopped responseId -> object
      [ "kind" .= ("stopped" :: String), "id" .= responseId ]
    JITFailed responseId problem modules -> object
      [ "kind" .= ("failed" :: String)
      , "id" .= responseId
      , "failure" .= problem
      , "loadedModules" .= modules
      ]

instance FromJSON JITResponse where
  parseJSON = withObject "JITResponse" $ \value -> do
    kind <- value .: "kind" :: Aeson.Parser String
    case kind of
      "ready" -> JITReady <$> value .: "protocol" <*> value .: "workerPid"
      "completed" -> JITCompleted <$> value .: "id" <*> value .: "stdout"
        <*> value .: "stderr" <*> value .: "loadedModules"
        <*> value .: "executionMicros"
      "pong" -> JITPong <$> value .: "id" <*> value .: "loadedModules"
      "stopped" -> JITStopped <$> value .: "id"
      "failed" -> JITFailed <$> value .: "id" <*> value .: "failure"
        <*> value .: "loadedModules"
      _ -> fail "unknown JIT response"
