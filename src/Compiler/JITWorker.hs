{-# LANGUAGE ScopedTypeVariables #-}

-- | Client for the crash-isolated persistent native loader.
module Compiler.JITWorker
  ( JITWorker
  , JITWorkerFailure(..)
  , startJITWorker
  , runJITModule
  , pingJITWorker
  , stopJITWorker
  ) where

import Compiler.JITProtocol

import Control.Exception (IOException, try)
import Data.Aeson (eitherDecodeStrict', encode)
import qualified Data.ByteString.Char8 as ByteString
import qualified Data.ByteString.Lazy as LazyByteString
import Data.IORef
import System.Exit (ExitCode)
import System.IO
import System.Process
import System.Timeout (timeout)

data JITWorker = JITWorker
  { workerInput :: Handle
  , workerOutput :: Handle
  , workerProcess :: ProcessHandle
  , workerNextRequest :: IORef Int
  }

data JITWorkerFailure
  = JITWorkerUnavailable String
  | JITWorkerProtocolError String
  | JITWorkerCrashed (Maybe ExitCode)
  | JITWorkerTimedOut
  | JITExecutionFailed String
  deriving (Show, Eq)

startJITWorker :: FilePath -> IO (Either JITWorkerFailure JITWorker)
startJITWorker workerPath = do
      started <- try $ createProcess (proc workerPath [])
        { std_in = CreatePipe
        , std_out = CreatePipe
        , std_err = Inherit
        }
      case started of
        Left (problem :: IOException) ->
          pure $ Left $ JITWorkerUnavailable (show problem)
        Right (Just inputHandle, Just outputHandle, _, processHandle) -> do
          hSetBuffering inputHandle LineBuffering
          hSetBuffering outputHandle LineBuffering
          ready <- readResponse outputHandle 10000000
          case ready of
            Right JITReady { jitProtocol = protocol }
              | protocol == jitProtocolVersion -> do
                  requestCounter <- newIORef 1
                  pure $ Right $ JITWorker inputHandle outputHandle
                    processHandle requestCounter
              | otherwise -> do
                  terminateProcess processHandle
                  pure $ Left $ JITWorkerProtocolError $
                    "worker protocol " ++ show protocol ++ " does not match compiler protocol "
                      ++ show jitProtocolVersion
            Right response -> do
              terminateProcess processHandle
              pure $ Left $ JITWorkerProtocolError $
                "expected worker readiness, received " ++ show response
            Left failure -> terminateProcess processHandle >> pure (Left failure)
        Right _ -> pure $ Left $ JITWorkerUnavailable
          "worker process did not provide protocol pipes"

runJITModule :: Int -> JITWorker -> FilePath -> String
             -> IO (Either JITWorkerFailure JITResponse)
runJITModule timeoutMilliseconds worker modulePath entrySymbol = do
  requestId <- nextRequestId worker
  sent <- sendRequest worker $ JITLoadAndRun requestId modulePath entrySymbol
  case sent of
    Left failure -> pure (Left failure)
    Right () -> do
      response <- readResponse (workerOutput worker) (timeoutMilliseconds * 1000)
      pure $ response >>= expectResponse requestId

pingJITWorker :: JITWorker -> IO (Either JITWorkerFailure Int)
pingJITWorker worker = do
  requestId <- nextRequestId worker
  sent <- sendRequest worker (JITPing requestId)
  case sent of
    Left failure -> pure (Left failure)
    Right () -> do
      response <- readResponse (workerOutput worker) 2000000
      pure $ case response >>= expectResponse requestId of
        Right JITPong { jitLoadedModules = count } -> Right count
        Right other -> Left $ JITWorkerProtocolError $
          "expected pong, received " ++ show other
        Left failure -> Left failure

stopJITWorker :: JITWorker -> IO ()
stopJITWorker worker = do
  requestId <- nextRequestId worker
  _ <- sendRequest worker (JITShutdown requestId)
  _ <- timeout 2000000 (waitForProcess (workerProcess worker))
  status <- getProcessExitCode (workerProcess worker)
  case status of
    Just _ -> pure ()
    Nothing -> terminateProcess (workerProcess worker)
  ignoreIO (hClose (workerInput worker))
  ignoreIO (hClose (workerOutput worker))

nextRequestId :: JITWorker -> IO Int
nextRequestId worker = atomicModifyIORef' (workerNextRequest worker) $ \current ->
  (current + 1, current)

sendRequest :: JITWorker -> JITRequest -> IO (Either JITWorkerFailure ())
sendRequest worker request = do
  sent <- try $ do
    LazyByteString.hPutStr (workerInput worker) (encode request)
    hPutChar (workerInput worker) '\n'
    hFlush (workerInput worker)
  case sent of
    Left (_ :: IOException) -> workerCrash worker
    Right () -> pure (Right ())

readResponse :: Handle -> Int -> IO (Either JITWorkerFailure JITResponse)
readResponse outputHandle timeoutMicros = do
  received <- timeout timeoutMicros $ try (ByteString.hGetLine outputHandle)
  pure $ case received of
    Nothing -> Left JITWorkerTimedOut
    Just (Left (_ :: IOException)) -> Left (JITWorkerCrashed Nothing)
    Just (Right line) -> case eitherDecodeStrict' line of
      Left problem -> Left $ JITWorkerProtocolError problem
      Right response -> Right response

expectResponse :: Int -> JITResponse -> Either JITWorkerFailure JITResponse
expectResponse requestId response = case response of
  JITCompleted { jitResponseId = responseId }
    | responseId == requestId -> Right response
  JITPong { jitResponseId = responseId }
    | responseId == requestId -> Right response
  JITStopped { jitResponseId = responseId }
    | responseId == requestId -> Right response
  JITFailed { jitResponseId = responseId, jitFailure = problem }
    | responseId == requestId -> Left (JITExecutionFailed problem)
  _ -> Left $ JITWorkerProtocolError $
    "response id did not match request " ++ show requestId ++ ": " ++ show response

workerCrash :: JITWorker -> IO (Either JITWorkerFailure a)
workerCrash worker = do
  status <- getProcessExitCode (workerProcess worker)
  pure (Left (JITWorkerCrashed status))

ignoreIO :: IO () -> IO ()
ignoreIO action = do
  _ <- try action :: IO (Either IOException ())
  pure ()
