{-# LANGUAGE RecordWildCards #-}

module Compiler.Source.Provider
  ( DocumentOverlay(..)
  , SourceSession, newSourceSession, acquireSessionDiskSnapshot
  , filesystemSourceProvider
  , overlaySourceProvider
  , acquirePlannedSnapshot
  , acquireDiskSnapshot
  ) where

import Compiler.Input
import Compiler.Source.Snapshot

import Control.Exception (IOException, try)
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.IORef
import System.Directory
  ( canonicalizePath
  , doesFileExist
  , getFileSize
  , getModificationTime
  )

data DocumentOverlay = DocumentOverlay
  { overlayRevision :: DocumentRevision
  , overlayBytes :: ByteString
  } deriving (Show, Eq)

-- Operational acquisition state belongs to the input/session owner. No stage
-- product retains this supply, and already published snapshots never change.
newtype SourceSession = SourceSession (IORef (Map DocumentId DocumentRevision))
  deriving Eq
instance Show SourceSession where show _ = "<source session>"

newSourceSession :: IO SourceSession
newSourceSession = SourceSession <$> newIORef Map.empty

acquireSessionDiskSnapshot :: SourceSession -> DocumentId -> DocumentRole
                          -> SourceOwnership -> FilePath
                          -> IO (Either SourceAcquisitionProblem DocumentSnapshot)
acquireSessionDiskSnapshot (SourceSession revisions) ident role ownership path = do
  reserved <- atomicModifyIORef' revisions $ \known ->
    case Map.lookup ident known of
      Just (DocumentRevision previous) | previous == maxBound -> (known, Nothing)
      previous -> let revision = maybe (DocumentRevision 0)
                        (DocumentRevision . (+1) . unDocumentRevision) previous
                  in (Map.insert ident revision known, Just revision)
  case reserved of
    Nothing -> pure (Left (SourceAcquisitionProblem ident "document revision supply exhausted"))
    Just revision -> acquireDiskSnapshot ident revision role ownership path

filesystemSourceProvider :: SourceProvider
filesystemSourceProvider = SourceProvider readFilesystemDocument

overlaySourceProvider :: Map DocumentId DocumentOverlay -> SourceProvider -> SourceProvider
overlaySourceProvider overlays fallback = SourceProvider $ \planned ->
  case Map.lookup (plannedDocumentId planned) overlays of
    Just DocumentOverlay{..} -> pure $ Right $ SourceRead
      overlayRevision EditorOverlay overlayBytes
    Nothing -> readPlannedDocument fallback planned

acquireDiskSnapshot :: DocumentId
                    -> DocumentRevision
                    -> DocumentRole
                    -> SourceOwnership
                    -> FilePath
                    -> IO (Either SourceAcquisitionProblem DocumentSnapshot)
acquireDiskSnapshot ident revision role ownership path = do
  canonicalResult <- try (canonicalizePath path) :: IO (Either IOException FilePath)
  let canonical = either (const path) id canonicalResult
      planned = PlannedDocument ident revision (DiskLocator canonical path) role ownership
  acquirePlannedSnapshot filesystemSourceProvider planned

acquirePlannedSnapshot
  :: SourceProvider
  -> PlannedDocument
  -> IO (Either SourceAcquisitionProblem DocumentSnapshot)
acquirePlannedSnapshot provider planned = do
  result <- readPlannedDocument provider planned
  pure $ case result of
    Left problem -> Left problem
    Right SourceRead{..} -> Right $ mkDocumentSnapshot
      (plannedDocumentId planned)
      sourceReadRevision
      (plannedLocator planned)
      (plannedRole planned)
      sourceReadOrigin
      sourceReadBytes

readFilesystemDocument :: PlannedDocument
                       -> IO (Either SourceAcquisitionProblem SourceRead)
readFilesystemDocument planned = case plannedLocator planned of
  DiskLocator{locatorCanonicalPath = path} -> stableRead 2 path
  locator -> pure $ Left $ SourceAcquisitionProblem (plannedDocumentId planned)
    ("filesystem provider cannot read " ++ show locator)
  where
    stableRead attempts path = do
      exists <- doesFileExist path
      if not exists
        then pure $ Left $ SourceAcquisitionProblem (plannedDocumentId planned)
          ("source file does not exist: " ++ path)
        else do
          before <- fileStamp path
          bytesResult <- try (ByteString.readFile path) :: IO (Either IOException ByteString)
          after <- fileStamp path
          case (before, bytesResult, after) of
            (Right firstStamp, Right bytes, Right secondStamp)
              | firstStamp == secondStamp -> pure $ Right $
                  SourceRead (plannedRevision planned) DiskSnapshot bytes
              | attempts > 0 -> stableRead (attempts - 1) path
              | otherwise -> pure $ Left $ SourceAcquisitionProblem
                  (plannedDocumentId planned) ("source changed while being acquired: " ++ path)
            (_, Left problem, _) -> pure $ Left $ SourceAcquisitionProblem
              (plannedDocumentId planned) ("cannot read source file " ++ path ++ ": " ++ show problem)
            (Left problem, _, _) -> pure $ Left $ SourceAcquisitionProblem
              (plannedDocumentId planned) ("cannot inspect source file " ++ path ++ ": " ++ problem)
            (_, _, Left problem) -> pure $ Left $ SourceAcquisitionProblem
              (plannedDocumentId planned) ("cannot revalidate source file " ++ path ++ ": " ++ problem)

fileStamp :: FilePath -> IO (Either String (Integer, String))
fileStamp path = do
  result <- try $ do
    size <- getFileSize path
    modified <- getModificationTime path
    pure (size, show modified)
  pure $ case result of
    Left problem -> Left (show (problem :: IOException))
    Right stamp -> Right stamp
