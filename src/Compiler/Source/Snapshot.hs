{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

module Compiler.Source.Snapshot
  ( WorkspaceId(..)
  , DocumentId(..)
  , DocumentRevision(..)
  , ContentHash(..)
  , SourceWorldFingerprint(..)
  , SourceLocator(..)
  , DocumentRole(..)
  , SnapshotOrigin(..)
  , ByteRange(..)
  , BytePosition(..)
  , Utf16Position(..)
  , LineIndex
  , SnapshotProblem(..)
  , DocumentSpan(..)
  , DocumentSnapshot
  , mkDocumentSnapshot
  , overlaySnapshot
  , snapshotDocumentId
  , snapshotRevision
  , snapshotContentHash
  , snapshotBytes
  , snapshotLineIndex
  , snapshotLocator
  , snapshotRole
  , snapshotOrigin
  , sourceLocatorDisplayName
  , decodeSnapshotUtf8
  , bytePositionAt
  , byteOffsetAt
  , utf16PositionAt
  , documentSpan
  , hashContent
  ) where

import Crypto.Hash (Digest, SHA256, hash)
import Data.Binary (Binary)
import Data.ByteArray.Encoding (Base(Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import qualified Data.ByteString as ByteString
import GHC.Generics (Generic)

newtype WorkspaceId = WorkspaceId { unWorkspaceId :: String }
  deriving (Show, Eq, Ord)

data DocumentId = DocumentId
  { documentWorkspace :: WorkspaceId
  , documentLogicalName :: String
  } deriving (Show, Eq, Ord)

newtype DocumentRevision = DocumentRevision { unDocumentRevision :: Int }
  deriving (Show, Eq, Ord)

newtype ContentHash = ContentHash { unContentHash :: String }
  deriving (Show, Eq, Ord, Generic)

instance Binary ContentHash

newtype SourceWorldFingerprint = SourceWorldFingerprint
  { unSourceWorldFingerprint :: String
  } deriving (Show, Eq, Ord)

data SourceLocator
  = DiskLocator
      { locatorCanonicalPath :: FilePath
      , locatorDisplayPath :: FilePath
      }
  | VirtualLocator
      { locatorVirtualName :: String
      }
  | BundleLocator
      { locatorBundleName :: String
      , locatorBundleEntry :: FilePath
      }
  deriving (Show, Eq, Ord)

data DocumentRole
  = RoleProjectModule
  | RoleDependencyModule
  | RoleStandardLibraryModule
  | RoleProviderModule
  | RoleProjectManifest
  | RoleProjectLock
  | RoleInteractiveCell
  deriving (Show, Eq, Ord, Enum, Bounded)

data SnapshotOrigin
  = DiskSnapshot
  | EditorOverlay
  | ReplSnapshot
  | BundleSnapshot
  deriving (Show, Eq, Ord, Enum, Bounded)

data ByteRange = ByteRange
  { byteRangeStart :: !Int
  , byteRangeEnd :: !Int
  } deriving (Show, Eq, Ord)

data BytePosition = BytePosition
  { bytePositionLine :: !Int
  , bytePositionColumn :: !Int
  } deriving (Show, Eq, Ord)

data Utf16Position = Utf16Position
  { utf16PositionLine :: !Int
  , utf16PositionColumn :: !Int
  } deriving (Show, Eq, Ord)

data LineIndex = LineIndex
  { indexedLength :: !Int
  , indexedLineStarts :: ![Int]
  } deriving (Show, Eq)

data SnapshotProblem
  = OffsetOutOfBounds !Int !Int
  | PositionOutOfBounds !BytePosition
  | InvalidByteRange !ByteRange !Int
  | InvalidUtf8 String
  | NonMonotonicRevision !DocumentRevision !DocumentRevision
  deriving (Show, Eq)

data DocumentSpan = DocumentSpan
  { documentSpanDocument :: DocumentId
  , documentSpanRevision :: DocumentRevision
  , documentSpanBytes :: ByteRange
  } deriving (Show, Eq, Ord)

data DocumentSnapshot = DocumentSnapshot
  { storedSnapshotDocumentId :: DocumentId
  , storedSnapshotRevision :: DocumentRevision
  , storedSnapshotContentHash :: ContentHash
  , storedSnapshotBytes :: ByteString
  , storedSnapshotLineIndex :: LineIndex
  , storedSnapshotLocator :: SourceLocator
  , storedSnapshotRole :: DocumentRole
  , storedSnapshotOrigin :: SnapshotOrigin
  } deriving (Show, Eq)

sourceLocatorDisplayName :: SourceLocator -> FilePath
sourceLocatorDisplayName DiskLocator{locatorDisplayPath = path} = path
sourceLocatorDisplayName VirtualLocator{locatorVirtualName = name} = name
sourceLocatorDisplayName BundleLocator{locatorBundleName = bundle, locatorBundleEntry = entry} =
  bundle ++ ":" ++ entry

mkDocumentSnapshot :: DocumentId
                   -> DocumentRevision
                   -> SourceLocator
                   -> DocumentRole
                   -> SnapshotOrigin
                   -> ByteString
                   -> DocumentSnapshot
mkDocumentSnapshot ident revision locator role origin bytes = DocumentSnapshot
  { storedSnapshotDocumentId = ident
  , storedSnapshotRevision = revision
  , storedSnapshotContentHash = hashContent bytes
  , storedSnapshotBytes = bytes
  , storedSnapshotLineIndex = buildLineIndex bytes
  , storedSnapshotLocator = locator
  , storedSnapshotRole = role
  , storedSnapshotOrigin = origin
  }

overlaySnapshot
  :: DocumentRevision
  -> ByteString
  -> DocumentSnapshot
  -> Either SnapshotProblem DocumentSnapshot
overlaySnapshot revision bytes previous
  | revision <= storedSnapshotRevision previous =
      Left (NonMonotonicRevision (storedSnapshotRevision previous) revision)
  | otherwise = Right $ mkDocumentSnapshot
      (storedSnapshotDocumentId previous)
      revision
      (storedSnapshotLocator previous)
      (storedSnapshotRole previous)
      EditorOverlay
      bytes

decodeSnapshotUtf8 :: DocumentSnapshot -> Either SnapshotProblem Text
decodeSnapshotUtf8 document = case TextEncoding.decodeUtf8' (storedSnapshotBytes document) of
  Left problem -> Left (InvalidUtf8 (show problem))
  Right value -> Right value

bytePositionAt :: LineIndex -> Int -> Either SnapshotProblem BytePosition
bytePositionAt LineIndex{indexedLength = length', indexedLineStarts = starts} offset
  | offset < 0 || offset > length' = Left (OffsetOutOfBounds offset length')
  | otherwise =
      let preceding = takeWhile (<= offset) starts
          line = max 0 (length preceding - 1)
          start = if null preceding then 0 else last preceding
      in Right (BytePosition line (offset - start))

byteOffsetAt :: LineIndex -> BytePosition -> Either SnapshotProblem Int
byteOffsetAt LineIndex{indexedLength = length', indexedLineStarts = starts}
    position@(BytePosition line column)
  | line < 0 || line >= length starts || column < 0 = Left (PositionOutOfBounds position)
  | otherwise =
      let start = starts !! line
          end = case drop (line + 1) starts of
            next:_ -> next - 1
            [] -> length'
          offset = start + column
      in if offset <= end
           then Right offset
           else Left (PositionOutOfBounds position)

utf16PositionAt :: DocumentSnapshot -> Int -> Either SnapshotProblem Utf16Position
utf16PositionAt document offset = do
  BytePosition line _ <- bytePositionAt (storedSnapshotLineIndex document) offset
  let starts = indexedLineStarts (storedSnapshotLineIndex document)
      start = starts !! line
      prefix = ByteString.take (offset - start) (ByteString.drop start (storedSnapshotBytes document))
  text <- case TextEncoding.decodeUtf8' prefix of
    Left problem -> Left (InvalidUtf8 (show problem))
    Right value -> Right value
  let width character = if fromEnum character > 0xffff then 2 else 1
  pure (Utf16Position line (Text.foldl' (\total character -> total + width character) 0 text))

documentSpan :: DocumentSnapshot -> ByteRange -> Either SnapshotProblem DocumentSpan
documentSpan document range@(ByteRange start end)
  | start < 0 || end < start || end > ByteString.length (storedSnapshotBytes document) =
      Left (InvalidByteRange range (ByteString.length (storedSnapshotBytes document)))
  | otherwise = Right (DocumentSpan
      (storedSnapshotDocumentId document) (storedSnapshotRevision document) range)

hashContent :: ByteString -> ContentHash
hashContent bytes = ContentHash $ map (toEnum . fromEnum) $ ByteString.unpack
  (convertToBase Base16 (hash bytes :: Digest SHA256))

buildLineIndex :: ByteString -> LineIndex
buildLineIndex bytes = LineIndex (ByteString.length bytes) (reverse (go 0 [0]))
  where
    go offset starts
      | offset >= ByteString.length bytes = starts
      | ByteString.index bytes offset == 13
          && offset + 1 < ByteString.length bytes
          && ByteString.index bytes (offset + 1) == 10 =
          go (offset + 2) (offset + 2 : starts)
      | ByteString.index bytes offset == 10 || ByteString.index bytes offset == 13 =
          go (offset + 1) (offset + 1 : starts)
      | otherwise = go (offset + 1) starts

-- Ordinary functions preserve immutable construction; record selectors stay private.
snapshotDocumentId :: DocumentSnapshot -> DocumentId
snapshotDocumentId = storedSnapshotDocumentId

snapshotRevision :: DocumentSnapshot -> DocumentRevision
snapshotRevision = storedSnapshotRevision

snapshotContentHash :: DocumentSnapshot -> ContentHash
snapshotContentHash = storedSnapshotContentHash

snapshotBytes :: DocumentSnapshot -> ByteString
snapshotBytes = storedSnapshotBytes

snapshotLineIndex :: DocumentSnapshot -> LineIndex
snapshotLineIndex = storedSnapshotLineIndex

snapshotLocator :: DocumentSnapshot -> SourceLocator
snapshotLocator = storedSnapshotLocator

snapshotRole :: DocumentSnapshot -> DocumentRole
snapshotRole = storedSnapshotRole

snapshotOrigin :: DocumentSnapshot -> SnapshotOrigin
snapshotOrigin = storedSnapshotOrigin
