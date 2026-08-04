{-# LANGUAGE DeriveGeneric #-}

module Compiler.Source
  ( SourceInfo(..)
  , SourcePosition(..)
  , SourceSpan(..)
  , sourceInfoSpan
  , sourceSpanFile
  ) where

import Data.Binary (Binary(..), getWord8, putWord8)
import qualified Data.Binary as Bin
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import GHC.Generics (Generic)

-- | Parser-level source information retained for binary interface compatibility.
-- New diagnostics use 'SourceSpan'; this value remains the compact provenance
-- attached to existing surface declarations.
data SourceInfo = SourceInfo
  { lineNum :: !Int
  , colNum :: !Int
  , sourceFile :: String
  , notes :: Text
  }
  | SourceInteractive
  deriving (Eq, Generic)

instance Binary SourceInfo where
  put (SourceInfo l c f n) =
    putWord8 0 >> Bin.put l >> Bin.put c >> Bin.put f >> put (TE.encodeUtf8 n)
  put SourceInteractive = putWord8 1
  get = do
    tag <- getWord8
    case tag of
      0 -> SourceInfo <$> Bin.get <*> Bin.get <*> Bin.get
             <*> (TE.decodeUtf8 <$> get)
      _ -> pure SourceInteractive

instance Show SourceInfo where
  show (SourceInfo l c f note) =
    (if null f then "" else f ++ ":")
      ++ "At line " ++ show l ++ ", column " ++ show c ++ ": " ++ show note
  show SourceInteractive = "GENERATED"

data SourcePosition = SourcePosition
  { sourcePosLine :: !Int
  , sourcePosColumn :: !Int
  } deriving (Show, Eq, Ord, Generic)

-- | Half-open source range. Point-only legacy locations use the same start and
-- end position; parser migrations can fill exact ranges without changing the
-- diagnostic API or backend source-map contracts.
data SourceSpan = SourceSpan
  { spanFile :: FilePath
  , spanStart :: !SourcePosition
  , spanEnd :: !SourcePosition
  } deriving (Show, Eq, Ord, Generic)

sourceInfoSpan :: SourceInfo -> Maybe SourceSpan
sourceInfoSpan (SourceInfo l c f _) =
  let p = SourcePosition l c
  in Just (SourceSpan f p p)
sourceInfoSpan SourceInteractive = Nothing

sourceSpanFile :: Maybe SourceSpan -> FilePath
sourceSpanFile = maybe "<interactive>" spanFile
