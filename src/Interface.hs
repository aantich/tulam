{-# LANGUAGE DeriveGeneric, OverloadedStrings #-}

-- | Module interface cache: serialize/deserialize Environment slices for
-- per-module compilation caching. Uses Data.Binary for fast binary encoding.
module Interface
    ( ModuleCache(..)
    , StdlibCache(..)
    , StdlibModule(..)
    , writeModuleCache
    , readModuleCache
    , loadCacheIfFresh
    , writeStdlibCache
    , loadStdlibCacheIfFresh
    , stdlibCacheMatchesModules
    , stdlibCacheMatchesInputs
    , cacheVersion
    , toCachePath
    , ensureCacheDir
    , hashSource
    ) where

import State (Environment, ModuleEnv)
import Surface (Name, ModulePath)
import Compiler.Source.Snapshot (ContentHash, hashContent)

import Data.Binary (Binary(..), encode, decodeOrFail)
import qualified Data.Binary as Bin
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.HashMap.Strict as HM
import Control.Exception (bracketOnError)
import System.Directory
    ( doesFileExist, createDirectoryIfMissing, getModificationTime
    , makeAbsolute, removeFile, renameFile
    )
import System.FilePath ((</>), normalise, takeDirectory)
import Data.List (sort)
import GHC.Generics (Generic)
import System.IO (hClose, openBinaryTempFile)

-- | Cache format version. Bump this when Environment/CLM/Surface types change
-- to auto-invalidate stale caches.
cacheVersion :: Int
cacheVersion = 57  -- v57: cryptographic source and dependency content identities

-- | Cached module: an Environment slice + metadata for freshness checking.
data ModuleCache = ModuleCache
    { mcVersion     :: !Int            -- cache format version
    , mcModuleKey   :: String          -- e.g. "Algebra.Eq"
    , mcSourceHash  :: !ContentHash            -- SHA-256 of source .tl bytes
    , mcDepsHashes  :: [(String, ContentHash)] -- dependency source identities
    , mcEnvironment :: Environment     -- the public slice of this module's env
    } deriving (Show, Generic)

instance Binary ModuleCache

-- | One source file covered by the aggregate standard-library cache.
data StdlibModule = StdlibModule
    { smModuleKey :: String
    , smFilePath :: FilePath
    , smSourceHash :: !ContentHash
    } deriving (Show, Generic)

instance Binary StdlibModule

-- | Fully merged standard-library state. Per-module interfaces remain the
-- incremental compilation format; this snapshot removes repeated decoding and
-- merging when a fresh compiler process starts from the canonical Base module.
data StdlibCache = StdlibCache
    { scVersion :: !Int
    , scModules :: [StdlibModule]
    , scEnvironment :: Environment
    , scModuleEnvironment :: ModuleEnv
    , scSourceHashes :: [(String, ContentHash)]
    } deriving (Show, Generic)

instance Binary StdlibCache

-- | Cache directory (relative to project root)
cacheDir :: FilePath
cacheDir = ".tulam-cache"

-- | Convert a module key (e.g. "Algebra.Eq") to a cache file path
toCachePath :: String -> FilePath
toCachePath modKey = cacheDir </> ("v" ++ show cacheVersion) </> (modKey ++ ".tli")

-- | Ensure the cache directory exists
ensureCacheDir :: IO ()
ensureCacheDir = createDirectoryIfMissing True (cacheDir </> ("v" ++ show cacheVersion))

-- | Exact cryptographic source identity used by all interface cache layers.
hashSource :: T.Text -> ContentHash
hashSource = hashContent . TE.encodeUtf8

-- | Write a ModuleCache to disk
writeModuleCache :: ModuleCache -> IO ()
writeModuleCache mc = do
    ensureCacheDir
    let path = toCachePath (mcModuleKey mc)
        payload = encode (mc { mcVersion = cacheVersion })
    writeCachePayload path payload

-- | Write the aggregate standard-library cache atomically.
writeStdlibCache :: StdlibCache -> IO ()
writeStdlibCache cache = do
    ensureCacheDir
    writeCachePayload stdlibCachePath
      (encode (cache { scVersion = cacheVersion }))

writeCachePayload :: FilePath -> BL.ByteString -> IO ()
writeCachePayload path payload = do
    let directory = takeDirectory path
    -- Conformance workers commonly compile in parallel and must never decode
    -- another worker's partial cache file.
    bracketOnError
      (openBinaryTempFile directory ".tulam-interface.tmp")
      (\(temporary, handle) -> hClose handle >> removeFile temporary)
      (\(temporary, handle) -> do
          BL.hPut handle payload
          hClose handle
          renameFile temporary path)

-- | Read a ModuleCache from disk. Returns Nothing on decode failure or missing file.
readModuleCache :: String -> IO (Maybe ModuleCache)
readModuleCache modKey = do
    let path = toCachePath modKey
    exists <- doesFileExist path
    if not exists then return Nothing
    else do
        strict <- BS.readFile path
        let bytes = BL.fromStrict strict
        case decodeOrFail bytes of
            Left _ -> return Nothing
            Right (_, _, mc)
                | mcVersion mc /= cacheVersion -> return Nothing
                | otherwise -> return (Just mc)

stdlibCachePath :: FilePath
stdlibCachePath = toCachePath "__stdlib__"

-- | Read the aggregate cache envelope. The caller must validate it against an
-- already acquired immutable source world; this function never opens sources.
loadStdlibCacheIfFresh :: IO (Maybe StdlibCache)
loadStdlibCacheIfFresh = do
    exists <- doesFileExist stdlibCachePath
    if not exists then return Nothing else do
        strict <- BS.readFile stdlibCachePath
        case decodeOrFail (BL.fromStrict strict) of
            Left _ -> return Nothing
            Right (_, _, cache)
                | scVersion cache /= cacheVersion -> return Nothing
                | otherwise -> return (Just cache)

-- | Check that an aggregate snapshot covers exactly the module graph selected
-- by the current Base entry point. Source hashes alone cannot detect a module
-- that still exists on disk but was removed from Base's dependency graph.
-- Comparing canonical paths also prevents a cache built against one library
-- search root from satisfying an identically named module in another root.
stdlibCacheMatchesModules :: [(String, FilePath)] -> StdlibCache -> IO Bool
stdlibCacheMatchesModules expected cache = do
    expectedModules <- canonicalModules expected
    cachedModules <- canonicalModules
      [(smModuleKey source, smFilePath source) | source <- scModules cache]
    return (expectedModules == cachedModules)
  where
    canonicalModules modules = sort <$> mapM canonicalModule modules
    canonicalModule (moduleKey, sourcePath) = do
        absolutePath <- makeAbsolute sourcePath
        return (moduleKey, normalise absolutePath)

-- | Validate both graph identity and source content against immutable inputs.
stdlibCacheMatchesInputs :: [(String, FilePath, ContentHash)] -> StdlibCache -> IO Bool
stdlibCacheMatchesInputs expected cache = do
    expectedModules <- canonicalInputs expected
    cachedModules <- canonicalInputs
      [(smModuleKey source, smFilePath source, smSourceHash source)
      | source <- scModules cache]
    pure (expectedModules == cachedModules)
  where
    canonicalInputs modules = sort <$> mapM canonicalInput modules
    canonicalInput (moduleKey, sourcePath, sourceHash) = do
        absolutePath <- makeAbsolute sourcePath
        pure (moduleKey, normalise absolutePath, sourceHash)

-- | Load a cached module if the cache is fresh (source hasn't changed
-- and all dependency source hashes still match what was cached).
loadCacheIfFresh :: String -> ContentHash -> HM.HashMap String ContentHash -> IO (Maybe ModuleCache)
loadCacheIfFresh modKey currentHash currentDepHashes = do
    mCache <- readModuleCache modKey
    case mCache of
        Nothing -> return Nothing
        Just mc -> do
            if mcSourceHash mc /= currentHash
                then return Nothing  -- source changed
                else if not (depsMatch (mcDepsHashes mc) currentDepHashes)
                    then return Nothing  -- dependency changed
                    else return (Just mc)
  where
    -- Check that every cached dep hash matches the current hash for that dep
    depsMatch [] _ = True
    depsMatch ((dk, dh):rest) current =
        case HM.lookup dk current of
            Just h  -> h == dh && depsMatch rest current
            Nothing -> False  -- dep not loaded yet = stale cache
