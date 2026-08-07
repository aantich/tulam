{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Discovery and validation of the compiler-shipped native toolchain.
-- Installed compiler paths are resolved from the executable bundle; source
-- builds may opt into an explicit development bundle with TULAM_TOOLCHAIN.
module Compiler.Toolchain
  ( ToolchainBundle(..)
  , pinnedLLVMVersion
  , discoverToolchainBundle
  ) where

import Control.Exception (IOException, try)
import Compiler.JITProtocol (jitProtocolVersion)
import Data.Aeson (FromJSON(..), eitherDecodeFileStrict', withObject, (.:))
import GHC.Generics (Generic)
import System.Directory
  ( canonicalizePath, doesDirectoryExist, doesFileExist, getCurrentDirectory )
import System.Environment (getExecutablePath, lookupEnv)
import System.FilePath ((</>), isAbsolute, takeDirectory)
import System.Info (arch, os)

pinnedLLVMVersion :: String
pinnedLLVMVersion = "22.1.8"

data ToolchainManifest = ToolchainManifest
  { manifestSchemaVersion :: Int
  , manifestLLVMVersion :: String
  , manifestJITProtocol :: Int
  , manifestPlatform :: String
  , manifestArchitecture :: String
  , manifestJITWorker :: FilePath
  , manifestClangXX :: FilePath
  , manifestLLD :: FilePath
  , manifestRuntimeArtifact :: FilePath
  , manifestCompileArguments :: [String]
  , manifestLinkSearchPaths :: [FilePath]
  , manifestLinkLibraries :: [String]
  , manifestDevelopmentBundle :: Bool
  } deriving (Show, Eq, Generic)

instance FromJSON ToolchainManifest where
  parseJSON = withObject "Tulam toolchain manifest" $ \value ->
    ToolchainManifest <$> value .: "schemaVersion"
      <*> value .: "llvmVersion"
      <*> value .: "jitProtocol"
      <*> value .: "platform"
      <*> value .: "architecture"
      <*> value .: "jitWorker"
      <*> value .: "clangXX"
      <*> value .: "lld"
      <*> value .: "runtimeArtifact"
      <*> value .: "compileArguments"
      <*> value .: "linkSearchPaths"
      <*> value .: "linkLibraries"
      <*> value .: "developmentBundle"

data ToolchainBundle = ToolchainBundle
  { toolchainRoot :: FilePath
  , toolchainLLVMVersion :: String
  , toolchainJITProtocol :: Int
  , toolchainPlatform :: String
  , toolchainArchitecture :: String
  , toolchainJITWorker :: FilePath
  , toolchainClangXX :: FilePath
  , toolchainLLD :: FilePath
  , toolchainRuntimeArtifact :: FilePath
  , toolchainCompileArguments :: [String]
  , toolchainLinkSearchPaths :: [FilePath]
  , toolchainLinkLibraries :: [String]
  , toolchainDevelopmentBundle :: Bool
  } deriving (Show, Eq)

discoverToolchainBundle :: IO (Either String ToolchainBundle)
discoverToolchainBundle = do
  configured <- lookupEnv "TULAM_TOOLCHAIN"
  executable <- getExecutablePath
  currentDirectory <- getCurrentDirectory
  sourceBundle <- findSourceBundle currentDirectory
  let installedRoot = takeDirectory (takeDirectory executable)
        </> "lib" </> "tulam" </> "toolchain"
      siblingRoot = takeDirectory executable </> "toolchain"
      candidates = maybe [] (:[]) configured
        ++ [installedRoot, siblingRoot]
        ++ maybe [] (:[]) sourceBundle
  found <- firstManifest candidates
  case found of
    Nothing -> pure $ Left $
      "no compiler-shipped toolchain bundle was found; build one with "
        ++ "tools/build-jit-worker.sh or set TULAM_TOOLCHAIN"
    Just manifestPath -> loadBundle manifestPath

firstManifest :: [FilePath] -> IO (Maybe FilePath)
firstManifest [] = pure Nothing
firstManifest (candidate:rest) = do
  let path = candidate </> "manifest.json"
  exists <- doesFileExist path
  if exists then Just <$> canonicalizePath path else firstManifest rest

findSourceBundle :: FilePath -> IO (Maybe FilePath)
findSourceBundle start = do
  absolute <- canonicalizePath start
  search absolute
  where
    search directory = do
      let candidate = directory </> ".tulam-toolchain"
      exists <- doesDirectoryExist candidate
      if exists then pure (Just candidate) else
        let parent = takeDirectory directory
        in if parent == directory then pure Nothing else search parent

loadBundle :: FilePath -> IO (Either String ToolchainBundle)
loadBundle manifestPath = do
  decoded <- try (eitherDecodeFileStrict' manifestPath)
    :: IO (Either IOException (Either String ToolchainManifest))
  case decoded of
    Left problem -> pure $ Left $
      "could not read toolchain manifest: " ++ show problem
    Right (Left problem) -> pure $ Left $
      "invalid toolchain manifest: " ++ problem
    Right (Right manifest)
      | manifestSchemaVersion manifest /= 3 -> pure $ Left
          "unsupported toolchain manifest schema"
      | manifestLLVMVersion manifest /= pinnedLLVMVersion -> pure $ Left $
          "toolchain LLVM version " ++ manifestLLVMVersion manifest
            ++ " does not match compiler version " ++ pinnedLLVMVersion
      | manifestJITProtocol manifest /= jitProtocolVersion -> pure $ Left $
          "toolchain JIT protocol " ++ show (manifestJITProtocol manifest)
            ++ " does not match compiler protocol " ++ show jitProtocolVersion
      | manifestPlatform manifest /= os -> pure $ Left $
          "toolchain platform " ++ manifestPlatform manifest
            ++ " does not match host platform " ++ os
      | manifestArchitecture manifest /= arch -> pure $ Left $
          "toolchain architecture " ++ manifestArchitecture manifest
            ++ " does not match host architecture " ++ arch
      | not (manifestDevelopmentBundle manifest)
          && any isAbsolute (manifestArtifactPaths manifest) -> pure $ Left
          "release toolchain manifests must use relocatable paths"
      | otherwise -> do
          root <- canonicalizePath (takeDirectory manifestPath)
          let resolve path = if isAbsolute path then path else root </> path
              bundle = ToolchainBundle
                { toolchainRoot = root
                , toolchainLLVMVersion = manifestLLVMVersion manifest
                , toolchainJITProtocol = manifestJITProtocol manifest
                , toolchainPlatform = manifestPlatform manifest
                , toolchainArchitecture = manifestArchitecture manifest
                , toolchainJITWorker = resolve (manifestJITWorker manifest)
                , toolchainClangXX = resolve (manifestClangXX manifest)
                , toolchainLLD = resolve (manifestLLD manifest)
                , toolchainRuntimeArtifact =
                    resolve (manifestRuntimeArtifact manifest)
                , toolchainCompileArguments = manifestCompileArguments manifest
                , toolchainLinkSearchPaths =
                    map resolve (manifestLinkSearchPaths manifest)
                , toolchainLinkLibraries = manifestLinkLibraries manifest
                , toolchainDevelopmentBundle =
                    manifestDevelopmentBundle manifest
                }
              required =
                [ ("JIT worker", toolchainJITWorker bundle)
                , ("clang++", toolchainClangXX bundle)
                , ("lld", toolchainLLD bundle)
                , ("native runtime", toolchainRuntimeArtifact bundle)
                ]
          missing <- missingFiles required
          missingSearchPaths <- missingDirectories
            (toolchainLinkSearchPaths bundle)
          let problems = missing ++ map ("link-search-path=" ++)
                missingSearchPaths
          pure $ if null problems then Right bundle else Left $
            "toolchain bundle is incomplete: " ++ unwords problems

manifestArtifactPaths :: ToolchainManifest -> [FilePath]
manifestArtifactPaths manifest =
  [ manifestJITWorker manifest
  , manifestClangXX manifest
  , manifestLLD manifest
  , manifestRuntimeArtifact manifest
  ] ++ manifestLinkSearchPaths manifest

missingFiles :: [(String, FilePath)] -> IO [String]
missingFiles [] = pure []
missingFiles ((label, path):rest) = do
  exists <- doesFileExist path
  remaining <- missingFiles rest
  pure $ if exists then remaining else (label ++ "=" ++ path) : remaining

missingDirectories :: [FilePath] -> IO [FilePath]
missingDirectories [] = pure []
missingDirectories (path:rest) = do
  exists <- doesDirectoryExist path
  remaining <- missingDirectories rest
  pure $ if exists then remaining else path : remaining
