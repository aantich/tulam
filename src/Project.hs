{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

module Project
  ( projectFileName
  , ProjectManifest(..)
  , ProjectConfig(..)
  , Product(..)
  , ProductKind(..)
  , EntryPoint(..)
  , Dependency(..)
  , DependencySource(..)
  , BuildProfile(..)
  , OptimizationLevel(..)
  , DebugInfoMode(..)
  , ProjectFPContract(..)
  , ProjectProblem(..)
  , ResolvedDependency(..)
  , ProjectModule(..)
  , ProjectBuildPlan(..)
  , ProjectLock(..)
  , ProjectLockDependency(..)
  , AcquiredProjectInputs
  , PublishedProjectInputs
  , discoverProjectManifest
  , discoverTulamRoot
  , loadProjectManifest
  , selectProduct
  , selectProfile
  , projectRootRequests
  , resolveProjectBuild
  , acquireProjectInputs
  , publishProjectInputs
  , verifyProjectInputs
  , buildProjectPlanFromPublished
  , discoverContainedTulamFiles
  , projectProblemStage
  , updateProjectLock
  ) where

import Surface
import State
import ModuleSystem
  ( extractImports
  , extractModuleKey
  , detectCycles
  , loadFileQuiet
  , loadFileQuietSnapshot
  , loadModuleTree
  , modPathToKey
  , SnapshotParseProblem(..)
  , runParseSnapshot
  )
import Compiler.Input
import Compiler.Source.Provider
  ( SourceSession, acquireSessionDiskSnapshot )
import Compiler.Source.Snapshot
import Compiler.Stage (StageId, stageInput, stageProject)

import Control.Exception (IOException, try)
import Control.Monad (filterM, foldM, forM, forM_, unless, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT, runExceptT, throwE)
import Control.Monad.Trans.State.Strict (StateT, evalStateT, get, modify)
import Crypto.Hash (Digest, SHA256, hash)
import Data.Aeson
  ( FromJSON(..)
  , ToJSON(..)
  , eitherDecodeStrict'
  , encodeFile
  , object
  , withObject
  , (.:)
  , (.=)
  )
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as ByteString8
import Data.Char (isAlphaNum, isHexDigit, toLower)
import qualified Data.HashMap.Strict as Map
import Data.List (intercalate, nub, sort, sortOn)
import Data.Maybe (catMaybes, fromMaybe)
import qualified Data.Set as Set
import GHC.Generics (Generic)
import System.Directory
  ( canonicalizePath
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , getCurrentDirectory
  , listDirectory
  , makeAbsolute
  , renameFile
  )
import System.Environment (getExecutablePath, lookupEnv)
import System.Exit (ExitCode(..))
import System.FilePath
  ( (</>)
  , dropExtension
  , isExtensionOf
  , isAbsolute
  , joinPath
  , makeRelative
  , normalise
  , splitDirectories
  , takeDirectory
  , takeFileName
  )
import System.Process (readProcessWithExitCode)

projectFileName :: FilePath
projectFileName = "tulam.project.tl"

data ProjectManifest = ProjectManifest
  { manifestPath :: FilePath
  , projectRoot :: FilePath
  , projectConfig :: ProjectConfig
  , manifestSnapshot :: DocumentSnapshot
  } deriving (Show, Eq, Generic)

data ProjectConfig = ProjectConfig
  { projectName :: String
  , projectProducts :: [Product]
  , projectDependencies :: [Dependency]
  , projectProfiles :: [BuildProfile]
  , projectDefaultProduct :: String
  , projectDefaultProfile :: String
  } deriving (Show, Eq, Generic)

data ProductKind = ProductLibrary | ProductExecutable | ProductTest | ProductBenchmark
  deriving (Show, Eq, Ord, Generic)

data EntryPoint = EntryPoint
  { entryModuleName :: String
  , entryDefinition :: String
  } deriving (Show, Eq, Generic)

data Product = Product
  { productKind :: ProductKind
  , productName :: String
  , productSourceRoots :: [FilePath]
  , productRootModules :: [String]
  , productEntry :: Maybe EntryPoint
  , productDependencies :: [String]
  } deriving (Show, Eq, Generic)

data DependencySource
  = LocalDependency FilePath
  | GitPinnedDependency String String (Maybe FilePath)
  deriving (Show, Eq, Generic)

data Dependency = Dependency
  { dependencyName :: String
  , dependencySource :: DependencySource
  } deriving (Show, Eq, Generic)

data OptimizationLevel = ProjectO0 | ProjectO1 | ProjectO2 | ProjectO3
  deriving (Show, Eq, Ord, Generic)

data DebugInfoMode = DebugNone | DebugLineTables | DebugFull
  deriving (Show, Eq, Ord, Generic)

data ProjectFPContract = ProjectFPContractOff | ProjectFPContractFast
  deriving (Show, Eq, Ord, Generic)

data BuildProfile = BuildProfile
  { profileName :: String
  , profileOptimization :: OptimizationLevel
  , profileDebugInfo :: DebugInfoMode
  , profileFPContract :: ProjectFPContract
  , profileTargets :: [String]
  } deriving (Show, Eq, Generic)

data ProjectProblem = ProjectProblem
  { projectProblemCode :: String
  , projectProblemTitle :: String
  , projectProblemMessage :: String
  , projectProblemPath :: FilePath
  } deriving (Show, Eq, Generic)

data ResolvedDependency = ResolvedDependency
  { resolvedDependencyName :: String
  , resolvedDependencyRoot :: FilePath
  , resolvedDependencySource :: DependencySource
  , resolvedDependencyRevision :: Maybe String
  , resolvedDependencyHash :: String
  } deriving (Show, Eq, Generic)

data ProjectModule = ProjectModule
  { projectModuleName :: String
  , projectModulePath :: FilePath
  , projectModuleOwner :: String
  , projectModuleImports :: [String]
  , projectModuleDeclarations :: [Expr]
  , projectModuleSnapshot :: DocumentSnapshot
  , projectModuleOwnership :: SourceOwnership
  } deriving (Show, Eq, Generic)

data ProjectBuildPlan = ProjectBuildPlan
  { planManifest :: ProjectManifest
  , planProduct :: Product
  , planProfile :: BuildProfile
  , planModules :: [ProjectModule]
  , planSourceRoots :: [FilePath]
  , planDependencies :: [ResolvedDependency]
  , planEntryPoint :: Maybe EntryPoint
  , planManifestHash :: String
  , planLockSnapshot :: Maybe DocumentSnapshot
  , planOutputPath :: FilePath
  , planCompilationInputs :: PublishedCompilationInputs
  } deriving (Show, Eq, Generic)

data ProjectLockDependency = ProjectLockDependency
  { lockDependencyName :: String
  , lockDependencySource :: String
  , lockDependencyRevision :: Maybe String
  , lockDependencyHash :: String
  } deriving (Show, Eq, Generic)

data ProjectLock = ProjectLock
  { lockVersion :: Int
  , lockProject :: String
  , lockManifestHash :: String
  , lockDependencies :: [ProjectLockDependency]
  } deriving (Show, Eq, Generic)

instance ToJSON ProjectLockDependency where
  toJSON ProjectLockDependency{..} = object
    [ "name" .= lockDependencyName
    , "source" .= lockDependencySource
    , "revision" .= lockDependencyRevision
    , "contentHash" .= lockDependencyHash
    ]

instance FromJSON ProjectLockDependency where
  parseJSON = withObject "ProjectLockDependency" $ \value -> ProjectLockDependency
    <$> value .: "name"
    <*> value .: "source"
    <*> value .: "revision"
    <*> value .: "contentHash"

instance ToJSON ProjectLock where
  toJSON ProjectLock{..} = object
    [ "version" .= lockVersion
    , "project" .= lockProject
    , "manifestHash" .= lockManifestHash
    , "dependencies" .= lockDependencies
    ]

instance FromJSON ProjectLock where
  parseJSON = withObject "ProjectLock" $ \value -> ProjectLock
    <$> value .: "version"
    <*> value .: "project"
    <*> value .: "manifestHash"
    <*> value .: "dependencies"

problem :: String -> String -> FilePath -> String -> ProjectProblem
problem code title path message = ProjectProblem code title message path

projectProblemStage :: ProjectProblem -> StageId
projectProblemStage issue
  | "TLC-SOURCE-" `prefixOf` projectProblemCode issue = stageInput
  | otherwise = stageProject
  where
    prefixOf expected value = take (length expected) value == expected

discoverProjectManifest :: Maybe FilePath -> IO (Either ProjectProblem FilePath)
discoverProjectManifest explicit = case explicit of
  Just requested -> do
    absolute <- makeAbsolute requested
    isDirectory <- doesDirectoryExist absolute
    let candidate = if isDirectory then absolute </> projectFileName else absolute
    exists <- doesFileExist candidate
    if exists
      then Right <$> canonicalizePath candidate
      else pure $ Left $ problem "TLC-PROJECT-0001" "project manifest not found"
        candidate ("No " ++ projectFileName ++ " exists at the requested location.")
  Nothing -> getCurrentDirectory >>= searchUp
  where
    searchUp directory = do
      absolute <- canonicalizePath directory
      let candidate = absolute </> projectFileName
      exists <- doesFileExist candidate
      if exists
        then Right <$> canonicalizePath candidate
        else let parent = takeDirectory absolute
             in if parent == absolute
                  then pure $ Left $ problem "TLC-PROJECT-0001"
                    "project manifest not found" absolute
                    ("Searched this directory and its parents for " ++ projectFileName ++ ".")
                  else searchUp parent

-- | Find compiler resources without depending on the caller's working
-- directory. TULAM_HOME may name either the repository/install prefix or the
-- lib directory itself; source-tree and stack-installed executables are found
-- by walking ancestors.
discoverTulamRoot :: IO (Either ProjectProblem FilePath)
discoverTulamRoot = do
  configured <- lookupEnv "TULAM_HOME"
  cwd <- getCurrentDirectory
  executable <- getExecutablePath
  let seeds = maybe [] (:[]) configured ++ [cwd, takeDirectory executable]
  found <- firstExisting seeds
  pure $ maybe (Left $ problem "TLC-PROJECT-0002" "compiler resources not found" cwd
      "Could not locate lib/Base.tl. Set TULAM_HOME to the Tulam installation prefix.") Right found
  where
    firstExisting [] = pure Nothing
    firstExisting (seed:rest) = do
      found <- searchSeed seed
      maybe (firstExisting rest) (pure . Just) found
    searchSeed seed = do
      absolute <- makeAbsolute seed
      let direct = absolute </> "Base.tl"
          nested = absolute </> "lib" </> "Base.tl"
      directExists <- doesFileExist direct
      nestedExists <- doesFileExist nested
      if directExists then Just <$> canonicalizePath (takeDirectory absolute)
      else if nestedExists then Just <$> canonicalizePath absolute
      else let parent = takeDirectory absolute
           in if parent == absolute then pure Nothing else searchSeed parent

loadProjectManifest :: SourceSession -> CurrentFlags -> FilePath -> FilePath
                    -> IO (Either ProjectProblem ProjectManifest)
loadProjectManifest session flags tulamRoot path = do
  acquired <- acquireProjectSnapshot session "project-manifest" RoleProjectManifest path
  case acquired of
    Left issue -> pure (Left issue)
    Right document -> do
      parsed <- runParseSnapshot document
      case parsed of
        Left (SnapshotDecodeFailure decodeProblem) -> pure $ Left $ problem "TLC-SOURCE-0013"
          "project manifest is not valid UTF-8" path (show decodeProblem)
        Left (SnapshotGrammarFailure parseFailure) -> pure $ Left $ problem "TLC-PROJECT-0003"
          "could not parse project manifest" path parseFailure
        Right declarations -> case validateManifestShape path declarations of
          Left issue -> pure (Left issue)
          Right () -> case evaluateManifest path declarations of
            Left issue -> pure (Left issue)
            Right config -> do
              checked <- checkManifestWithCompiler session flags tulamRoot document
              if not checked
                then pure $ Left $ problem "TLC-PROJECT-0004"
                  "project manifest failed Tulam checking" path
                  "The manifest did not satisfy the compiler-shipped Tulam.Build.V1 schema."
                else do
                  root <- canonicalizePath (takeDirectory path)
                  case validateConfig path root config of
                    Left issue -> pure (Left issue)
                    Right validated -> pure $ Right ProjectManifest
                      { manifestPath = path
                      , projectRoot = root
                      , projectConfig = validated
                      , manifestSnapshot = document
                      }

checkManifestWithCompiler :: SourceSession -> CurrentFlags -> FilePath -> DocumentSnapshot -> IO Bool
checkManifestWithCompiler session flags tulamRoot document = do
  fresh <- initializeInterpreter
  let initial = fresh { inputSourceSession = Just session }
      libRoot = tulamRoot </> "lib"
      schemaPath = libRoot </> "Tulam" </> "Build" </> "V1.tl"
      state = initial
        { currentFlags = flags
        , libSearchPaths = [libRoot]
        }
      action = do
        loadModuleTree schemaPath
        before <- get
        when (tcErrorCount before == 0 && compilationBlocked before == Nothing) $
          loadFileQuietSnapshot document
  (_, final) <- runIntStateResult action state
  pure (tcErrorCount final == 0 && compilationBlocked final == Nothing)

validateManifestShape :: FilePath -> [Expr] -> Either ProjectProblem ()
validateManifestShape path declarations = do
  let modules = [modulePath | ModuleDecl modulePath <- declarations]
      imports = [(modulePath, spec, target) | Import modulePath spec target <- declarations]
      projectValues = [value | Value value _ <- map unwrapPrivate declarations, name value == "project"]
      invalid = [declaration | declaration <- declarations, not (allowed declaration)]
  unless (modules == [["Project"]]) $
    Left $ problem "TLC-PROJECT-0005" "invalid project module" path
      "The manifest must declare exactly `module Project;`."
  unless (imports == [(["Tulam", "Build", "V1"], ImportAll, Nothing)]) $
    Left $ problem "TLC-PROJECT-0005" "invalid project import" path
      "The manifest may import only `Tulam.Build.V1` without filters or a target qualifier."
  unless (length projectValues == 1) $
    Left $ problem "TLC-PROJECT-0005" "invalid project value" path
      "The manifest must define exactly one `value project : Project = ...;`."
  unless (null invalid) $
    Left $ problem "TLC-PROJECT-0005" "unsupported manifest declaration" path
      ("Project manifests allow only pure helper functions/values; found "
        ++ intercalate ", " (map declarationKind invalid) ++ ".")
  when (any containsForbidden declarations) $
    Left $ problem "TLC-PROJECT-0006" "effectful or target-dependent manifest" path
      "Project manifests cannot contain actions, effects, handlers, intrinsics, targets, externs, or lazy evaluation."
  where
    allowed ModuleDecl{} = True
    allowed Import{} = True
    allowed Function{} = True
    allowed Value{} = True
    allowed (PrivateDecl declaration) = allowed declaration
    allowed _ = False
    unwrapPrivate (PrivateDecl declaration) = declaration
    unwrapPrivate declaration = declaration
    declarationKind declaration = case unwrapPrivate declaration of
      Action{} -> "action"
      EffectDecl{} -> "effect"
      HandlerDecl{} -> "handler"
      TargetBlock{} -> "target"
      Structure{} -> "structure"
      Instance{} -> "instance"
      SumType{} -> "type"
      ClassDecl{} -> "class"
      _ -> "declaration"

containsForbidden :: Expr -> Bool
containsForbidden expression = any forbidden (collect expression)
  where
    forbidden Action{} = True
    forbidden ActionBlock{} = True
    forbidden EffectDecl{} = True
    forbidden HandlerDecl{} = True
    forbidden HandleWith{} = True
    forbidden Intrinsic = True
    forbidden TargetBlock{} = True
    forbidden TargetSwitch{} = True
    forbidden ExternFunc{} = True
    forbidden _ = False
    collect root = root : concatMap collect (children root)
    children (Typed value valueType) = [value, valueType]
    children (Function lambda) = body lambda : map typ (params lambda)
    children (Value variable value) = [typ variable, value]
    children (PrivateDecl value) = [value]
    children (App f arguments) = f : arguments
    children (IfThenElse condition yes no) = [condition, yes, no]
    children (LetIn bindings result) = map snd bindings ++ [result]
    children (NTuple fields) = map snd fields
    children (RecordConstruct _ fields) = map snd fields
    children (RecordUpdate base fields) = base : map snd fields
    children (RecFieldAccess _ base) = [base]
    children (Lit (LList values)) = values
    children (ArrayLit values) = values
    children (Lit (LVec values)) = values
    children (Lit (LNTuple fields)) = map snd fields
    children (BinaryOp _ left right) = [left, right]
    children (UnaryOp _ value) = [value]
    children _ = []

data ManifestValue
  = MVString String
  | MVInt Int
  | MVList [ManifestValue]
  | MVNamed Name [(Name, ManifestValue)]
  | MVPositional Name [ManifestValue]
  | MVTuple [(Maybe Name, ManifestValue)]
  deriving (Show, Eq)

data EvalEnv = EvalEnv
  { evalFunctions :: Map.HashMap Name Lambda
  , evalValues :: Map.HashMap Name Expr
  }

type ManifestEval a = StateT Int (Either String) a

evaluateManifest :: FilePath -> [Expr] -> Either ProjectProblem ProjectConfig
evaluateManifest path declarations =
  let exposed = map unwrap declarations
      functions = Map.fromList [(lamName lambda, lambda) | Function lambda <- exposed]
      values = Map.fromList [(name variable, value) | Value variable value <- exposed]
      env = EvalEnv functions values
      evaluated = evalStateT (evalName env Map.empty [] "project") 0
  in case evaluated of
      Left failure -> Left $ problem "TLC-PROJECT-0007"
        "project manifest evaluation failed" path failure
      Right value -> case decodeProject value of
        Left failure -> Left $ problem "TLC-PROJECT-0008"
          "project manifest has an invalid value" path failure
        Right config -> Right config
  where
    unwrap (PrivateDecl declaration) = declaration
    unwrap declaration = declaration

tick :: ManifestEval ()
tick = do
  count <- get
  when (count >= 100000) $ lift $ Left
    "Manifest evaluation exceeded the 100000-step normalization budget."
  modify (+ 1)

evalName :: EvalEnv -> Map.HashMap Name ManifestValue -> [Name] -> Name
         -> ManifestEval ManifestValue
evalName env locals stack valueName = do
  tick
  case Map.lookup valueName locals of
    Just value -> pure value
    Nothing -> case Map.lookup valueName (evalValues env) of
      Just value
        | valueName `elem` stack -> lift $ Left
            ("Cyclic manifest value: " ++ intercalate " -> " (reverse (valueName:stack)))
        | otherwise -> evalExpr env locals (valueName:stack) value
      Nothing
        | startsUpper valueName -> pure (MVPositional valueName [])
        | otherwise -> lift $ Left ("Unknown manifest name: " ++ valueName)

evalExpr :: EvalEnv -> Map.HashMap Name ManifestValue -> [Name] -> Expr
         -> ManifestEval ManifestValue
evalExpr env locals stack expression = do
  tick
  case expression of
    Typed value _ -> evalExpr env locals stack value
    Lit (LString value) -> pure (MVString value)
    Lit (LInt value) -> pure (MVInt value)
    Lit (LList values) -> MVList <$> mapM (evalExpr env locals stack) values
    ArrayLit values -> MVList <$> mapM (evalExpr env locals stack) values
    Lit (LNTuple fields) -> MVTuple <$> mapM (evalField env locals stack) fields
    Id valueName -> evalName env locals stack valueName
    App (Id functionName) arguments ->
      case Map.lookup functionName (evalFunctions env) of
        Just lambda -> applyLambda env locals stack lambda arguments
        Nothing | startsUpper functionName ->
          MVPositional functionName <$> mapM (evalExpr env locals stack) arguments
        Nothing -> lift $ Left ("Unknown manifest helper function: " ++ functionName)
    App (Function lambda) arguments -> applyLambda env locals stack lambda arguments
    NTuple fields -> MVTuple <$> mapM (evalField env locals stack) fields
    RecordConstruct constructor fields ->
      MVNamed constructor <$> mapM (evalNamedField env locals stack) fields
    RecordUpdate base fields -> do
      evaluatedBase <- evalExpr env locals stack base
      updates <- mapM (evalNamedField env locals stack) fields
      case evaluatedBase of
        MVNamed constructor existing -> pure $ MVNamed constructor (replaceFields existing updates)
        MVTuple existing | all hasName existing -> pure $ MVTuple
          [(fieldName, maybe old id (fieldName >>= (`lookup` updates))) | (fieldName, old) <- existing]
        _ -> lift $ Left "Record update requires a named manifest record value."
    LetIn bindings result -> do
      locals' <- foldM (evalBinding env stack) locals bindings
      evalExpr env locals' stack result
    IfThenElse condition yes no -> do
      conditionValue <- evalExpr env locals stack condition
      case conditionValue of
        MVPositional "True" [] -> evalExpr env locals stack yes
        MVPositional "False" [] -> evalExpr env locals stack no
        _ -> lift $ Left "Manifest if condition did not evaluate to Bool."
    RecFieldAccess (fieldName, fieldIndex) base -> do
      value <- evalExpr env locals stack base
      projectField fieldName fieldIndex value
    ConTuple (ConsTag constructor _) values -> MVPositional constructor <$>
      mapM (evalExpr env locals stack) values
    _ -> lift $ Left ("Unsupported expression in restricted project manifest: " ++ show expression)
  where
    hasName (Just _, _) = True
    hasName _ = False

evalField :: EvalEnv -> Map.HashMap Name ManifestValue -> [Name]
          -> (Maybe Name, Expr) -> ManifestEval (Maybe Name, ManifestValue)
evalField env locals stack (fieldName, value) =
  (fieldName,) <$> evalExpr env locals stack value

evalNamedField :: EvalEnv -> Map.HashMap Name ManifestValue -> [Name]
               -> (Name, Expr) -> ManifestEval (Name, ManifestValue)
evalNamedField env locals stack (fieldName, value) =
  (fieldName,) <$> evalExpr env locals stack value

evalBinding :: EvalEnv -> [Name] -> Map.HashMap Name ManifestValue
            -> (Var, Expr) -> ManifestEval (Map.HashMap Name ManifestValue)
evalBinding env stack locals (variable, value) = do
  evaluated <- evalExpr env locals stack value
  pure (Map.insert (name variable) evaluated locals)

applyLambda :: EvalEnv -> Map.HashMap Name ManifestValue -> [Name] -> Lambda -> [Expr]
            -> ManifestEval ManifestValue
applyLambda env locals stack lambda arguments = do
  unless (length (params lambda) == length arguments) $ lift $ Left
    ("Manifest helper " ++ lamName lambda ++ " expects "
      ++ show (length (params lambda)) ++ " arguments, got " ++ show (length arguments) ++ ".")
  values <- mapM (evalExpr env locals stack) arguments
  let locals' = foldl (\scope (variable, value) -> Map.insert (name variable) value scope)
        locals (zip (params lambda) values)
  when (length stack >= 256) $ lift $ Left
    "Manifest helper evaluation exceeded the 256-call depth budget."
  evalExpr env locals' (lamName lambda:stack) (body lambda)

projectField :: Name -> Int -> ManifestValue -> ManifestEval ManifestValue
projectField fieldName fieldIndex value = case value of
  MVNamed _ fields -> maybe missing pure (lookup fieldName fields)
  MVTuple fields -> case [fieldValue | (Just name', fieldValue) <- fields, name' == fieldName] of
    fieldValue:_ -> pure fieldValue
    [] -> positional fields
  MVPositional _ fields -> positional (map (Nothing,) fields)
  _ -> missing
  where
    positional fields
      | fieldIndex >= 0 && fieldIndex < length fields = pure (snd (fields !! fieldIndex))
      | otherwise = missing
    missing = lift $ Left ("Manifest record has no field " ++ fieldName ++ ".")

replaceFields :: [(Name, ManifestValue)] -> [(Name, ManifestValue)]
              -> [(Name, ManifestValue)]
replaceFields existing updates =
  [(fieldName, maybe value id (lookup fieldName updates)) | (fieldName, value) <- existing]

startsUpper :: String -> Bool
startsUpper (first:_) = first >= 'A' && first <= 'Z'
startsUpper [] = False

decodeProject :: ManifestValue -> Either String ProjectConfig
decodeProject value = do
  fields <- named "Project" value
  ProjectConfig
    <$> stringField "name" fields
    <*> (field "products" fields >>= list >>= mapM decodeProduct)
    <*> (field "dependencies" fields >>= list >>= mapM decodeDependency)
    <*> (field "profiles" fields >>= list >>= mapM decodeProfile)
    <*> stringField "defaultProduct" fields
    <*> stringField "defaultProfile" fields

decodeProduct :: ManifestValue -> Either String Product
decodeProduct value = case value of
  MVNamed constructor fields -> case constructor of
    "Library" -> Product ProductLibrary
      <$> stringField "name" fields
      <*> stringListField "sourceRoots" fields
      <*> stringListField "rootModules" fields
      <*> pure Nothing
      <*> stringListField "dependencies" fields
    "Executable" -> executable ProductExecutable fields
    "TestSuite" -> executable ProductTest fields
    "Benchmark" -> executable ProductBenchmark fields
    _ -> Left ("Unknown product constructor: " ++ constructor)
  _ -> Left "Every project product must use a named Product constructor."
  where
    executable kind fields = Product kind
      <$> stringField "name" fields
      <*> stringListField "sourceRoots" fields
      <*> pure []
      <*> (Just <$> (field "entry" fields >>= decodeEntry))
      <*> stringListField "dependencies" fields

decodeEntry :: ManifestValue -> Either String EntryPoint
decodeEntry value = do
  fields <- named "Entry" value
  EntryPoint <$> stringField "moduleName" fields <*> stringField "definition" fields

decodeDependency :: ManifestValue -> Either String Dependency
decodeDependency value = case value of
  MVNamed "Local" fields -> Dependency
    <$> stringField "name" fields
    <*> (LocalDependency <$> stringField "path" fields)
  MVNamed "GitPinned" fields -> do
    dependency <- stringField "name" fields
    url <- stringField "url" fields
    revision <- stringField "revision" fields
    subdirectory <- field "subdirectory" fields >>= optionalString
    pure (Dependency dependency (GitPinnedDependency url revision subdirectory))
  MVNamed constructor _ -> Left ("Unknown dependency constructor: " ++ constructor)
  _ -> Left "Every dependency must use a named Dependency constructor."

decodeProfile :: ManifestValue -> Either String BuildProfile
decodeProfile value = do
  fields <- named "Profile" value
  BuildProfile
    <$> stringField "name" fields
    <*> (field "optimization" fields >>= decodeOptimization)
    <*> (field "debugInfo" fields >>= decodeDebugInfo)
    <*> (field "fpContract" fields >>= decodeFPContract)
    <*> (field "targets" fields >>= list >>= mapM decodeTarget)

decodeOptimization :: ManifestValue -> Either String OptimizationLevel
decodeOptimization value = case nullary value of
  Just "O0" -> Right ProjectO0
  Just "O1" -> Right ProjectO1
  Just "O2" -> Right ProjectO2
  Just "O3" -> Right ProjectO3
  _ -> Left "Profile optimization must be O0, O1, O2, or O3."

decodeDebugInfo :: ManifestValue -> Either String DebugInfoMode
decodeDebugInfo value = case nullary value of
  Just "None" -> Right DebugNone
  Just "LineTables" -> Right DebugLineTables
  Just "Full" -> Right DebugFull
  _ -> Left "Profile debugInfo must be None, LineTables, or Full."

decodeFPContract :: ManifestValue -> Either String ProjectFPContract
decodeFPContract value = case nullary value of
  Just "Off" -> Right ProjectFPContractOff
  Just "Fast" -> Right ProjectFPContractFast
  _ -> Left "Profile fpContract must be Off or Fast."

decodeTarget :: ManifestValue -> Either String String
decodeTarget (MVPositional "TargetProfileId" [MVString target]) = Right target
decodeTarget value = do
  fields <- named "TargetProfileId" value
  stringField "id" fields

optionalString :: ManifestValue -> Either String (Maybe String)
optionalString value = case value of
  MVPositional "Nothing" [] -> Right Nothing
  MVPositional "Just" [MVString text] -> Right (Just text)
  _ -> Left "Expected Nothing or Just(\"...\")."

named :: Name -> ManifestValue -> Either String [(Name, ManifestValue)]
named expected (MVNamed actual fields)
  | actual == expected = Right fields
  | otherwise = Left ("Expected " ++ expected ++ ", got " ++ actual ++ ".")
named expected _ = Left ("Expected named " ++ expected ++ " construction.")

field :: Name -> [(Name, ManifestValue)] -> Either String ManifestValue
field fieldName fields = maybe (Left ("Missing project field: " ++ fieldName)) Right
  (lookup fieldName fields)

stringField :: Name -> [(Name, ManifestValue)] -> Either String String
stringField fieldName fields = field fieldName fields >>= string

stringListField :: Name -> [(Name, ManifestValue)] -> Either String [String]
stringListField fieldName fields = field fieldName fields >>= list >>= mapM string

string :: ManifestValue -> Either String String
string (MVString value) = Right value
string _ = Left "Expected a String in project manifest data."

list :: ManifestValue -> Either String [ManifestValue]
list (MVList values) = Right values
list _ = Left "Expected a list in project manifest data."

nullary :: ManifestValue -> Maybe Name
nullary (MVPositional constructor []) = Just constructor
nullary _ = Nothing

validateConfig :: FilePath -> FilePath -> ProjectConfig
               -> Either ProjectProblem ProjectConfig
validateConfig path root config@ProjectConfig{..} = do
  requireNonEmpty "project name" projectName
  requireUnique "product" (map productName projectProducts)
  requireUnique "dependency" (map dependencyName projectDependencies)
  requireUnique "profile" (map profileName projectProfiles)
  unless (projectDefaultProduct `elem` map productName projectProducts) $
    invalid "default product" ("Unknown product: " ++ projectDefaultProduct)
  unless (projectDefaultProfile `elem` map profileName projectProfiles) $
    invalid "default profile" ("Unknown profile: " ++ projectDefaultProfile)
  mapM_ validateProduct projectProducts
  mapM_ validateDependency projectDependencies
  mapM_ validateProfile projectProfiles
  pure config
  where
    invalid title message = Left $ problem "TLC-PROJECT-0009"
      ("invalid " ++ title) path message
    requireNonEmpty label value = when (null value) (invalid label (label ++ " cannot be empty."))
    requireUnique label values =
      let duplicates = [value | value <- nub values, length (filter (== value) values) > 1]
      in unless (null duplicates) $ invalid (label ++ " names")
          ("Duplicate " ++ label ++ " name(s): " ++ intercalate ", " duplicates)
    validateProduct product = do
      requireNonEmpty "product name" (productName product)
      when (null (productSourceRoots product)) $
        invalid "source roots" ("Product " ++ productName product ++ " has no source roots.")
      mapM_ (validateRelative "source root") (productSourceRoots product)
      let knownDependencies = map dependencyName projectDependencies
          unknown = filter (`notElem` knownDependencies) (productDependencies product)
      unless (null unknown) $ invalid "product dependencies"
        ("Product " ++ productName product ++ " references unknown dependencies: "
          ++ intercalate ", " unknown)
      case (productKind product, productEntry product, productRootModules product) of
        (ProductLibrary, Nothing, roots) | not (null roots) -> pure ()
        (ProductLibrary, _, _) -> invalid "library product"
          ("Library " ++ productName product ++ " must declare rootModules and no entry.")
        (_, Just entry, []) -> validateEntry entry
        _ -> invalid "runnable product"
          ("Product " ++ productName product ++ " must declare one entry and no rootModules.")
    validateDependency dependency = case dependencySource dependency of
      LocalDependency dependencyPath ->
        if isAbsolute dependencyPath
          then invalid "local dependency path"
            ("local dependency path must be relative to " ++ root ++ ".")
          else requireNonEmpty "local dependency path" dependencyPath
      GitPinnedDependency url revision subdirectory -> do
        requireNonEmpty "Git URL" url
        requireNonEmpty "Git revision" revision
        maybe (pure ()) (validateRelative "Git subdirectory") subdirectory
    validateProfile profile = do
      requireNonEmpty "profile name" (profileName profile)
      when (null (profileTargets profile)) $
        invalid "target profiles" ("Profile " ++ profileName profile ++ " has no targets.")
    validateEntry EntryPoint{..} = do
      requireNonEmpty "entry module" entryModuleName
      requireNonEmpty "entry definition" entryDefinition
    validateRelative label relativePath
      | isAbsolute relativePath = invalid label (label ++ " must be relative to " ++ root ++ ".")
      | any (== "..") (pathParts (normalise relativePath)) =
          invalid label (label ++ " cannot escape its project root: " ++ relativePath)
      | otherwise = pure ()
    pathParts value = splitSeparators value
    splitSeparators [] = []
    splitSeparators value =
      let (part, rest) = break (\c -> c == '/' || c == '\\') value
      in part : case rest of
          [] -> []
          (_:remaining) -> splitSeparators remaining

selectProduct :: ProjectConfig -> Maybe String -> Either ProjectProblem Product
selectProduct config requested =
  let selected = maybe (projectDefaultProduct config) id requested
  in maybe (Left $ problem "TLC-PROJECT-0010" "unknown project product" ""
      ("Project " ++ projectName config ++ " has no product named " ++ selected ++ ".")) Right
      (findNamed productName selected (projectProducts config))

selectProfile :: ProjectConfig -> Maybe String -> Either ProjectProblem BuildProfile
selectProfile config requested =
  let selected = maybe (projectDefaultProfile config) id requested
  in maybe (Left $ problem "TLC-PROJECT-0010" "unknown build profile" ""
      ("Project " ++ projectName config ++ " has no profile named " ++ selected ++ ".")) Right
      (findNamed profileName selected (projectProfiles config))

findNamed :: (a -> String) -> String -> [a] -> Maybe a
findNamed selector wanted = go
  where
    go [] = Nothing
    go (value:rest)
      | selector value == wanted = Just value
      | otherwise = go rest

data PackageSelection = PackageSelection
  { packageManifest :: ProjectManifest
  , packageProduct :: Product
  , packageSource :: Maybe DependencySource
  , packageRevision :: Maybe String
  }

data AcquiredProjectSource = AcquiredProjectSource
  { acquiredSourcePath :: FilePath
  , acquiredSourceOwner :: String
  , acquiredSourceExpectedModule :: String
  , acquiredSourceSnapshot :: DocumentSnapshot
  , acquiredSourceOwnership :: SourceOwnership
  }

data AcquiredProjectInputs = AcquiredProjectInputs
  { acquiredRootManifest :: ProjectManifest
  , acquiredProduct :: Product
  , acquiredProfile :: BuildProfile
  , acquiredPackages :: Map.HashMap String PackageSelection
  , acquiredDirectAccess :: Map.HashMap String [String]
  , acquiredRootName :: String
  , acquiredRoots :: [String]
  , acquiredSources :: [AcquiredProjectSource]
  , acquiredDependencies :: [ResolvedDependency]
  , acquiredManifestDigest :: String
  , acquiredLockSnapshot :: Maybe DocumentSnapshot
  , acquiredSourceRoots :: [FilePath]
  , acquiredOutputPath :: FilePath
  , acquiredRequest :: CompilationRequest
  , acquiredInputPlan :: ProjectInputPlan
  }

data PublishedProjectInputs = PublishedProjectInputs
  { publishedProjectAcquisition :: AcquiredProjectInputs
  , publishedProjectCompilationInputs :: PublishedCompilationInputs
  }

type ProjectIO a = ExceptT ProjectProblem IO a

-- | Acquire every mutable project input without parsing project modules.
acquireProjectInputs :: SourceSession -> CurrentFlags -> FilePath -> ProjectManifest -> Product
                     -> BuildProfile -> CompilationRequest -> Bool
                     -> IO (Either ProjectProblem AcquiredProjectInputs)
acquireProjectInputs session flags tulamRoot rootManifest selectedProduct selectedProfile normalizedRequest offline =
  runExceptT $ do
    let rootName = projectName (projectConfig rootManifest)
        rootPackage = PackageSelection rootManifest selectedProduct Nothing Nothing
        initialPackages = Map.singleton rootName rootPackage
        initialAccess = Map.singleton rootName (productDependencies selectedProduct)
    (packages, directAccess) <- collectDependencies session flags tulamRoot rootManifest offline
      [rootName] initialPackages initialAccess rootManifest selectedProduct
    roots <- productRoots selectedProduct
    unless (requestRoots normalizedRequest == map ModuleRoot roots) $
      throwE $ problem "TLC-SOURCE-0011" "project request roots were not normalized"
        (manifestPath rootManifest)
        "The immutable compilation request does not match the selected product roots."
    unless (operationalOffline (requestOperational normalizedRequest) == offline) $
      throwE $ problem "TLC-SOURCE-0011" "project operational policy was not normalized"
        (manifestPath rootManifest)
        "The immutable compilation request does not match the selected offline policy."
    let workspace = WorkspaceId ("project:" ++ rootName)
    acquired <- fmap concat $ forM (sortOn fst (Map.toList packages)) $ \(owner, package) ->
      acquirePackage session workspace owner package
    lockSnapshot <- acquireExistingLockSnapshot session workspace rootManifest
    let manifestDigest = unContentHash
          (snapshotContentHash (manifestSnapshot rootManifest))
        manifestDigests =
          [ (PackageId owner, snapshotContentHash (manifestSnapshot packageManifest))
          | (owner, PackageSelection{..}) <- sortOn fst (Map.toList packages)
          ]
        inputPlan = ProjectInputPlan
          { plannedDocuments = map acquiredPlannedDocument acquired
          , plannedManifestHashes = manifestDigests
          , plannedLockHash = snapshotContentHash <$> lockSnapshot
          }
    resolvedDependencies <- forM
      [ (owner, package)
      | (owner, package) <- sortOn fst (Map.toList packages)
      , owner /= rootName
      ] $ \(owner, PackageSelection{..}) -> do
        let acquiredSources = Map.insert
              (normalise (manifestPath packageManifest))
              (snapshotBytes (manifestSnapshot packageManifest))
              (Map.fromList
                [ (normalise (acquiredSourcePath source)
                  , snapshotBytes (acquiredSourceSnapshot source))
                | source <- acquired
                , acquiredSourceOwner source == owner
                ])
        digestResult <- liftIO $ hashProjectTreeWithSnapshots session
          (projectRoot packageManifest) acquiredSources
        digest <- either throwE pure digestResult
        pure ResolvedDependency
          { resolvedDependencyName = owner
          , resolvedDependencyRoot = projectRoot packageManifest
          , resolvedDependencySource = fromMaybe (LocalDependency ".") packageSource
          , resolvedDependencyRevision = packageRevision
          , resolvedDependencyHash = digest
          }
    let sourceRoots = nub
          [ normalise (projectRoot selectedManifest </> sourceRoot)
          | PackageSelection selectedManifest selectedProduct' _ _ <- Map.elems packages
          , sourceRoot <- productSourceRoots selectedProduct'
          ]
        output = projectRoot rootManifest </> ".tulam" </> "build"
          </> profileName selectedProfile </> productName selectedProduct
          </> productName selectedProduct
    pure AcquiredProjectInputs
      { acquiredRootManifest = rootManifest
      , acquiredProduct = selectedProduct
      , acquiredProfile = selectedProfile
      , acquiredPackages = packages
      , acquiredDirectAccess = directAccess
      , acquiredRootName = rootName
      , acquiredRoots = roots
      , acquiredSources = acquired
      , acquiredDependencies = resolvedDependencies
      , acquiredManifestDigest = manifestDigest
      , acquiredLockSnapshot = lockSnapshot
      , acquiredSourceRoots = sourceRoots
      , acquiredOutputPath = output
      , acquiredRequest = normalizedRequest
      , acquiredInputPlan = inputPlan
      }

publishProjectInputs
  :: AcquiredProjectInputs
  -> Either ProjectProblem PublishedProjectInputs
publishProjectInputs acquired =
  case publishCompilationInputs
      (acquiredRequest acquired)
      (acquiredInputPlan acquired)
      (map acquiredSourceSnapshot (acquiredSources acquired))
      [] of
    Left violations ->
      let code = case violations of
            first:_ -> inputViolationCode (inputViolationKind first)
            [] -> "TLC-SOURCE-0011"
      in Left $ problem code "project input publication failed"
          (manifestPath (acquiredRootManifest acquired))
          (intercalate "; " (map inputViolationMessage violations))
    Right published -> Right PublishedProjectInputs
      { publishedProjectAcquisition = acquired
      , publishedProjectCompilationInputs = published
      }

verifyProjectInputs
  :: PublishedProjectInputs
  -> Either ProjectProblem PublishedProjectInputs
verifyProjectInputs published
  | publishedRequest immutable /= acquiredRequest acquired = Left failure
  | otherwise = case publishCompilationInputs
      (acquiredRequest acquired)
      (acquiredInputPlan acquired)
      (map acquiredSourceSnapshot (acquiredSources acquired))
      [] of
      Right expected | expected == immutable -> Right published
      _ -> Left failure
  where
    acquired = publishedProjectAcquisition published
    immutable = publishedProjectCompilationInputs published
    failure = problem "TLC-SOURCE-0011" "published project input verification failed"
      (manifestPath (acquiredRootManifest acquired))
      "The immutable source world no longer matches the exact acquired documents."

-- | Compatibility graph/index bridge. It consumes only published snapshots;
-- the future lossless syntax and module-index stages replace its Surface AST.
buildProjectPlanFromPublished
  :: FilePath
  -> PublishedProjectInputs
  -> IO (Either ProjectProblem ProjectBuildPlan)
buildProjectPlanFromPublished tulamRoot published = runExceptT $ do
    let acquired = publishedProjectAcquisition published
        rootManifest = acquiredRootManifest acquired
        selectedProduct = acquiredProduct acquired
        roots = acquiredRoots acquired
    scanned <- mapM indexProjectSource (acquiredSources acquired)
    modulesByName <- validateUniqueModules (manifestPath rootManifest) scanned
    validateImports tulamRoot rootManifest (acquiredDirectAccess acquired) modulesByName
    case detectCycles (projectGraph modulesByName) of
      Just cycle -> throwE $ problem "TLC-PROJECT-0018" "cyclic source module graph"
        (manifestPath rootManifest) (intercalate " -> " cycle)
      Nothing -> pure ()
    forM_ roots $ \rootModule -> unless (Map.member rootModule modulesByName) $
      throwE $ problem "TLC-PROJECT-0019" "product root module not found"
        (manifestPath rootManifest)
        ("Product " ++ productName selectedProduct ++ " names missing module " ++ rootModule ++ ".")
    ordered <- either throwE pure
      (reachableModules (manifestPath rootManifest) modulesByName roots)
    validateEntry selectedProduct modulesByName
    pure ProjectBuildPlan
      { planManifest = rootManifest
      , planProduct = selectedProduct
      , planProfile = acquiredProfile acquired
      , planModules = ordered
      , planSourceRoots = acquiredSourceRoots acquired
      , planDependencies = acquiredDependencies acquired
      , planEntryPoint = productEntry selectedProduct
      , planManifestHash = acquiredManifestDigest acquired
      , planLockSnapshot = acquiredLockSnapshot acquired
      , planOutputPath = acquiredOutputPath acquired
      , planCompilationInputs = publishedProjectCompilationInputs published
      }

-- | Compatibility convenience for non-driver callers. The production driver
-- invokes each component through its registered compiler pass.
resolveProjectBuild :: SourceSession -> CurrentFlags -> FilePath -> ProjectManifest -> Product
                    -> BuildProfile -> Bool
                    -> IO (Either ProjectProblem ProjectBuildPlan)
resolveProjectBuild session flags tulamRoot rootManifest product profile offline = do
  let request = compatibilityProjectRequest product profile offline
  acquired <- acquireProjectInputs session flags tulamRoot rootManifest product profile request offline
  case acquired >>= publishProjectInputs >>= verifyProjectInputs of
    Left issue -> pure (Left issue)
    Right published -> buildProjectPlanFromPublished tulamRoot published

compatibilityProjectRequest :: Product -> BuildProfile -> Bool -> CompilationRequest
compatibilityProjectRequest product profile offline = defaultCompilationRequest
  { requestOperation = BuildOperation
  , requestRoots = either (const []) id (projectRootRequests product)
  , requestArtifact = ArtifactOptions
      { artifactOptimization = case profileOptimization profile of
          ProjectO0 -> OptimizeLevel0
          ProjectO1 -> OptimizeLevel1
          ProjectO2 -> OptimizeLevel2
          ProjectO3 -> OptimizeLevel3
      , artifactDebugInfo = case profileDebugInfo profile of
          DebugNone -> ArtifactDebugNone
          DebugLineTables -> ArtifactDebugLineTables
          DebugFull -> ArtifactDebugFull
      , artifactMemoryProfile = "balanced"
      , artifactFPContract = case profileFPContract profile of
          ProjectFPContractOff -> "off"
          ProjectFPContractFast -> "fast"
      }
  , requestTargets = [TargetRequest target [] | target <- profileTargets profile]
  , requestOperational = (requestOperational defaultCompilationRequest)
      { operationalOffline = offline }
  }

collectDependencies :: SourceSession -> CurrentFlags -> FilePath -> ProjectManifest -> Bool -> [String]
                    -> Map.HashMap String PackageSelection
                    -> Map.HashMap String [String]
                    -> ProjectManifest -> Product
                    -> ProjectIO (Map.HashMap String PackageSelection, Map.HashMap String [String])
collectDependencies session flags tulamRoot storeOwner offline stack packages access ownerManifest ownerProduct =
  foldM collectOne (packages, access) (productDependencies ownerProduct)
  where
    ownerName = projectName (projectConfig ownerManifest)
    collectOne (known, permissions) dependencyName' = do
      dependency <- maybe (throwE $ problem "TLC-PROJECT-0009" "unknown product dependency"
          (manifestPath ownerManifest)
          ("Product " ++ productName ownerProduct ++ " references " ++ dependencyName' ++ ".")) pure
        (findNamed dependencyName dependencyName'
          (projectDependencies (projectConfig ownerManifest)))
      when (dependencyName' `elem` stack) $
        throwE $ problem "TLC-PROJECT-0018" "cyclic project dependency graph"
          (manifestPath ownerManifest)
          (intercalate " -> " (reverse (dependencyName' : stack)))
      (dependencyRoot, revision) <- materializeDependency storeOwner ownerManifest offline dependency
      manifestFile <- liftIO $ canonicalizePath (dependencyRoot </> projectFileName)
      loaded <- liftIO $ loadProjectManifest session flags tulamRoot manifestFile
      dependencyManifest <- either throwE pure loaded
      let actualName = projectName (projectConfig dependencyManifest)
      unless (actualName == dependencyName') $
        throwE $ problem "TLC-PROJECT-0011" "dependency project name mismatch" manifestFile
          ("Dependency " ++ dependencyName' ++ " resolves to project " ++ actualName ++ ".")
      library <- either throwE pure (selectDependencyLibrary dependencyManifest)
      let permissions' = Map.insertWith (++) ownerName [dependencyName'] permissions
      case Map.lookup dependencyName' known of
        Just existing -> do
          unless (projectRoot (packageManifest existing) == projectRoot dependencyManifest) $
            throwE $ problem "TLC-PROJECT-0011" "conflicting dependency roots" manifestFile
              ("Dependency " ++ dependencyName' ++ " resolved to more than one source root.")
          pure (known, permissions')
        Nothing -> do
          let selection = PackageSelection dependencyManifest library
                (Just (dependencySource dependency)) revision
              known' = Map.insert dependencyName' selection known
              permissions'' = Map.insert dependencyName' (productDependencies library) permissions'
          collectDependencies session flags tulamRoot storeOwner offline
            (dependencyName' : stack) known' permissions'' dependencyManifest library

selectDependencyLibrary :: ProjectManifest -> Either ProjectProblem Product
selectDependencyLibrary manifest =
  let config = projectConfig manifest
      libraries = filter ((== ProductLibrary) . productKind) (projectProducts config)
      defaultSelection = findNamed productName (projectDefaultProduct config) libraries
  in case defaultSelection of
      Just library -> Right library
      Nothing -> case libraries of
        [library] -> Right library
        [] -> Left $ problem "TLC-PROJECT-0011" "dependency exports no library product"
          (manifestPath manifest) "A project dependency must expose a Library product."
        _ -> Left $ problem "TLC-PROJECT-0011" "ambiguous dependency library product"
          (manifestPath manifest)
          "A dependency with multiple Library products must select one as defaultProduct."

materializeDependency :: ProjectManifest -> ProjectManifest -> Bool -> Dependency
                      -> ProjectIO (FilePath, Maybe String)
materializeDependency storeOwner ownerManifest offline Dependency{..} =
  case dependencySource of
    LocalDependency relativePath -> do
      let candidate = projectRoot ownerManifest </> relativePath
      exists <- liftIO $ doesDirectoryExist candidate
      unless exists $ throwE $ problem "TLC-PROJECT-0011" "local dependency directory not found"
        candidate ("Dependency " ++ dependencyName ++ " points to a missing directory.")
      root <- liftIO $ canonicalizePath candidate
      manifestExists <- liftIO $ doesFileExist (root </> projectFileName)
      unless manifestExists $ throwE $ problem "TLC-PROJECT-0011" "local dependency manifest not found"
        root ("Dependency directory has no " ++ projectFileName ++ ".")
      pure (root, Nothing)
    GitPinnedDependency url revision subdirectory -> do
      unless (isExactGitRevision revision) $
        throwE $ problem "TLC-PROJECT-0012" "Git dependency is not pinned to a full commit"
          (manifestPath ownerManifest)
          ("Dependency " ++ dependencyName ++ " uses revision " ++ revision
            ++ "; use the complete 40- or 64-hex-digit commit ID.")
      let checkout = projectRoot storeOwner </> ".tulam" </> "dependencies"
            </> sanitizeDependencyName dependencyName
      checkoutExists <- liftIO $ doesDirectoryExist (checkout </> ".git")
      unless checkoutExists $ do
        when offline $ throwE $ problem "TLC-PROJECT-0011"
          "pinned dependency is unavailable offline" checkout
          ("Dependency " ++ dependencyName ++ " has not been acquired yet.")
        liftIO $ createDirectoryIfMissing True (takeDirectory checkout)
        runGit (projectRoot ownerManifest) ["clone", "--no-checkout", resolveGitURL ownerManifest url, checkout]
      unless offline $
        runGit checkout ["fetch", "--force", "origin", revision]
      runGit checkout ["checkout", "--detach", revision]
      (_, actualOut, _) <- runGitResult checkout ["rev-parse", "HEAD"]
      let actual = trim actualOut
      unless (map toLower actual == map toLower revision) $
        throwE $ problem "TLC-PROJECT-0012" "Git checkout did not match pinned commit" checkout
          ("Expected " ++ revision ++ ", resolved " ++ actual ++ ".")
      selected <- case subdirectory of
        Nothing -> pure checkout
        Just relativePath -> do
          selectedPath <- liftIO $ canonicalizePath (checkout </> relativePath)
          unless (isWithin checkout selectedPath) $
            throwE $ problem "TLC-PROJECT-0011" "Git dependency subdirectory escapes checkout"
              selectedPath relativePath
          pure selectedPath
      manifestExists <- liftIO $ doesFileExist (selected </> projectFileName)
      unless manifestExists $ throwE $ problem "TLC-PROJECT-0011"
        "Git dependency manifest not found" selected
        ("Pinned source has no " ++ projectFileName ++ ".")
      pure (selected, Just actual)

runGit :: FilePath -> [String] -> ProjectIO ()
runGit cwd arguments = do
  _ <- runGitResult cwd arguments
  pure ()

runGitResult :: FilePath -> [String] -> ProjectIO (ExitCode, String, String)
runGitResult cwd arguments = do
  attempted <- liftIO (try (readProcessWithExitCode "git" ("-C" : cwd : arguments) "")
    :: IO (Either IOException (ExitCode, String, String)))
  case attempted of
    Left failure -> throwE $ problem "TLC-PROJECT-0011" "could not execute Git" cwd (show failure)
    Right result@(ExitSuccess, _, _) -> pure result
    Right (ExitFailure status, out, err) -> throwE $ problem "TLC-PROJECT-0011"
      "Git dependency command failed" cwd
      ("git " ++ unwords arguments ++ " exited " ++ show status ++ ": " ++ trim (err ++ out))

resolveGitURL :: ProjectManifest -> String -> String
resolveGitURL owner url
  | isAbsolute url = url
  | "://" `contains` url || "git@" `prefix` url = url
  | otherwise = projectRoot owner </> url
  where
    contains needle value = any (needle `prefix`) (tails value)
    tails [] = [[]]
    tails value@(_:rest) = value : tails rest
    prefix expected value = take (length expected) value == expected

isExactGitRevision :: String -> Bool
isExactGitRevision revision = length revision `elem` [40, 64] && all isHexDigit revision

sanitizeDependencyName :: String -> String
sanitizeDependencyName = map (\character -> if isAlphaNum character || character `elem` ("-_." :: String)
  then character else '_')

acquirePackage
  :: SourceSession
  -> WorkspaceId
  -> String
  -> PackageSelection
  -> ProjectIO [AcquiredProjectSource]
acquirePackage session workspace owner PackageSelection{..} = fmap concat $ forM
  (productSourceRoots packageProduct) $ \relativeRoot -> do
    let candidate = projectRoot packageManifest </> relativeRoot
    exists <- liftIO $ doesDirectoryExist candidate
    unless exists $ throwE $ problem "TLC-PROJECT-0014" "source root not found" candidate
      ("Product " ++ productName packageProduct ++ " declares missing source root "
        ++ relativeRoot ++ ".")
    sourceRoot <- liftIO $ canonicalizePath candidate
    unless (isWithin (projectRoot packageManifest) sourceRoot) $
      throwE $ problem "TLC-PROJECT-0014" "source root escapes project" sourceRoot relativeRoot
    discovered <- liftIO $ discoverContainedTulamFiles (projectRoot packageManifest) sourceRoot
    files <- either throwE pure discovered
    let role = case packageSource of
          Nothing -> RoleProjectModule
          Just _ -> RoleDependencyModule
    forM files (acquireProjectSource session workspace role owner relativeRoot sourceRoot)

acquireExistingLockSnapshot
  :: SourceSession
  -> WorkspaceId
  -> ProjectManifest
  -> ProjectIO (Maybe DocumentSnapshot)
acquireExistingLockSnapshot session workspace manifest = do
  let lockPath = projectRoot manifest </> "tulam.lock"
  exists <- liftIO $ doesFileExist lockPath
  if not exists
    then pure Nothing
    else do
      let ident = DocumentId workspace "project-lock"
          ownership = SourceOwnership
            (PackageId (projectName (projectConfig manifest)))
            (SourceRootId "project-root") "tulam.lock" Nothing
      acquired <- liftIO $ acquireSessionDiskSnapshot session ident
        RoleProjectLock ownership lockPath
      case acquired of
        Left issue -> throwE $ problem "TLC-SOURCE-0011"
          "could not acquire project lockfile" lockPath
          (sourceAcquisitionMessage issue)
        Right document -> pure (Just document)

acquireProjectSource
  :: SourceSession
  -> WorkspaceId
  -> DocumentRole
  -> String
  -> FilePath
  -> FilePath
  -> FilePath
  -> ProjectIO AcquiredProjectSource
acquireProjectSource session workspace role owner logicalRoot sourceRoot sourcePath = do
  let expectedName = intercalate "."
        (splitDirectories (dropExtension (makeRelative sourceRoot sourcePath)))
      relativePath = makeRelative sourceRoot sourcePath
      sourceOwnership = SourceOwnership (PackageId owner) (SourceRootId logicalRoot)
        relativePath (Just expectedName)
      documentId = DocumentId workspace
        (intercalate ":" [owner, normalise logicalRoot, normalise relativePath])
  acquired <- liftIO $ acquireSessionDiskSnapshot session documentId role sourceOwnership sourcePath
  document <- case acquired of
    Left issue -> throwE $ problem "TLC-SOURCE-0011" "could not acquire project source"
      sourcePath (sourceAcquisitionMessage issue)
    Right snapshot -> pure snapshot
  pure AcquiredProjectSource
    { acquiredSourcePath = sourcePath
    , acquiredSourceOwner = owner
    , acquiredSourceExpectedModule = expectedName
    , acquiredSourceSnapshot = document
    , acquiredSourceOwnership = sourceOwnership
    }

indexProjectSource :: AcquiredProjectSource -> ProjectIO ProjectModule
indexProjectSource AcquiredProjectSource{..} = do
  let sourcePath = acquiredSourcePath
      document = acquiredSourceSnapshot
  parsed <- liftIO $ runParseSnapshot document
  declarations <- case parsed of
    Left (SnapshotDecodeFailure decodeProblem) -> throwE $ problem "TLC-SOURCE-0013"
      "project source module is not valid UTF-8" sourcePath (show decodeProblem)
    Left (SnapshotGrammarFailure parseFailure) -> throwE $ problem "TLC-PROJECT-0003"
      "could not parse project source module" sourcePath parseFailure
    Right expressions -> pure expressions
  moduleName <- maybe (throwE $ problem "TLC-PROJECT-0015" "source module has no module declaration"
      sourcePath "Every project source file must declare its canonical module name.") pure
    (extractModuleKey declarations)
  unless (moduleName == acquiredSourceExpectedModule) $
    throwE $ problem "TLC-PROJECT-0015" "module name does not match source path" sourcePath
      ("Declared " ++ moduleName ++ ", but source-root-relative path requires "
        ++ acquiredSourceExpectedModule ++ ".")
  let imports = nub [modPathToKey path | (path, _, _) <- extractImports declarations]
  pure $ ProjectModule moduleName sourcePath acquiredSourceOwner imports declarations
    document acquiredSourceOwnership

acquiredPlannedDocument :: AcquiredProjectSource -> PlannedDocument
acquiredPlannedDocument source =
  let document = acquiredSourceSnapshot source
  in PlannedDocument
      (snapshotDocumentId document)
      (snapshotRevision document)
      (snapshotLocator document)
      (snapshotRole document)
      (acquiredSourceOwnership source)

validateUniqueModules :: FilePath -> [ProjectModule]
                      -> ProjectIO (Map.HashMap String ProjectModule)
validateUniqueModules manifest modules = foldM insertModule Map.empty modules
  where
    insertModule known sourceModule = case Map.lookup (projectModuleName sourceModule) known of
      Nothing -> pure (Map.insert (projectModuleName sourceModule) sourceModule known)
      Just existing -> throwE $ problem "TLC-PROJECT-0016" "duplicate canonical module name"
        (projectModulePath sourceModule)
        (projectModuleName sourceModule ++ " is also declared by "
          ++ projectModulePath existing ++ "; project manifest: " ++ manifest)

validateImports :: FilePath -> ProjectManifest -> Map.HashMap String [String]
                -> Map.HashMap String ProjectModule -> ProjectIO ()
validateImports tulamRoot rootManifest directAccess modules = do
  forM_ (Map.elems modules) $ \sourceModule -> do
    let standardPath = tulamRoot </> "lib"
          </> joinPath (splitModuleName (projectModuleName sourceModule)) ++ ".tl"
    shadowsStandard <- liftIO $ doesFileExist standardPath
    when shadowsStandard $ throwE $ problem "TLC-PROJECT-0016"
      "project module shadows a standard-library module" (projectModulePath sourceModule)
      (projectModuleName sourceModule ++ " is already provided by " ++ standardPath ++ ".")
  forM_ (Map.elems modules) $ \sourceModule ->
    forM_ (projectModuleImports sourceModule) $ \imported ->
      case Map.lookup imported modules of
        Just targetModule -> do
          let owner = projectModuleOwner sourceModule
              targetOwner = projectModuleOwner targetModule
              allowed = owner == targetOwner
                || targetOwner `elem` fromMaybe [] (Map.lookup owner directAccess)
          unless allowed $ throwE $ problem "TLC-PROJECT-0017"
            "import crosses an undeclared transitive dependency" (projectModulePath sourceModule)
            (owner ++ " must declare a direct dependency on " ++ targetOwner
              ++ " before importing " ++ imported ++ ".")
        Nothing -> do
          let standardPath = tulamRoot </> "lib" </> joinPath (splitModuleName imported) ++ ".tl"
          standard <- liftIO $ doesFileExist standardPath
          unless standard $ throwE $ problem "TLC-PROJECT-0017" "imported module not found"
            (projectModulePath sourceModule)
            ("No project, direct-dependency, or standard-library module named " ++ imported
              ++ " is available from " ++ manifestPath rootManifest ++ ".")

projectGraph :: Map.HashMap String ProjectModule -> Map.HashMap String [String]
projectGraph modules = Map.map (filter (`Map.member` modules) . projectModuleImports) modules

projectRootRequests :: Product -> Either ProjectProblem [RootRequest]
projectRootRequests product = case (productKind product, productEntry product) of
  (ProductLibrary, _) -> Right (map ModuleRoot (productRootModules product))
  (_, Just entry) -> Right [ModuleRoot (entryModuleName entry)]
  _ -> Left $ problem "TLC-PROJECT-0019" "product has no entry module" ""
    (productName product)

productRoots :: Product -> ProjectIO [String]
productRoots product = do
  roots <- either throwE pure (projectRootRequests product)
  pure [moduleName | ModuleRoot moduleName <- roots]

reachableModules :: FilePath -> Map.HashMap String ProjectModule -> [String]
                 -> Either ProjectProblem [ProjectModule]
reachableModules manifest modules roots = fmap snd (foldM visit (Set.empty, []) roots)
  where
    visit (seen, ordered) moduleName
      | Set.member moduleName seen = Right (seen, ordered)
      | otherwise = case Map.lookup moduleName modules of
          Nothing -> Left $ problem "TLC-PROJECT-0017" "module graph is incomplete" manifest moduleName
          Just sourceModule -> do
            let localImports = filter (`Map.member` modules) (projectModuleImports sourceModule)
            (seen', ordered') <- foldM visit (Set.insert moduleName seen, ordered) localImports
            Right (seen', ordered' ++ [sourceModule])

validateEntry :: Product -> Map.HashMap String ProjectModule -> ProjectIO ()
validateEntry product modules = case productEntry product of
  Nothing -> pure ()
  Just EntryPoint{..} -> case Map.lookup entryModuleName modules of
    Nothing -> throwE $ problem "TLC-PROJECT-0019" "entry module not found" "" entryModuleName
    Just sourceModule -> unless (entryDefinition `elem` publicDeclarationNames
        (projectModuleDeclarations sourceModule)) $
      throwE $ problem "TLC-PROJECT-0019" "entry definition not found"
        (projectModulePath sourceModule)
        ("Module " ++ entryModuleName ++ " does not publicly declare " ++ entryDefinition ++ ".")

publicDeclarationNames :: [Expr] -> [String]
publicDeclarationNames = concatMap declarationNames
  where
    declarationNames (Function lambda) = [lamName lambda]
    declarationNames (Action lambda) = [lamName lambda]
    declarationNames (Value variable _) = [name variable]
    declarationNames _ = []

discoverContainedTulamFiles
  :: FilePath
  -> FilePath
  -> IO (Either ProjectProblem [FilePath])
discoverContainedTulamFiles projectDirectory sourceDirectory =
  discoverContainedFiles projectDirectory sourceDirectory $ \path ->
    ".tl" `isExtensionOf` path && takeFileName path /= projectFileName

discoverContainedFiles
  :: FilePath
  -> FilePath
  -> (FilePath -> Bool)
  -> IO (Either ProjectProblem [FilePath])
discoverContainedFiles projectDirectory sourceDirectory includeFile = runExceptT $ do
  projectRoot' <- canonicalizeChecked projectDirectory
  sourceRoot' <- canonicalizeChecked sourceDirectory
  ensureContained projectRoot' sourceRoot' sourceDirectory
  (_, files) <- walk projectRoot' sourceRoot' Set.empty sourceRoot'
  pure (sort (nub files))
  where
    walk projectRoot' sourceRoot' visited directory
      | Set.member directory visited = pure (visited, [])
      | otherwise = do
          entriesResult <- liftIO
            (try (sort <$> listDirectory directory) :: IO (Either IOException [FilePath]))
          entries <- either
            (throwE . ioProblem "could not inspect source root" directory)
            pure entriesResult
          foldM (visit projectRoot' sourceRoot' directory)
            (Set.insert directory visited, []) entries

    visit projectRoot' sourceRoot' directory (visited, files) entry = do
      let path = directory </> entry
      canonical <- canonicalizeChecked path
      ensureContained projectRoot' canonical path
      ensureContained sourceRoot' canonical path
      directory <- liftIO (doesDirectoryExist canonical)
      if directory
        then if ignoredDirectory entry
          then pure (visited, files)
          else do
            (visited', nested) <- walk projectRoot' sourceRoot' visited canonical
            pure (visited', files ++ nested)
        else pure (visited, files ++ [canonical | includeFile canonical])

    canonicalizeChecked path = do
      result <- liftIO (try (canonicalizePath path) :: IO (Either IOException FilePath))
      either (throwE . ioProblem "could not canonicalize source path" path) pure result

    ensureContained root candidate requested = unless (isWithin root candidate) $
      throwE $ problem "TLC-PROJECT-0014" "source path escapes declared root"
        requested ("Canonical target " ++ candidate ++ " is outside " ++ root ++ ".")

    ioProblem title path exception = problem "TLC-PROJECT-0014" title path (show exception)
    ignoredDirectory name' = name' `elem` [".git", ".tulam", ".tulam-cache"]

splitModuleName :: String -> [String]
splitModuleName [] = []
splitModuleName value =
  let (part, rest) = break (== '.') value
  in part : case rest of
      [] -> []
      (_:remaining) -> splitModuleName remaining

isWithin :: FilePath -> FilePath -> Bool
isWithin root candidate =
  let relative = makeRelative (normalise root) (normalise candidate)
  in not (isAbsolute relative) && case splitDirectories relative of
      "..":_ -> False
      _ -> True

hashProjectTreeWithSnapshots :: SourceSession -> FilePath
                             -> Map.HashMap FilePath ByteString.ByteString
                             -> IO (Either ProjectProblem String)
hashProjectTreeWithSnapshots session root acquired = do
  discovered <- discoverContainedFiles root root ((/= "tulam.lock") . takeFileName)
  case discovered of
    Left issue -> pure (Left issue)
    Right files -> runExceptT $ do
      chunks <- forM files $ \path -> do
        contents <- case Map.lookup (normalise path) acquired of
          Just bytes -> pure bytes
          Nothing -> do
            snapshotResult <- liftIO $ acquireProjectSnapshot session
              ("dependency-tree:" ++ makeRelative root path)
              RoleDependencyModule path
            snapshot <- either throwE pure snapshotResult
            pure (snapshotBytes snapshot)
        let relative = makeRelative root path
        pure (ByteString8.pack relative <> ByteString.singleton 0
          <> contents <> ByteString.singleton 0)
      pure (digestHex (ByteString.concat chunks))

acquireProjectSnapshot
  :: SourceSession
  -> String
  -> DocumentRole
  -> FilePath
  -> IO (Either ProjectProblem DocumentSnapshot)
acquireProjectSnapshot session logicalName role path = do
  let ident = DocumentId (WorkspaceId "project") logicalName
      ownership = SourceOwnership (PackageId "project") (SourceRootId "project")
        logicalName Nothing
  result <- acquireSessionDiskSnapshot session ident role ownership path
  pure $ case result of
    Left issue -> Left $ problem "TLC-SOURCE-0011" "could not acquire project input"
      path (sourceAcquisitionMessage issue)
    Right document -> Right document

digestHex :: ByteString.ByteString -> String
digestHex bytes = show (hash bytes :: Digest SHA256)

updateProjectLock :: Bool -> ProjectBuildPlan -> IO (Either ProjectProblem FilePath)
updateProjectLock locked ProjectBuildPlan{..} = do
  let root = projectRoot planManifest
      lockPath = root </> "tulam.lock"
      desired = ProjectLock
        { lockVersion = 1
        , lockProject = projectName (projectConfig planManifest)
        , lockManifestHash = planManifestHash
        , lockDependencies = sortOn lockDependencyName (map lockEntry planDependencies)
        }
      observed = maybe (Left "lockfile is missing")
        (eitherDecodeStrict' . snapshotBytes) planLockSnapshot
  case (locked, observed) of
    (True, Right current) | current == desired -> pure (Right lockPath)
    (True, Right _) -> pure $ Left $ problem "TLC-PROJECT-0013" "project lockfile is stale"
      lockPath "Run without --locked to regenerate tulam.lock from the exact resolved graph."
    (True, Left parseFailure) -> pure $ Left $ problem "TLC-PROJECT-0013"
      "project lockfile is unavailable" lockPath parseFailure
    (False, Right current) | current == desired -> pure (Right lockPath)
    (False, _) -> do
      createDirectoryIfMissing True root
      let temporary = lockPath ++ ".tmp"
      encodeFile temporary desired
      renamed <- try (renameFile temporary lockPath) :: IO (Either IOException ())
      case renamed of
        Left failure -> pure $ Left $ problem "TLC-PROJECT-0013"
          "could not write project lockfile" lockPath (show failure)
        Right () -> pure (Right lockPath)
  where
    lockEntry ResolvedDependency{..} = ProjectLockDependency
      { lockDependencyName = resolvedDependencyName
      , lockDependencySource = dependencySourceLabel resolvedDependencySource
      , lockDependencyRevision = resolvedDependencyRevision
      , lockDependencyHash = resolvedDependencyHash
      }

dependencySourceLabel :: DependencySource -> String
dependencySourceLabel (LocalDependency path) = "local:" ++ normalise path
dependencySourceLabel (GitPinnedDependency url _ subdirectory) =
  "git:" ++ url ++ maybe "" ("#" ++) subdirectory

trim :: String -> String
trim = reverse . dropWhile (`elem` (" \t\r\n" :: String))
  . reverse . dropWhile (`elem` (" \t\r\n" :: String))
