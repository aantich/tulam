{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Compiler.Input
  ( CompilationOperation(..)
  , ArtifactOptimization(..)
  , ArtifactDebugInfo(..)
  , FrontendOptions(..)
  , ArtifactOptions(..)
  , FeedbackOptions(..)
  , OperationalOptions(..)
  , TargetRequest(..)
  , RootRequest(..)
  , CompilationRequest(..)
  , defaultCompilationRequest
  , semanticRequestFingerprint
  , artifactRequestFingerprint
  , PackageId(..)
  , SourceRootId(..)
  , SourceOwnership(..)
  , PlannedDocument(..)
  , ProjectInputPlan(..)
  , InterfaceId(..)
  , InterfaceInput
  , mkInterfaceInput
  , interfaceId
  , interfaceContentHash
  , SourceRead(..)
  , SourceAcquisitionProblem(..)
  , SourceProvider(..)
  , InputViolationKind(..)
  , InputViolation(..)
  , inputViolationCode
  , SourceWorld
  , sourceWorldFingerprint
  , lookupSnapshot
  , PublishedCompilationInputs
  , publishedRequest
  , publishedSourceWorld
  , publishedInterfaces
  , compilationInputsFingerprint
  , publishCompilationInputs
  , acquireCompilationInputs
  ) where

import Compiler.Source.Snapshot

import Crypto.Hash (Digest, SHA256, hash)
import Data.ByteArray.Encoding (Base(Base16), convertToBase)
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as ByteString8
import Data.Function (on)
import Data.List (group, groupBy, intercalate, sort, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

data CompilationOperation
  = CheckOperation
  | BuildOperation
  | RunOperation
  | TestOperation
  | ReplOperation
  | QueryOperation
  deriving (Show, Eq, Ord, Enum, Bounded)

data ArtifactOptimization
  = OptimizeLevel0
  | OptimizeLevel1
  | OptimizeLevel2
  | OptimizeLevel3
  deriving (Show, Eq, Ord, Enum, Bounded)

data ArtifactDebugInfo
  = ArtifactDebugNone
  | ArtifactDebugLineTables
  | ArtifactDebugFull
  deriving (Show, Eq, Ord, Enum, Bounded)

data FrontendOptions = FrontendOptions
  { frontendStrict :: !Bool
  } deriving (Show, Eq, Ord)

data ArtifactOptions = ArtifactOptions
  { artifactOptimization :: ArtifactOptimization
  , artifactDebugInfo :: ArtifactDebugInfo
  , artifactMemoryProfile :: String
  , artifactFPContract :: String
  } deriving (Show, Eq, Ord)

data FeedbackOptions = FeedbackOptions
  { feedbackColor :: !Bool
  , feedbackDetail :: String
  , feedbackVerbosity :: String
  } deriving (Show, Eq, Ord)

data OperationalOptions = OperationalOptions
  { operationalJobs :: !Int
  , operationalOffline :: !Bool
  , operationalCacheDirectory :: Maybe FilePath
  } deriving (Show, Eq, Ord)

data TargetRequest = TargetRequest
  { targetRequestName :: String
  , targetRequestFallbacks :: [String]
  } deriving (Show, Eq, Ord)

data RootRequest
  = DocumentRoot DocumentId
  | ModuleRoot String
  | DefinitionRoot String String
  deriving (Show, Eq, Ord)

data CompilationRequest = CompilationRequest
  { requestOperation :: CompilationOperation
  , requestRoots :: [RootRequest]
  , requestFrontend :: FrontendOptions
  , requestArtifact :: ArtifactOptions
  , requestTargets :: [TargetRequest]
  , requestFeedback :: FeedbackOptions
  , requestOperational :: OperationalOptions
  } deriving (Show, Eq, Ord)

defaultCompilationRequest :: CompilationRequest
defaultCompilationRequest = CompilationRequest
  { requestOperation = CheckOperation
  , requestRoots = []
  , requestFrontend = FrontendOptions True
  , requestArtifact = ArtifactOptions OptimizeLevel2 ArtifactDebugNone "balanced" "off"
  , requestTargets = [TargetRequest "native" []]
  , requestFeedback = FeedbackOptions False "normal" "normal"
  , requestOperational = OperationalOptions 1 False Nothing
  }

semanticRequestFingerprint :: CompilationRequest -> ContentHash
semanticRequestFingerprint request = hashParts
  [ showBytes (requestOperation request)
  , showBytes (sort (requestRoots request))
  , showBytes (requestFrontend request)
  ]

artifactRequestFingerprint :: CompilationRequest -> ContentHash
artifactRequestFingerprint request = hashParts
  [ ByteString8.pack (unContentHash (semanticRequestFingerprint request))
  , showBytes (requestArtifact request)
  , showBytes (sort (requestTargets request))
  ]

newtype PackageId = PackageId { unPackageId :: String }
  deriving (Show, Eq, Ord)

newtype SourceRootId = SourceRootId { unSourceRootId :: String }
  deriving (Show, Eq, Ord)

data SourceOwnership = SourceOwnership
  { sourcePackage :: PackageId
  , sourceRoot :: SourceRootId
  , sourceRelativePath :: FilePath
  , sourceExpectedModule :: Maybe String
  } deriving (Show, Eq, Ord)

data PlannedDocument = PlannedDocument
  { plannedDocumentId :: DocumentId
  , plannedRevision :: DocumentRevision
  , plannedLocator :: SourceLocator
  , plannedRole :: DocumentRole
  , plannedOwnership :: SourceOwnership
  } deriving (Show, Eq, Ord)

data ProjectInputPlan = ProjectInputPlan
  { plannedDocuments :: [PlannedDocument]
  , plannedManifestHashes :: [(PackageId, ContentHash)]
  , plannedLockHash :: Maybe ContentHash
  } deriving (Show, Eq, Ord)

newtype InterfaceId = InterfaceId { unInterfaceId :: String }
  deriving (Show, Eq, Ord)

data InterfaceInput = InterfaceInput
  { storedInterfaceId :: InterfaceId
  , interfaceFormatVersion :: !Int
  , interfaceCompilerABI :: String
  , interfacePackage :: PackageId
  , storedInterfaceContentHash :: ContentHash
  , interfaceBytes :: ByteString
  } deriving (Show, Eq)

mkInterfaceInput :: InterfaceId -> Int -> String -> PackageId -> ByteString -> InterfaceInput
mkInterfaceInput ident formatVersion compilerABI package bytes = InterfaceInput
  { storedInterfaceId = ident
  , interfaceFormatVersion = formatVersion
  , interfaceCompilerABI = compilerABI
  , interfacePackage = package
  , storedInterfaceContentHash = hashContent bytes
  , interfaceBytes = bytes
  }

data SourceRead = SourceRead
  { sourceReadRevision :: DocumentRevision
  , sourceReadOrigin :: SnapshotOrigin
  , sourceReadBytes :: ByteString
  } deriving (Show, Eq)

data SourceAcquisitionProblem = SourceAcquisitionProblem
  { sourceAcquisitionDocument :: DocumentId
  , sourceAcquisitionMessage :: String
  } deriving (Show, Eq)

newtype SourceProvider = SourceProvider
  { readPlannedDocument :: PlannedDocument
                        -> IO (Either SourceAcquisitionProblem SourceRead)
  }

data InputViolationKind
  = DuplicateDocumentId
  | MissingPlannedDocument
  | UnplannedDocument
  | MissingRootDocument
  | SnapshotRevisionMismatch
  | SnapshotRoleMismatch
  | AmbiguousSourceOwnership
  | DuplicateInterfaceId
  | DuplicateManifestPackage
  | InvalidDocumentRevision
  | InvalidInterfaceEnvelope
  | SourceAcquisitionFailed
  deriving (Show, Eq, Ord, Enum, Bounded)

data InputViolation = InputViolation
  { inputViolationKind :: InputViolationKind
  , inputViolationDocument :: Maybe DocumentId
  , inputViolationMessage :: String
  } deriving (Show, Eq)

inputViolationCode :: InputViolationKind -> String
inputViolationCode kind = case kind of
  DuplicateDocumentId -> "TLC-SOURCE-0001"
  MissingPlannedDocument -> "TLC-SOURCE-0002"
  UnplannedDocument -> "TLC-SOURCE-0003"
  MissingRootDocument -> "TLC-SOURCE-0004"
  SnapshotRevisionMismatch -> "TLC-SOURCE-0005"
  SnapshotRoleMismatch -> "TLC-SOURCE-0006"
  AmbiguousSourceOwnership -> "TLC-SOURCE-0007"
  DuplicateInterfaceId -> "TLC-SOURCE-0008"
  InvalidDocumentRevision -> "TLC-SOURCE-0009"
  InvalidInterfaceEnvelope -> "TLC-SOURCE-0010"
  SourceAcquisitionFailed -> "TLC-SOURCE-0011"
  DuplicateManifestPackage -> "TLC-SOURCE-0012"

data SourceWorld = SourceWorld
  { storedSourceWorldFingerprint :: SourceWorldFingerprint
  , sourceWorldDocuments :: Map DocumentId DocumentSnapshot
  , sourceWorldOwnership :: Map DocumentId SourceOwnership
  } deriving (Show, Eq)

lookupSnapshot :: DocumentId -> SourceWorld -> Maybe DocumentSnapshot
lookupSnapshot ident = Map.lookup ident . sourceWorldDocuments

data PublishedCompilationInputs = PublishedCompilationInputs
  { storedPublishedRequest :: CompilationRequest
  , storedPublishedSourceWorld :: SourceWorld
  , storedPublishedInterfaces :: Map InterfaceId InterfaceInput
  } deriving (Show, Eq)

publishCompilationInputs :: CompilationRequest
                         -> ProjectInputPlan
                         -> [DocumentSnapshot]
                         -> [InterfaceInput]
                         -> Either [InputViolation] PublishedCompilationInputs
publishCompilationInputs request plan snapshots interfaces
  | null problems = Right PublishedCompilationInputs
      { storedPublishedRequest = request
      , storedPublishedSourceWorld = SourceWorld
          { storedSourceWorldFingerprint = fingerprintWorld plan snapshotMap
          , sourceWorldDocuments = snapshotMap
          , sourceWorldOwnership = ownershipMap
          }
      , storedPublishedInterfaces = interfaceMap
      }
  | otherwise = Left problems
  where
    planIds = map plannedDocumentId (plannedDocuments plan)
    snapshotIds = map snapshotDocumentId snapshots
    duplicatePlanIds = duplicates planIds
    duplicateSnapshotIds = duplicates snapshotIds
    duplicateInterfaceIds = duplicates (map storedInterfaceId interfaces)
    duplicateManifestPackages = duplicates (map fst (plannedManifestHashes plan))
    invalidRevisions =
      [ plannedDocumentId item
      | item <- plannedDocuments plan
      , unDocumentRevision (plannedRevision item) < 0
      ] ++
      [ snapshotDocumentId item
      | item <- snapshots
      , unDocumentRevision (snapshotRevision item) < 0
      ]
    invalidInterfaces =
      [ item
      | item <- interfaces
      , interfaceFormatVersion item <= 0
          || null (interfaceCompilerABI item)
          || null (unInterfaceId (storedInterfaceId item))
          || null (unPackageId (interfacePackage item))
      ]
    planMap = Map.fromList [(plannedDocumentId item, item) | item <- plannedDocuments plan]
    snapshotMap = Map.fromList [(snapshotDocumentId item, item) | item <- snapshots]
    ownershipMap = Map.map plannedOwnership planMap
    interfaceMap = Map.fromList [(storedInterfaceId item, item) | item <- interfaces]
    ownershipClaims =
      [ ((sourcePackage owner, sourceRoot owner, sourceRelativePath owner), plannedDocumentId item)
      | item <- plannedDocuments plan
      , let owner = plannedOwnership item
      ]
    ambiguousClaims =
      [ map snd claim
      | claim <- groupBy ((==) `on` fst) (sortOn fst ownershipClaims)
      , length claim > 1
      , length (duplicatesOrUnique (map snd claim)) > 1
      ]
    missingPlanned = [ident | ident <- planIds, Map.notMember ident snapshotMap]
    unplanned = [ident | ident <- snapshotIds, Map.notMember ident planMap]
    missingRoots =
      [ ident
      | DocumentRoot ident <- requestRoots request
      , Map.notMember ident snapshotMap
      ]
    revisionMismatches =
      [ ident
      | (ident, item) <- Map.toList planMap
      , Just actual <- [Map.lookup ident snapshotMap]
      , plannedRevision item /= snapshotRevision actual
      ]
    roleMismatches =
      [ ident
      | (ident, item) <- Map.toList planMap
      , Just actual <- [Map.lookup ident snapshotMap]
      , plannedRole item /= snapshotRole actual
      ]
    problems = concat
      [ [violation DuplicateDocumentId (Just ident) "document identity is planned more than once"
        | ident <- duplicatePlanIds ++ duplicateSnapshotIds]
      , [violation MissingPlannedDocument (Just ident) "planned document has no acquired snapshot"
        | ident <- missingPlanned]
      , [violation UnplannedDocument (Just ident) "snapshot is not present in the project input plan"
        | ident <- unplanned]
      , [violation MissingRootDocument (Just ident) "requested document root is not published"
        | ident <- missingRoots]
      , [violation SnapshotRevisionMismatch (Just ident) "snapshot revision differs from the planned revision"
        | ident <- revisionMismatches]
      , [violation SnapshotRoleMismatch (Just ident) "snapshot role differs from the planned role"
        | ident <- roleMismatches]
      , [violation AmbiguousSourceOwnership (safeHead claims)
          "more than one document claims the same package source path"
        | claims <- ambiguousClaims]
      , [violation DuplicateInterfaceId Nothing
          ("imported interface identity is repeated: " ++ unInterfaceId ident)
        | ident <- duplicateInterfaceIds]
      , [violation DuplicateManifestPackage Nothing
          ("package manifest identity is repeated: " ++ unPackageId package)
        | package <- duplicateManifestPackages]
      , [violation InvalidDocumentRevision (Just ident)
          "document revisions must be non-negative"
        | ident <- duplicatesOrUnique invalidRevisions]
      , [violation InvalidInterfaceEnvelope Nothing
          ("invalid imported interface envelope: " ++ unInterfaceId (storedInterfaceId item))
        | item <- invalidInterfaces]
      ]

compilationInputsFingerprint :: PublishedCompilationInputs -> ContentHash
compilationInputsFingerprint published = hashParts $
  [ ByteString8.pack (unContentHash
      (artifactRequestFingerprint (storedPublishedRequest published)))
  , ByteString8.pack (unSourceWorldFingerprint
      (storedSourceWorldFingerprint (storedPublishedSourceWorld published)))
  ] ++
  [ showBytes
      ( storedInterfaceId item
      , interfaceFormatVersion item
      , interfaceCompilerABI item
      , interfacePackage item
      , storedInterfaceContentHash item
      )
  | item <- Map.elems (storedPublishedInterfaces published)
  ]

acquireCompilationInputs :: SourceProvider
                         -> CompilationRequest
                         -> ProjectInputPlan
                         -> [InterfaceInput]
                         -> IO (Either [InputViolation] PublishedCompilationInputs)
acquireCompilationInputs provider request plan interfaces
  | not (null duplicatePlanIds) = pure $ Left
      [violation DuplicateDocumentId (Just ident) "document identity is planned more than once"
      | ident <- duplicatePlanIds]
  | otherwise = do
      acquired <- mapM acquire (plannedDocuments plan)
      let failures = [problem | Left problem <- acquired]
      if null failures
        then pure $ publishCompilationInputs request plan
          [document | Right document <- acquired] interfaces
        else pure $ Left
          [ violation SourceAcquisitionFailed (Just (sourceAcquisitionDocument problem))
              (sourceAcquisitionMessage problem)
          | problem <- failures
          ]
  where
    duplicatePlanIds = duplicates (map plannedDocumentId (plannedDocuments plan))
    acquire planned = do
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

violation :: InputViolationKind -> Maybe DocumentId -> String -> InputViolation
violation = InputViolation

duplicates :: Ord a => [a] -> [a]
duplicates values = [head group' | group' <- group (sort values), length group' > 1]

duplicatesOrUnique :: Ord a => [a] -> [a]
duplicatesOrUnique = map head . group . sort

safeHead :: [a] -> Maybe a
safeHead [] = Nothing
safeHead (value:_) = Just value

fingerprintWorld :: ProjectInputPlan
                 -> Map DocumentId DocumentSnapshot
                 -> SourceWorldFingerprint
fingerprintWorld plan snapshots = SourceWorldFingerprint $ unContentHash $ hashParts $
  [ showBytes (sortOn fst (plannedManifestHashes plan))
  , showBytes (plannedLockHash plan)
  ] ++
  [ ByteString8.pack $ intercalate "\0"
      [ show ident
      , show (snapshotRevision document)
      , unContentHash (snapshotContentHash document)
      , show (plannedRole planned)
      , show (plannedOwnership planned)
      ]
  | (ident, planned) <- sortOn fst
      [(plannedDocumentId item, item) | item <- plannedDocuments plan]
  , Just document <- [Map.lookup ident snapshots]
  ]

hashParts :: [ByteString] -> ContentHash
hashParts parts = ContentHash $ map (toEnum . fromEnum) $ ByteString.unpack
  (convertToBase Base16 (hash framed :: Digest SHA256))
  where
    framed = ByteString.concat
      [ ByteString8.pack (show (ByteString.length part)) <> ":" <> part <> ";"
      | part <- parts
      ]

showBytes :: Show a => a -> ByteString
showBytes = ByteString8.pack . show

-- Capabilities and content identities expose readers, never record-update selectors.
interfaceId :: InterfaceInput -> InterfaceId
interfaceId = storedInterfaceId

interfaceContentHash :: InterfaceInput -> ContentHash
interfaceContentHash = storedInterfaceContentHash

sourceWorldFingerprint :: SourceWorld -> SourceWorldFingerprint
sourceWorldFingerprint = storedSourceWorldFingerprint

publishedRequest :: PublishedCompilationInputs -> CompilationRequest
publishedRequest = storedPublishedRequest

publishedSourceWorld :: PublishedCompilationInputs -> SourceWorld
publishedSourceWorld = storedPublishedSourceWorld

publishedInterfaces :: PublishedCompilationInputs -> Map InterfaceId InterfaceInput
publishedInterfaces = storedPublishedInterfaces
