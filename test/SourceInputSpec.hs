{-# LANGUAGE OverloadedStrings #-}

module SourceInputSpec (sourceInputTests) where

import Compiler.Input
import Compiler.Diagnostic
  ( ColorMode(..), Diagnostic(..), DiagnosticDetail(..), MessageFormat(..)
  , explainDiagnosticCode
  )
import Compiler.Source.Provider
import Compiler.Source.Snapshot
import Compiler.Stage
import Interface (hashSource)
import ModuleSystem
  ( SnapshotParseProblem(..), loadFileQuietSnapshot, resolveAllDepSnapshots
  , runParseSnapshot )
import Project
  ( ProjectProblem(..), discoverContainedTulamFiles, projectProblemStage )
import State
  ( CurrentFlags(..), InterpreterState(..), Verbosity(..)
  , emptyIntState, runIntStateResult
  )
import Surface (Expr)
import Test.Hspec

import Control.Monad (forM_)
import Control.Exception (bracket)
import Data.Either (isLeft)
import Data.IORef
import Data.List (isInfixOf, isPrefixOf, nub, tails)
import qualified Data.ByteString as ByteString
import qualified Data.Text.Encoding as TextEncoding
import qualified Data.Map.Strict as OrderedMap
import qualified Data.Set as Set
import System.Directory
  ( createDirectory, createDirectoryIfMissing, createFileLink
  , getTemporaryDirectory, removeDirectoryRecursive, removeFile
  )
import System.FilePath ((</>))
import System.IO (hClose, openBinaryTempFile)

sourceInputTests :: Spec
sourceInputTests = describe "project inputs and immutable document snapshots" $ do
  describe "document snapshots" $ do
    it "preserves exact bytes and derives content identity from bytes alone" $ do
      let bytes = ByteString.pack [0xef, 0xbb, 0xbf, 0x61, 0x0d, 0x0a, 0xff]
          first = snapshot 1 projectLocator bytes
          second = snapshot 1 alternateLocator bytes
      snapshotBytes first `shouldBe` bytes
      snapshotContentHash first `shouldBe` snapshotContentHash second
      snapshotLocator first `shouldNotBe` snapshotLocator second
      unContentHash (hashContent "") `shouldBe`
        "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"

    it "keeps revision identity separate from equal content" $ do
      let bytes = "module Main;"
          first = snapshot 4 projectLocator bytes
          second = snapshot 5 projectLocator bytes
      snapshotContentHash first `shouldBe` snapshotContentHash second
      snapshotRevision first `shouldNotBe` snapshotRevision second
      snapshotDocumentId first `shouldBe` snapshotDocumentId second

    it "retains malformed UTF-8 while reporting decoding failure explicitly" $ do
      let malformed = snapshot 1 projectLocator (ByteString.pack [0x61, 0xff, 0x62])
      snapshotBytes malformed `shouldBe` ByteString.pack [0x61, 0xff, 0x62]
      decodeSnapshotUtf8 malformed `shouldSatisfy` isLeft
      bytePositionAt (snapshotLineIndex malformed) 2
        `shouldBe` Right (BytePosition 0 2)

    it "indexes CRLF, multibyte scalars, UTF-16 columns, and EOF exactly" $ do
      let bytes = ByteString.pack
            [0x61, 0x0d, 0x0a, 0xce, 0xb2, 0xf0, 0x9f, 0x99, 0x82, 0x0a]
          document = snapshot 1 projectLocator bytes
          index = snapshotLineIndex document
      bytePositionAt index 3 `shouldBe` Right (BytePosition 1 0)
      bytePositionAt index 9 `shouldBe` Right (BytePosition 1 6)
      bytePositionAt index 10 `shouldBe` Right (BytePosition 2 0)
      byteOffsetAt index (BytePosition 1 6) `shouldBe` Right 9
      utf16PositionAt document 9 `shouldBe` Right (Utf16Position 1 3)
      utf16PositionAt document 10 `shouldBe` Right (Utf16Position 2 0)

    it "round-trips every valid byte position through the line index" $ do
      let document = snapshot 1 projectLocator "first\r\nsecond\nthird"
          index = snapshotLineIndex document
      forM_ [0 .. ByteString.length (snapshotBytes document)] $ \offset ->
        case bytePositionAt index offset of
          Left problem -> expectationFailure (show problem)
          Right position -> byteOffsetAt index position `shouldBe` Right offset

    it "creates revision-bound spans and rejects out-of-bounds ranges" $ do
      let document = snapshot 7 projectLocator "abcdef"
      documentSpan document (ByteRange 1 4) `shouldBe`
        Right (DocumentSpan mainDocument (DocumentRevision 7) (ByteRange 1 4))
      documentSpan document (ByteRange 4 7) `shouldSatisfy` isLeft
      documentSpan document (ByteRange 4 3) `shouldSatisfy` isLeft

    it "creates a new overlay revision without changing the old snapshot" $ do
      let original = snapshot 2 projectLocator "old"
      case overlaySnapshot (DocumentRevision 3) "new" original of
        Left problem -> expectationFailure (show problem)
        Right overlaid -> do
          snapshotBytes original `shouldBe` "old"
          snapshotRevision original `shouldBe` DocumentRevision 2
          snapshotBytes overlaid `shouldBe` "new"
          snapshotRevision overlaid `shouldBe` DocumentRevision 3
          snapshotDocumentId overlaid `shouldBe` snapshotDocumentId original
          snapshotOrigin overlaid `shouldBe` EditorOverlay
      overlaySnapshot (DocumentRevision 2) "same" original `shouldSatisfy` isLeft
      overlaySnapshot (DocumentRevision 1) "older" original `shouldSatisfy` isLeft

    it "acquires disk files as exact binary snapshots" $ do
      temporary <- getTemporaryDirectory
      bracket (openBinaryTempFile temporary "tulam-snapshot.tl")
        (\(path, _) -> removeFile path)
        (\(path, handle) -> do
          let bytes = ByteString.pack [0xef, 0xbb, 0xbf, 0x61, 0x0d, 0x0a, 0xff]
          ByteString.hPut handle bytes
          hClose handle
          let ident = DocumentId (WorkspaceId "disk-test") "document-1"
              owner = SourceOwnership (PackageId "test") (SourceRootId "sources")
                "input.tl" Nothing
          acquired <- acquireDiskSnapshot ident (DocumentRevision 1)
            RoleProjectModule owner path
          fmap snapshotBytes acquired `shouldBe` Right bytes)

    it "preserves caller-owned logical identity and document role during disk acquisition" $ do
      temporary <- getTemporaryDirectory
      bracket (openBinaryTempFile temporary "tulam-identity.tl")
        (\(path, _) -> removeFile path)
        (\(path, handle) -> do
          ByteString.hPut handle "module Provider;"
          hClose handle
          let ident = DocumentId (WorkspaceId "compiler") "provider-bootstrap-1"
              owner = SourceOwnership (PackageId "stdlib") (SourceRootId "providers")
                "LLVM/Native.tl" (Just "Backend.LLVM.Native")
          acquired <- acquireDiskSnapshot ident (DocumentRevision 3)
            RoleProviderModule owner path
          fmap snapshotDocumentId acquired `shouldBe` Right ident
          fmap snapshotRole acquired `shouldBe` Right RoleProviderModule)

  describe "input publication" $ do
    it "publishes an immutable world only when every planned document is present" $ do
      let plan = oneDocumentPlan
          result = publishCompilationInputs request plan
            [snapshot 1 projectLocator "module Main;"] []
      case result of
        Left problems -> expectationFailure (show problems)
        Right published -> do
          lookupSnapshot mainDocument (publishedSourceWorld published)
            `shouldSatisfy` maybe False ((== "module Main;") . snapshotBytes)
          publishedRequest published `shouldBe` request

    it "rejects duplicate document identities before constructing a map" $ do
      let duplicated = oneDocumentPlan
            { plannedDocuments = plannedDocuments oneDocumentPlan
                ++ plannedDocuments oneDocumentPlan }
          kinds = publicationProblemKinds $ publishCompilationInputs request duplicated
            [snapshot 1 projectLocator "module Main;"] []
      kinds `shouldContain` [DuplicateDocumentId]

    it "rejects missing roots, missing snapshots, and revision mismatches" $ do
      publicationProblemKinds
          (publishCompilationInputs request oneDocumentPlan [] [])
        `shouldContain` [MissingPlannedDocument, MissingRootDocument]
      publicationProblemKinds
          (publishCompilationInputs request oneDocumentPlan
            [snapshot 9 projectLocator "module Main;"] [])
        `shouldContain` [SnapshotRevisionMismatch]

    it "rejects duplicate imported interface identities" $ do
      let interface = mkInterfaceInput (InterfaceId "Base") 1 "tulam-abi-1"
            (PackageId "stdlib") "checked-interface"
          kinds = publicationProblemKinds $ publishCompilationInputs request
            oneDocumentPlan [snapshot 1 projectLocator "module Main;"]
            [interface, interface]
      kinds `shouldContain` [DuplicateInterfaceId]

    it "rejects duplicate package manifest identities" $ do
      let duplicated = oneDocumentPlan
            { plannedManifestHashes =
                [ (PackageId "app", hashContent "manifest-a")
                , (PackageId "app", hashContent "manifest-b")
                ]
            }
          kinds = publicationProblemKinds $ publishCompilationInputs request
            duplicated [snapshot 1 projectLocator "module Main;"] []
      kinds `shouldContain` [DuplicateManifestPackage]

    it "rejects invalid document revisions and imported interface envelopes" $ do
      let invalidDocument = snapshot (-1) projectLocator "module Main;"
          invalidPlan = oneDocumentPlan
            { plannedDocuments =
                [PlannedDocument mainDocument (DocumentRevision (-1)) projectLocator
                  RoleProjectModule ownership] }
          invalidInterface = mkInterfaceInput (InterfaceId "Base") 0 ""
            (PackageId "stdlib") "checked-interface"
          kinds = publicationProblemKinds $ publishCompilationInputs request invalidPlan
            [invalidDocument] [invalidInterface]
      kinds `shouldContain` [InvalidDocumentRevision, InvalidInterfaceEnvelope]

    it "rejects unplanned snapshots, role mismatches, and ambiguous ownership" $ do
      let helperId = DocumentId (WorkspaceId "test-workspace") "src/Helper.tl"
          helper = mkDocumentSnapshot helperId (DocumentRevision 1)
            (DiskLocator "/project/src/Helper.tl" "src/Helper.tl")
            RoleProjectModule DiskSnapshot "module Helper;"
          roleMismatch = mkDocumentSnapshot mainDocument (DocumentRevision 1)
            projectLocator RoleDependencyModule DiskSnapshot "module Main;"
          ambiguousPlan = oneDocumentPlan
            { plannedDocuments = plannedDocuments oneDocumentPlan ++
                [PlannedDocument helperId (DocumentRevision 1)
                  (DiskLocator "/alias/Main.tl" "alias/Main.tl")
                  RoleProjectModule ownership] }
          ambiguousKinds = publicationProblemKinds $ publishCompilationInputs request
            ambiguousPlan [snapshot 1 projectLocator "module Main;", helper] []
      publicationProblemKinds
          (publishCompilationInputs request oneDocumentPlan
            [snapshot 1 projectLocator "module Main;", helper] [])
        `shouldContain` [UnplannedDocument]
      publicationProblemKinds
          (publishCompilationInputs request oneDocumentPlan [roleMismatch] [])
        `shouldContain` [SnapshotRoleMismatch]
      ambiguousKinds `shouldContain` [AmbiguousSourceOwnership]

    it "computes deterministic world identity independent of input ordering" $ do
      let helperId = DocumentId (WorkspaceId "test-workspace") "src/Helper.tl"
          helperOwnership = SourceOwnership (PackageId "app") (SourceRootId "src")
            "Helper.tl" (Just "Helper")
          helperPlan = PlannedDocument helperId (DocumentRevision 1)
            (DiskLocator "/project/src/Helper.tl" "src/Helper.tl")
            RoleProjectModule helperOwnership
          planAB = oneDocumentPlan
            { plannedDocuments = plannedDocuments oneDocumentPlan ++ [helperPlan] }
          planBA = planAB { plannedDocuments = reverse (plannedDocuments planAB) }
          mainSnapshot = snapshot 1 projectLocator "module Main;"
          helperSnapshot = mkDocumentSnapshot helperId (DocumentRevision 1)
            (plannedLocator helperPlan) RoleProjectModule DiskSnapshot "module Helper;"
          worldOf plan snapshots = publishedSourceWorld <$> publishCompilationInputs
            request plan snapshots []
      fmap sourceWorldFingerprint (worldOf planAB [mainSnapshot, helperSnapshot])
        `shouldBe` fmap sourceWorldFingerprint (worldOf planBA [helperSnapshot, mainSnapshot])

    it "includes the exact acquired lockfile identity in the immutable world" $ do
      let document = snapshot 1 projectLocator "module Main;"
          unlocked = publishCompilationInputs request oneDocumentPlan [document] []
          locked = publishCompilationInputs request
            oneDocumentPlan { plannedLockHash = Just (hashContent "lock-v1") }
            [document] []
      fmap (sourceWorldFingerprint . publishedSourceWorld) unlocked
        `shouldNotBe` fmap (sourceWorldFingerprint . publishedSourceWorld) locked

    it "fingerprints every package manifest independent of enumeration order" $ do
      let document = snapshot 1 projectLocator "module Main;"
          appManifest = (PackageId "app", hashContent "app-manifest")
          depManifest = (PackageId "dep", hashContent "dep-manifest")
          publish manifests = publishCompilationInputs request
            oneDocumentPlan { plannedManifestHashes = manifests } [document] []
          first = publish [appManifest, depManifest]
          reordered = publish [depManifest, appManifest]
          changed = publish [appManifest, (PackageId "dep", hashContent "changed")]
      fmap (sourceWorldFingerprint . publishedSourceWorld) first
        `shouldBe` fmap (sourceWorldFingerprint . publishedSourceWorld) reordered
      fmap (sourceWorldFingerprint . publishedSourceWorld) first
        `shouldNotBe` fmap (sourceWorldFingerprint . publishedSourceWorld) changed

    it "keeps display and canonical locator paths out of semantic world identity" $ do
      let relocatedPlan = oneDocumentPlan
            { plannedDocuments =
                [PlannedDocument mainDocument (DocumentRevision 1) alternateLocator
                  RoleProjectModule ownership] }
          original = publishCompilationInputs request oneDocumentPlan
            [snapshot 1 projectLocator "module Main;"] []
          relocated = publishCompilationInputs request relocatedPlan
            [snapshot 1 alternateLocator "module Main;"] []
      fmap (sourceWorldFingerprint . publishedSourceWorld) original
        `shouldBe` fmap (sourceWorldFingerprint . publishedSourceWorld) relocated

    it "reads every planned source exactly once during acquisition" $ do
      reads <- newIORef ([] :: [DocumentId])
      let provider = SourceProvider $ \planned -> do
            modifyIORef' reads (plannedDocumentId planned :)
            pure $ Right $ SourceRead (plannedRevision planned) DiskSnapshot "module Main;"
      result <- acquireCompilationInputs provider request oneDocumentPlan []
      result `shouldSatisfy` either (const False) (const True)
      readIORef reads `shouldReturn` [mainDocument]

    it "uses overlays without consulting the filesystem fallback" $ do
      fallbackReads <- newIORef (0 :: Int)
      let fallback = SourceProvider $ \planned -> do
            modifyIORef' fallbackReads (+ 1)
            pure $ Right $ SourceRead (plannedRevision planned) DiskSnapshot "disk"
          overlays = OrderedMap.singleton mainDocument
            (DocumentOverlay (DocumentRevision 4) "editor")
          provider = overlaySourceProvider overlays fallback
          overlayPlan = oneDocumentPlan
            { plannedDocuments =
                [PlannedDocument mainDocument (DocumentRevision 4) projectLocator
                  RoleProjectModule ownership] }
      result <- acquireCompilationInputs provider request overlayPlan []
      readIORef fallbackReads `shouldReturn` 0
      case result of
        Left problems -> expectationFailure (show problems)
        Right published -> case lookupSnapshot mainDocument (publishedSourceWorld published) of
          Nothing -> expectationFailure "overlay snapshot was not published"
          Just document -> do
            snapshotBytes document `shouldBe` "editor"
            snapshotOrigin document `shouldBe` EditorOverlay

    it "accumulates independent acquisition failures" $ do
      let helperId = DocumentId (WorkspaceId "test-workspace") "src/Helper.tl"
          helperOwnership = SourceOwnership (PackageId "app") (SourceRootId "src")
            "Helper.tl" (Just "Helper")
          helperPlan = PlannedDocument helperId (DocumentRevision 1)
            (VirtualLocator "Helper.tl") RoleProjectModule helperOwnership
          plan = oneDocumentPlan
            { plannedDocuments = plannedDocuments oneDocumentPlan ++ [helperPlan] }
          provider = SourceProvider $ \planned -> pure $ Left $
            SourceAcquisitionProblem (plannedDocumentId planned) "unavailable"
      result <- acquireCompilationInputs provider request plan []
      publicationProblemKinds result `shouldBe`
        [SourceAcquisitionFailed, SourceAcquisitionFailed]

    it "fingerprints the complete immutable input envelope deterministically" $ do
      let document = snapshot 1 projectLocator "module Main;"
          firstInterface = mkInterfaceInput (InterfaceId "A") 1 "abi"
            (PackageId "dep") "one"
          secondInterface = mkInterfaceInput (InterfaceId "B") 1 "abi"
            (PackageId "dep") "two"
          changedInterface = mkInterfaceInput (InterfaceId "B") 1 "abi"
            (PackageId "dep") "changed"
          publish interfaces = publishCompilationInputs request oneDocumentPlan
            [document] interfaces
      case (publish [firstInterface, secondInterface],
            publish [secondInterface, firstInterface],
            publish [firstInterface, changedInterface]) of
        (Right first, Right reordered, Right changed) -> do
          compilationInputsFingerprint first `shouldBe`
            compilationInputsFingerprint reordered
          compilationInputsFingerprint first `shouldNotBe`
            compilationInputsFingerprint changed
        results -> expectationFailure (show results)

    it "keeps presentation and operational controls out of semantic fingerprints" $ do
      let presentationOnly = request
            { requestFeedback = (requestFeedback request) { feedbackColor = True }
            , requestOperational = (requestOperational request) { operationalJobs = 8 }
            }
          semanticChange = request
            { requestFrontend = (requestFrontend request) { frontendStrict = False } }
          artifactChange = request
            { requestArtifact = (requestArtifact request)
                { artifactOptimization = OptimizeLevel3 } }
      semanticRequestFingerprint presentationOnly
        `shouldBe` semanticRequestFingerprint request
      artifactRequestFingerprint presentationOnly
        `shouldBe` artifactRequestFingerprint request
      semanticRequestFingerprint semanticChange
        `shouldNotBe` semanticRequestFingerprint request
      artifactRequestFingerprint artifactChange
        `shouldNotBe` artifactRequestFingerprint request

    it "distinguishes every optimization and debug-information artifact policy" $ do
      let optimizations = [minBound .. maxBound] :: [ArtifactOptimization]
          debugModes = [minBound .. maxBound] :: [ArtifactDebugInfo]
          fingerprints =
            [ artifactRequestFingerprint request
                { requestArtifact = (requestArtifact request)
                    { artifactOptimization = optimization
                    , artifactDebugInfo = debugMode
                    }
                }
            | optimization <- optimizations
            , debugMode <- debugModes
            ]
      length (nub fingerprints)
        `shouldBe` length optimizations * length debugModes

    it "includes the selected compiler operation in semantic identity" $ do
      let operations = [minBound .. maxBound] :: [CompilationOperation]
          fingerprints =
            [ semanticRequestFingerprint request { requestOperation = operation }
            | operation <- operations
            ]
      length (nub fingerprints) `shouldBe` length operations

  describe "front-end boundary" $ do
    it "parses a published document snapshot rather than opening its locator" $ do
      parsed <- runParseSnapshot (snapshot 1
        (DiskLocator "/path/that/does/not/exist.tl" "virtual/Main.tl")
        "module Main; function answer():Int = 42;")
      parsed `shouldSatisfy` isSuccessfulParse

    it "keeps snapshot decoding failures distinct from grammar failures" $ do
      parsed <- runParseSnapshot (snapshot 1 projectLocator
        (ByteString.pack [0x61, 0xff, 0x62]))
      case parsed of
        Left (SnapshotDecodeFailure (InvalidUtf8 _)) -> pure ()
        other -> expectationFailure ("unexpected snapshot parse result: " ++ show other)

    it "attributes source-coded project problems to the input stage" $ do
      projectProblemStage (ProjectProblem "TLC-SOURCE-0013" "decode" "bad bytes" "Bad.tl")
        `shouldBe` stageInput
      projectProblemStage (ProjectProblem "TLC-PROJECT-0003" "parse" "bad syntax" "Bad.tl")
        `shouldBe` stageProject

    it "reports malformed UTF-8 as a structured source diagnostic without throwing" $ do
      let malformed = snapshot 1 projectLocator (ByteString.pack [0x61, 0xff, 0x62])
          flags = (currentFlags emptyIntState)
            { messageFormat = FormatSARIF
            , aggregateSARIF = True
            , colorMode = ColorNever
            , verbosity = Normal
            }
      (_, finalState) <- runIntStateResult (loadFileQuietSnapshot malformed)
        emptyIntState { currentFlags = flags }
      map diagnosticCode (diagnosticBuffer finalState) `shouldContain` ["TLC-SOURCE-0013"]
      map diagnosticStage (diagnosticBuffer finalState) `shouldContain` [stageInput]
      compilationBlocked finalState `shouldSatisfy` (/= Nothing)

    it "advances disk revisions without changing old snapshots or document identities" $
      withTemporaryDirectory "tulam-disk-revision" $ \root -> do
        let path = root </> "Revision.tl"
        session <- newSourceSession
        writeFile path "module Revision; function answer():Int=1;"
        Right [(_,first)] <- resolveAllDepSnapshots session [] Set.empty [path]
        writeFile path "module Revision; function answer():Int=2;"
        Right [(_,second)] <- resolveAllDepSnapshots session [] Set.empty [path]
        snapshotDocumentId first `shouldBe` snapshotDocumentId second
        snapshotRevision second `shouldSatisfy` (> snapshotRevision first)
        snapshotBytes first `shouldBe` "module Revision; function answer():Int=1;"
        snapshotContentHash first `shouldNotBe` snapshotContentHash second
        documentSpan first (ByteRange 0 6) `shouldNotBe` documentSpan second (ByteRange 0 6)
        Right [(_,third)] <- resolveAllDepSnapshots session [] Set.empty [path]
        snapshotRevision third `shouldSatisfy` (> snapshotRevision second)

    it "returns dependency acquisition failures as typed source problems" $ do
      session <- newSourceSession
      result <- resolveAllDepSnapshots session [] Set.empty
        ["/path/that/does/not/exist/Missing.tl"]
      case result of
        Left problem -> sourceAcquisitionMessage problem
          `shouldSatisfy` isInfixOf "does not exist"
        Right modules -> expectationFailure ("missing source was resolved: " ++ show modules)

    it "rejects source-root symlinks whose canonical targets escape the project" $
      withTemporaryDirectory "tulam-source-containment" $ \root -> do
        let projectRoot = root </> "project"
            sourceRoot = projectRoot </> "src"
            outsideRoot = root </> "outside"
            outsideSource = outsideRoot </> "Escape.tl"
            escapedLink = sourceRoot </> "Escape.tl"
        createDirectoryIfMissing True sourceRoot
        createDirectoryIfMissing True outsideRoot
        writeFile outsideSource "module Escape;"
        createFileLink outsideSource escapedLink
        result <- discoverContainedTulamFiles projectRoot sourceRoot
        case result of
          Left issue -> projectProblemCode issue `shouldBe` "TLC-PROJECT-0014"
          Right files -> expectationFailure ("escaped source was accepted: " ++ show files)

    it "registers acquisition, publication, and verification with exact operation kinds" $ do
      map (fmap passStage . lookupPass . PassId)
        ["input.normalize", "input.acquire", "input.publish", "input.verify"]
        `shouldBe` replicate 4 (Just stageInput)
      fmap operationKind (lookupPass (PassId "input.publish"))
        `shouldBe` Just VerificationGateOperation
      fmap operationKind (lookupPass (PassId "input.verify"))
        `shouldBe` Just VerificationGateOperation

    it "publishes a closed, contract-checked compiler-operation DAG" $ do
      validateCompilerRegistry allStages allCompilerContracts allCompilerPasses `shouldBe` []
      all (not . null . operationInputs) allCompilerPasses `shouldBe` True
      all (not . null . operationOutputs) allCompilerPasses `shouldBe` True
      let descriptor = head allCompilerPasses
          broken = descriptor
            { operationPredecessors = [PassId "missing.predecessor"] }
          problems = validateCompilerRegistry allStages allCompilerContracts
            (broken : tail allCompilerPasses)
      problems `shouldSatisfy` any (isInfixOf "unknown predecessor")
      let first = allCompilerPasses !! 0
          second = allCompilerPasses !! 1
          cyclicFirst = first
            { operationInputs = operationOutputs second
            , operationPredecessors = [passId second]
            }
          cyclicSecond = second
            { operationInputs = operationOutputs first
            , operationPredecessors = [passId first]
            }
          cycleProblems = validateCompilerRegistry allStages allCompilerContracts
            (cyclicFirst : cyclicSecond : drop 2 allCompilerPasses)
      cycleProblems `shouldSatisfy` any (isInfixOf "dependency cycle")

    it "uses explicit dependencies independently of registry listing order" $ do
      validateCompilerRegistry allStages allCompilerContracts (reverse allCompilerPasses) `shouldBe` []
      fmap operationPredecessors (lookupPass (PassId "desugar.records"))
        `shouldBe` Just [PassId "environment.build"]
      fmap operationPredecessors (lookupPass (PassId "ownership.optimize-lir"))
        `shouldBe` Just [PassId "lir.lower"]
      fmap operationPredecessors (lookupPass (PassId "ownership.verify-reuse"))
        `shouldBe` Just [PassId "ownership.reuse"]
      fmap operationPredecessors (lookupPass (PassId "clm.verify-optimized"))
        `shouldBe` Just [PassId "clm.optimize"]
      let Just original = lookupPass (PassId "lir.lower")
          earlier = ContractId "representation.legacy-surface"
      forM_ [[earlier], earlier : operationOutputs original] $ \outputs -> do
        let backwards = original { operationOutputs=outputs }
            operations = backwards : filter ((/=passId original) . passId) allCompilerPasses
        validateCompilerRegistry allStages allCompilerContracts operations
          `shouldSatisfy` any (isInfixOf "backward across representation")

    it "keeps initial REPL project compilation on the published snapshot world" $ do
      driverSource <- readFile "app/Main.hs"
      let installPlanSource = takeUntil "data DriverMode"
            (dropUntil "installPlan snapshot config plan" driverSource)
      installPlanSource `shouldSatisfy` isInfixOf "loadResolvedSnapshots"
      installPlanSource `shouldSatisfy` isInfixOf "projectModuleSnapshot"
      installPlanSource `shouldSatisfy` (not . isInfixOf "loadResolvedModules modules")

    it "assigns every input violation a unique registered diagnostic code" $ do
      let kinds = [minBound .. maxBound] :: [InputViolationKind]
          codes = map inputViolationCode kinds
      length (nub codes) `shouldBe` length codes
      map explainDiagnosticCode codes `shouldSatisfy` all (/= Nothing)

    it "keeps mutable source I/O out of parser, module, project, REPL, and driver code" $ do
      let forbiddenFiles =
            [ "src/Parser.hs"
            , "src/ModuleSystem.hs"
            , "src/Project.hs"
            , "src/Compiler/REPL.hs"
            , "app/Main.hs"
            ]
      sources <- mapM readFile forbiddenFiles
      forM_ sources $ \source -> do
        source `shouldSatisfy` (not . isInfixOf "Data.Text.IO")
        source `shouldSatisfy` (not . isInfixOf "ByteString.readFile")
      parserSource <- readFile "src/Parser.hs"
      parserSource `shouldSatisfy` (not . isInfixOf "parseToplevelFile")
      parserSource `shouldSatisfy` (not . isInfixOf "parseFromFile")

    it "keeps project operation and lock validation inside the published input contract" $ do
      projectSource <- readFile "src/Project.hs"
      driverSource <- readFile "app/Main.hs"
      let acquisitionSource = takeUntil "publishProjectInputs"
            (dropUntil "acquireProjectInputs ::" projectSource)
      acquisitionSource `shouldSatisfy`
        (not . isInfixOf "requestOperation = BuildOperation")
      acquisitionSource `shouldSatisfy`
        (not . isInfixOf "inputRequest = defaultCompilationRequest")
      projectSource `shouldSatisfy`
        (not . isInfixOf "readProjectSnapshotBytes RoleProjectLock")
      driverSource `shouldSatisfy` isInfixOf "projectCompilationRequest"
      forM_
        [ "ProjectCheck -> CheckOperation"
        , "ProjectRun -> RunOperation"
        , "ProjectBuild -> BuildOperation"
        , "ProjectTest -> TestOperation"
        , "ProjectShow -> QueryOperation"
        , "ProjectGraph -> QueryOperation"
        , "ProjectWriteLock -> QueryOperation"
        ] $ \mapping -> driverSource `shouldSatisfy` isInfixOf mapping

    it "makes the snapshot and input implementations independent of compiler state" $ do
      sources <- mapM readFile
        ["src/Compiler/Source/Snapshot.hs", "src/Compiler/Input.hs"]
      forM_ sources $ \source -> do
        source `shouldSatisfy` (not . isInfixOf "import State")
        source `shouldSatisfy` (not . isInfixOf "InterpreterState")
        source `shouldSatisfy` (not . isInfixOf "Surface")

  describe "cache content identity" $ do
    it "uses the canonical SHA-256 content hash rather than machine Int hashing" $ do
      let source = "module Main;"
      hashSource source `shouldBe` hashContent (TextEncoding.encodeUtf8 source)

snapshot :: Int -> SourceLocator -> ByteString.ByteString -> DocumentSnapshot
snapshot revision locator bytes = mkDocumentSnapshot mainDocument
  (DocumentRevision revision) locator RoleProjectModule DiskSnapshot bytes

mainDocument :: DocumentId
mainDocument = DocumentId (WorkspaceId "test-workspace") "src/Main.tl"

projectLocator :: SourceLocator
projectLocator = DiskLocator "/project/src/Main.tl" "src/Main.tl"

alternateLocator :: SourceLocator
alternateLocator = DiskLocator "/other/src/Main.tl" "other/Main.tl"

ownership :: SourceOwnership
ownership = SourceOwnership (PackageId "app") (SourceRootId "src")
  "Main.tl" (Just "Main")

oneDocumentPlan :: ProjectInputPlan
oneDocumentPlan = ProjectInputPlan
  { plannedDocuments =
      [PlannedDocument mainDocument (DocumentRevision 1) projectLocator RoleProjectModule ownership]
  , plannedManifestHashes = []
  , plannedLockHash = Nothing
  }

request :: CompilationRequest
request = defaultCompilationRequest
  { requestOperation = CheckOperation
  , requestRoots = [DocumentRoot mainDocument]
  }

publicationProblemKinds
  :: Either [InputViolation] PublishedCompilationInputs
  -> [InputViolationKind]
publicationProblemKinds (Left problems) = map inputViolationKind problems
publicationProblemKinds (Right _) = []

isSuccessfulParse :: Either problem [Expr] -> Bool
isSuccessfulParse (Right expressions) = not (null expressions)
isSuccessfulParse (Left _) = False

dropUntil :: String -> String -> String
dropUntil marker source = case dropWhile (not . isPrefixOf marker) (tails source) of
  remaining:_ -> remaining
  [] -> ""

takeUntil :: String -> String -> String
takeUntil marker = takeWhilePrefix . tails
  where
    takeWhilePrefix [] = []
    takeWhilePrefix (suffix:rest)
      | marker `isPrefixOf` suffix = []
      | null suffix = []
      | otherwise = head suffix : takeWhilePrefix rest

withTemporaryDirectory :: String -> (FilePath -> IO a) -> IO a
withTemporaryDirectory template action = do
  temporary <- getTemporaryDirectory
  bracket (do
      (path, handle) <- openBinaryTempFile temporary template
      hClose handle
      removeFile path
      createDirectory path
      pure path)
    removeDirectoryRecursive
    action
