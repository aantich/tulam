{-# LANGUAGE OverloadedStrings #-}
-- Temporary migration harness. It is the only consumer that compares the old
-- semantic parser with the new syntax stage; it is not an executable fallback.
module Main where

import Compiler.Input
import Compiler.Source.Snapshot
import Compiler.Syntax.Control
import Compiler.Syntax.Diagnostic
import Compiler.Syntax.Token
import Compiler.Syntax.Tree
import Compiler.Syntax.Verify
import Compiler.SyntaxPipeline
import Parser (parseWholeFile)
import State (runIntStateResult,emptyIntState)
import Control.Exception (evaluate)
import Control.DeepSeq (force)
import Control.Monad (forM)
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import qualified Data.Map.Strict as M
import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import Data.List (sort)
import Data.Maybe (fromJust)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Stats
import System.Environment (getArgs)
import System.Mem (performGC)
import System.Exit (exitFailure)

main :: IO ()
main = do
  arguments<-getArgs
  case arguments of
    [fileList,baselinePath,reportPath] -> run fileList baselinePath reportPath
    _ -> fail "usage: syntax-parity FILE_LIST LEGACY_BASELINE_JSON REPORT_JSON [+RTS -T -s]"

run :: FilePath -> FilePath -> FilePath -> IO ()
run fileList baselinePath reportPath = do
  paths<-sort . lines <$> readFile fileList
  baselineBytes<-BL.readFile baselinePath
  baseline<-case eitherDecode baselineBytes of
    Left problem->fail problem
    Right rows->do
      let indexed=M.fromList [(textField "path" row,row) | row<-(rows::[Value])]
      if M.size indexed/=length rows then fail "duplicate path in frozen legacy baseline" else pure indexed
  if M.keys baseline/=paths then fail "frozen legacy baseline and corpus paths differ; review an explicit baseline extension" else pure ()
  catalogBytes <- BL.readFile "tests/conformance/catalog.json"
  catalog <- either fail pure (eitherDecode catalogBytes :: Either String Value)
  let syntaxPrograms = case field "syntaxMigrationPrograms" catalog of
        Array entries -> M.fromList [(textField "file" item,()) | item <- V.toList entries]
        _ -> M.empty
  rows<-forM paths $ \path -> do
    bytes<-B.readFile path
    let ident=DocumentId (WorkspaceId "syntax-parity") path
        locator=VirtualLocator path
        snapshot=mkDocumentSnapshot ident (DocumentRevision 1) locator RoleProjectModule ReplSnapshot bytes
        owner=SourceOwnership (PackageId "corpus") (SourceRootId "sources") path Nothing
        planned=PlannedDocument ident (DocumentRevision 1) locator RoleProjectModule owner
        request=defaultCompilationRequest {requestRoots=[DocumentRoot ident]}
    published<-case publishCompilationInputs request (ProjectInputPlan [planned] [] Nothing) [snapshot] [] of
      Left problems->fail (show problems)
      Right inputs->pure inputs
    legacyStarted<-getMonotonicTimeNSec
    (legacyStatus,legacyDetail)<-case TE.decodeUtf8' bytes of
      Left problem->pure ("decode-error",show problem)
      Right source->do
        (parsed,_)<-runIntStateResult (parseWholeFile source path) emptyIntState
        let detail=either show show parsed
        _<-evaluate (length detail)
        pure (either (const "rejected") (const "accepted") parsed,detail)
    legacyFinished<-getMonotonicTimeNSec
    control<-newSyntaxControl defaultSyntaxLimits (pure False)
    performGC
    before<-stats
    started<-getMonotonicTimeNSec
    (artifact,_)<-runIntStateResult (compileDocumentSyntax published ident RecoveringEditor ModuleEntry control) emptyIntState
    _ <- evaluate artifact
    finished<-getMonotonicTimeNSec
    performGC
    after<-stats
    work<-readSyntaxWork control
    let (status,tree,diagnostics,violations)=case artifact of
          CheckedSyntax checked->("complete",Just (strictSyntaxTree checked),[],[])
          RecoveredSyntax recovered->("recovered",Just recovered,map syntaxDiagnosticValue (treeDiagnostics recovered),[])
          InvalidSyntax invalid problems->("invalid-tree",Just invalid,map syntaxDiagnosticValue (treeDiagnostics invalid),map syntaxViolationValue problems)
          StoppedSyntax stop->("stopped",Nothing,[syntaxStopValue stop],[])
          MissingSyntaxDocument _->("missing-document",Nothing,[],[])
        roundtrip=case tree of
          Nothing->False
          Just parsed->let tokens=treeTokenStream parsed in
            B.concat [fromJust (tokenBytes tokens token) | token<-V.toList (streamTokens tokens)]==bytes
        shape=maybe [] (map (show . nodeKind) . allNodes . treeRoot) tree
        lexemes=case tree of
          Nothing->[]
          Just parsed->let stream=treeTokenStream parsed in
            [object ["kind" .= show (tokenKind token),"bytes" .= byteList (fromJust (tokenBytes stream token))]
            | token<-V.toList (streamTokens stream),tokenKind token `elem` [Operator,IntegerLiteral,FloatingLiteral,CharacterLiteral,StringLiteral]]
        prior=M.lookup path baseline
        baselineSame=case prior of
          Nothing->False
          Just row->textField "result" row==legacyStatus && textField "detail" row==legacyDetail && textField "hash" row==show (hashContent bytes)
    evaluate $ force $ object
      [ "path" .= path, "contentHash" .= unContentHash (snapshotContentHash snapshot)
      , "legacyResult" .= legacyStatus, "legacyUnchanged" .= baselineSame
      , "syntaxResult" .= (status::String), "roundtrip" .= roundtrip
      , "requiredCanonicalSyntax" .= M.member path syntaxPrograms
      , "diagnostics" .= diagnostics, "violations" .= violations
      , "legacyMilliseconds" .= milliseconds legacyStarted legacyFinished
      , "syntaxMilliseconds" .= milliseconds started finished
      , "allocatedBytes" .= (after-before)
      , "work" .= object ["bytes" .= workBytes work,"tokens" .= workTokens work,"nodes" .= workNodes work,"steps" .= workSteps work,"recoveries" .= workRecoveries work]
      , "shape" .= shape, "literalAndOperatorLexemes" .= lexemes
      ]
  let count key value=length [() | row<-rows,field key row==value]
      broken=[textField "path" row | row<-rows,field "roundtrip" row/=Bool True ||
        textField "syntaxResult" row `elem` ["invalid-tree","stopped","missing-document"] || field "legacyUnchanged" row/=Bool True ||
        (field "requiredCanonicalSyntax" row==Bool True && textField "syntaxResult" row/="complete")]
      report=object ["protocol" .= ("lossless-syntax-parity-v1"::String),"entry" .= ("ModuleEntry"::String)
        ,"note" .= ("Module grammar is compared on every file, including manifest fixtures. Semantic equivalence awaits the successor HIR contract. Canonical/legacy acceptance differences remain visible."::String)
        ,"files" .= length rows,"complete" .= count "syntaxResult" (String "complete")
        ,"recovered" .= count "syntaxResult" (String "recovered"),"roundtrips" .= count "roundtrip" (Bool True)
        ,"legacyUnchanged" .= count "legacyUnchanged" (Bool True),"structuralFailures" .= broken,"rows" .= rows]
  BL.writeFile reportPath (encode report)
  putStrLn (show (length rows)++" files; "++show (count "roundtrip" (Bool True))++" exact round trips; "++
    show (count "syntaxResult" (String "complete"))++" complete; "++show (length broken)++" harness failures")
  if null broken then pure () else print broken >> exitFailure

field :: Key -> Value -> Value
field key (Object object')=KM.lookup key object' `orElse` Null
field _ _=Null
textField :: Key -> Value -> String
textField key row=case field key row of String text->T.unpack text; _->""
orElse :: Maybe a -> a -> a
orElse (Just x) _=x
orElse Nothing fallback=fallback
allNodes :: SyntaxNode -> [SyntaxNode]
allNodes node=node:concat [allNodes child | NodeChild _ child<-V.toList (nodeChildren node)]
byteList :: B.ByteString -> [Int]
byteList=map fromIntegral . B.unpack
milliseconds :: Integral a => a -> a -> Double
milliseconds start end=fromIntegral (end-start)/1000000
stats :: IO Integer
stats=do enabled<-getRTSStatsEnabled; if enabled then fromIntegral . allocated_bytes <$> getRTSStats else pure 0
