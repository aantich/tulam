{-# LANGUAGE OverloadedStrings #-}
-- Construction/verification microbenchmarks, not a whole-compiler budget gate.
import Compiler.Input
import Compiler.Source.Snapshot
import Compiler.Syntax.Control
import Compiler.Syntax.Tree
import Compiler.SyntaxPipeline
import State (runIntStateResult,emptyIntState)
import Control.DeepSeq (force)
import Control.Exception (evaluate)
import Control.Monad (forM)
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Aeson
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Stats
import System.Environment (getArgs)
import System.Mem (performGC)

main :: IO ()
main = do
  [output] <- getArgs
  rows <- forM workloads $ \(label,entry,bytes) -> do
    let ident = DocumentId (WorkspaceId "syntax-benchmark") label
        locator = VirtualLocator label
        source = mkDocumentSnapshot ident (DocumentRevision 1) locator RoleInteractiveCell ReplSnapshot bytes
        ownership = SourceOwnership (PackageId "benchmark") (SourceRootId "sources") label Nothing
        plan = ProjectInputPlan [PlannedDocument ident (DocumentRevision 1) locator RoleInteractiveCell ownership] [] Nothing
        request = defaultCompilationRequest {requestRoots=[DocumentRoot ident]}
    inputs <- either (fail . show) pure (publishCompilationInputs request plan [source] [])
    _ <- evaluate (length (unContentHash (snapshotContentHash source)))
    control <- newSyntaxControl defaultSyntaxLimits (pure False)
    performGC
    before <- getRTSStats
    started <- getMonotonicTimeNSec
    (result,_) <- runIntStateResult (compileDocumentSyntax inputs ident StrictArtifact entry control) emptyIntState
    _ <- evaluate result
    finished <- getMonotonicTimeNSec
    performGC
    after <- getRTSStats
    work <- readSyntaxWork control
    let status = case result of
          CheckedSyntax _ -> "complete" :: String
          RecoveredSyntax _ -> "recovered"
          StoppedSyntax stop -> show stop
          other -> show other
    evaluate $ force $ object
      [ "workload" .= label, "result" .= status, "sourceBytes" .= B.length bytes
      , "milliseconds" .= (fromIntegral (finished-started)/1000000 :: Double)
      , "allocatedBytes" .= (allocated_bytes after-allocated_bytes before)
      , "maximumLiveBytesSoFar" .= max_live_bytes after
      , "tokens" .= workTokens work, "nodes" .= workNodes work, "steps" .= workSteps work
      ]
  BL.writeFile output (encode rows)

workloads :: [(String,SyntaxEntry,B.ByteString)]
workloads =
  [ ("small",ModuleEntry,"function add(x:Int,y:Int):Int=x+y;")
  , ("ten-thousand-declarations",ModuleEntry,utf8 (concat ["function f"++show n++"(x:Int):Int=x+1;\n" | n<-[1::Int ..10000]]))
  , ("twenty-thousand-operators",ExpressionEntry,utf8 ("1"++concat (replicate 20000 "+1")))
  , ("two-megabyte-comment",ModuleEntry,"/*"<>B.replicate (2*1024*1024) 97<>"*/")
  , ("half-megabyte-literal",ExpressionEntry,"\""<>B.replicate (512*1024) 97<>"\"")
  , ("deeply-nested-edit",ExpressionEntry,utf8 (replicate 10000 '('++"1"))
  ]
  where utf8=TE.encodeUtf8 . T.pack
