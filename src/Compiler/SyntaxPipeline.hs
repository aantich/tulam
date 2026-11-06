-- The orchestrator owns stage composition and registration. Syntax producers
-- themselves cannot access the transitional compiler environment.
module Compiler.SyntaxPipeline
  ( SyntaxArtifact(..), compileDocumentSyntax ) where

import Compiler.Input
import Compiler.Source.Snapshot
import Compiler.Stage
import Compiler.Syntax.Control
import Compiler.Syntax.Lex
import Compiler.Syntax.Parse
import Compiler.Syntax.Tree
import Compiler.Syntax.Verify
import State (IntState, runRegisteredPass)
import Control.Monad.IO.Class (liftIO)
import Control.Exception (evaluate)

data SyntaxArtifact
  = CheckedSyntax StrictSyntax
  | RecoveredSyntax SyntaxTree
  | InvalidSyntax SyntaxTree [SyntaxViolation]
  | StoppedSyntax SyntaxStop
  | MissingSyntaxDocument DocumentId
  deriving (Show, Eq)

-- The snapshot is selected from the published immutable world, never acquired
-- or reconstructed inside syntax. This is a parity/service entry point until
-- the approved successor HIR contract can consume StrictSyntax.
compileDocumentSyntax
  :: PublishedCompilationInputs -> DocumentId -> SyntaxPolicy -> SyntaxEntry
  -> SyntaxControl -> IntState SyntaxArtifact
compileDocumentSyntax inputs documentId policy entry control =
  case lookupSnapshot documentId (publishedSourceWorld inputs) of
    Nothing -> pure (MissingSyntaxDocument documentId)
    Just snapshot -> do
      lexed <- runRegisteredPass (PassId "syntax.lex") $ liftIO (lexSnapshot control snapshot)
      case lexed of
        Left stop -> pure (StoppedSyntax stop)
        Right tokens -> do
          parsed <- runRegisteredPass (PassId "syntax.parse") $ liftIO (parseTokens control policy entry tokens)
          case parsed of
            SyntaxStopped stop -> pure (StoppedSyntax stop)
            SyntaxComplete tree -> runRegisteredPass (PassId "syntax.verify") $ do
              verified <- liftIO (verifyStrictSyntax control snapshot tree)
              liftIO $ evaluate $ case verified of
                Left stop -> StoppedSyntax stop
                Right (Left problems) -> InvalidSyntax tree problems
                Right (Right strict) -> CheckedSyntax strict
            SyntaxRecovered tree -> runRegisteredPass (PassId "syntax.verify") $ do
              verified <- liftIO (verifySyntaxStructure control snapshot tree)
              liftIO $ evaluate $ case verified of
                Left stop -> StoppedSyntax stop
                Right [] -> RecoveredSyntax tree
                Right problems -> InvalidSyntax tree problems
