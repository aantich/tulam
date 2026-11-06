{-# LANGUAGE OverloadedStrings #-}
-- Data-only canonical syntax diagnostics. Byte ranges and revision identities
-- survive serialization; no renderer has to recover them from a message.
module Compiler.Syntax.Diagnostic
  ( syntaxDiagnosticValue, syntaxViolationValue, syntaxStopValue ) where

import Compiler.Syntax.Internal
import Compiler.Syntax.Control
import Compiler.Syntax.Verify (SyntaxViolation(..))
import Compiler.Source.Snapshot
import Data.Aeson

syntaxDiagnosticValue :: SyntaxDiagnostic -> Value
syntaxDiagnosticValue diagnostic = object
  [ "code" .= syntaxDiagnosticCode diagnostic
  , "stage" .= stage
  , "severity" .= ("error" :: String)
  , "category" .= ("syntax" :: String)
  , "message" .= syntaxDiagnosticMessage diagnostic
  , "span" .= spanValue (syntaxDiagnosticSpan diagnostic)
  , "expected" .= map expectedValue (syntaxDiagnosticExpected diagnostic)
  , "actual" .= show (syntaxDiagnosticActual diagnostic)
  , "recovery" .= recoveryValue (syntaxDiagnosticRecovery diagnostic)
  , "context" .= fmap syntaxIdValue (syntaxDiagnosticContext diagnostic)
  ]
  where
    stage = case syntaxDiagnosticCode diagnostic of
      "TLC-LEX-0001" -> "lexer" :: String
      "TLC-SOURCE-0013" -> "input"
      _ -> "parser"
    expectedValue (ExpectedSpelling text) = object ["spelling" .= text]
    expectedValue (ExpectedCategory category) = object ["category" .= category]
    recoveryValue NoRecovery = object ["kind" .= ("none" :: String)]
    recoveryValue (InsertedToken ident) = object ["kind" .= ("insert" :: String), "token" .= tokenIdValue ident]
    recoveryValue (SkippedTokens range) = object ["kind" .= ("skip" :: String), "range" .= rangeValue range]

syntaxViolationValue :: SyntaxViolation -> Value
syntaxViolationValue violation = object
  [ "code" .= ("TLC-SYNTAX-0001" :: String)
  , "stage" .= ("parser" :: String)
  , "severity" .= ("error" :: String)
  , "invariant" .= violationInvariant violation
  , "range" .= fmap rangeValue (violationRange violation)
  ]

syntaxStopValue :: SyntaxStop -> Value
syntaxStopValue SyntaxCancelled = object ["kind" .= ("cancelled" :: String)]
syntaxStopValue (SyntaxResourceLimit resource limit) = object
  [ "kind" .= ("resource-limit" :: String)
  , "code" .= ("TLC-SYNTAX-0002" :: String)
  , "stage" .= ("parser" :: String)
  , "severity" .= ("error" :: String)
  , "resource" .= resource, "limit" .= limit
  ]

rangeValue :: ByteRange -> Value
rangeValue (ByteRange start end) = object ["start" .= start, "end" .= end]
spanValue :: DocumentSpan -> Value
spanValue span' = object
  [ "document" .= documentValue (documentSpanDocument span')
  , "revision" .= unDocumentRevision (documentSpanRevision span')
  , "bytes" .= rangeValue (documentSpanBytes span')
  ]
documentValue :: DocumentId -> Value
documentValue ident = object
  [ "workspace" .= unWorkspaceId (documentWorkspace ident)
  , "logicalName" .= documentLogicalName ident
  ]
domainValue :: SyntaxDomain -> Value
domainValue (SyntaxDomain document revision content) = object
  [ "document" .= documentValue document, "revision" .= unDocumentRevision revision
  , "contentHash" .= unContentHash content
  ]
syntaxIdValue :: SyntaxId -> Value
syntaxIdValue (SyntaxId (domain,entry,policy,ordinal)) = object
  [ "domain" .= domainValue domain, "entry" .= show entry, "policy" .= show policy, "ordinal" .= ordinal ]
tokenIdValue :: TokenId -> Value
tokenIdValue (TokenId (domain,ordinal)) = object
  [ "domain" .= domainValue domain, "ordinal" .= ordinal ]
