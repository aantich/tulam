module Compiler.Syntax.Token
  ( TokenId, TokenKind(..), TokenPresence(..), SyntaxToken
  , tokenId, tokenKind, tokenRange, tokenPresence
  , TokenStream, streamSnapshot, streamTokens, streamDiagnostics
  , tokenBytes, isTrivia
  , ExpectedSyntax(..), RecoveryAction(..), SyntaxDiagnostic(..)
  ) where

import Compiler.Syntax.Internal hiding (tokenId, tokenKind, tokenRange, tokenPresence, streamSnapshot, streamTokens, streamDiagnostics)
import qualified Compiler.Syntax.Internal as Internal
import qualified Data.Vector as V
import Compiler.Source.Snapshot
import qualified Data.ByteString as B

-- A foreign revision's token cannot slice this snapshot.
tokenBytes :: TokenStream -> SyntaxToken -> Maybe B.ByteString
tokenBytes stream token = case tokenId token of
  TokenId (domain, _)
    | domain == domainOf (streamSnapshot stream)
    , let ByteRange start end = tokenRange token
    , start >= 0, end >= start
    , end <= B.length (snapshotBytes (streamSnapshot stream)) ->
        Just (B.take (end - start) (B.drop start (snapshotBytes (streamSnapshot stream))))
  _ -> Nothing

-- Functions rather than exported record selectors keep construction private.
tokenId :: SyntaxToken -> TokenId
tokenId = Internal.tokenId
tokenKind :: SyntaxToken -> TokenKind
tokenKind = Internal.tokenKind
tokenRange :: SyntaxToken -> ByteRange
tokenRange = Internal.tokenRange
tokenPresence :: SyntaxToken -> TokenPresence
tokenPresence = Internal.tokenPresence
streamSnapshot :: TokenStream -> DocumentSnapshot
streamSnapshot = Internal.streamSnapshot
streamTokens :: TokenStream -> V.Vector SyntaxToken
streamTokens = Internal.streamTokens
streamDiagnostics :: TokenStream -> [SyntaxDiagnostic]
streamDiagnostics = Internal.streamDiagnostics
