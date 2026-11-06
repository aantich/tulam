{-# LANGUAGE BangPatterns #-}
module Compiler.Syntax.Verify
  ( StrictSyntax, strictSyntaxTree
  , SyntaxViolation(..), verifySyntaxStructure, verifyStrictSyntax
  ) where

import Compiler.Syntax.Internal
import Compiler.Syntax.Control
import Compiler.Syntax.Schema
import Compiler.Source.Snapshot
import Compiler.Syntax.Tree (lookupToken)
import Control.Exception (try, evaluate)
import Control.Monad (when, unless)
import Control.Monad.State.Strict
import qualified Data.ByteString as B
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Vector as V
import qualified Data.Sequence as Seq

newtype StrictSyntax = StrictSyntax SyntaxTree deriving (Show, Eq)
strictSyntaxTree :: StrictSyntax -> SyntaxTree
strictSyntaxTree (StrictSyntax tree) = tree

data SyntaxViolation = SyntaxViolation
  { violationInvariant :: String, violationRange :: Maybe ByteRange
  } deriving (Show, Eq)

data Verification = Verification
  { seenNodes :: !(IM.IntMap (Int,Int))
  , seenPhysical :: !IS.IntSet
  , seenMissing :: !(IM.IntMap Int)
  , nextOrdinal :: !Int
  , violations :: !(Seq.Seq SyntaxViolation)
  }
type Check = StateT Verification IO

-- Verification is eager inside this IO boundary. In particular, no lazy error
-- predicates or reference-set traversal can run after timing/cancellation ends.
verifyStrictSyntax :: SyntaxControl -> DocumentSnapshot -> SyntaxTree
                   -> IO (Either SyntaxStop (Either [SyntaxViolation] StrictSyntax))
verifyStrictSyntax control snapshot tree = try $ do
  problems <- verifyAll control snapshot tree True
  checkpoint control GrammarWork 0
  case problems of
    [] -> evaluate (Right (StrictSyntax tree))
    _ -> evaluate (Left problems)

verifySyntaxStructure :: SyntaxControl -> DocumentSnapshot -> SyntaxTree
                      -> IO (Either SyntaxStop [SyntaxViolation])
verifySyntaxStructure control snapshot tree = try (verifyAll control snapshot tree False)

verifyAll :: SyntaxControl -> DocumentSnapshot -> SyntaxTree -> Bool -> IO [SyntaxViolation]
verifyAll control snapshot tree strict = do
  checkpoint control GrammarWork 0
  final <- execStateT checks (Verification IM.empty IS.empty IM.empty 0 Seq.empty)
  -- Materialize the complete result spine here, polling during large failures.
  let finish !index remaining = case Seq.viewl remaining of
        Seq.EmptyL -> pure []
        problem Seq.:< rest -> do
          when (index `mod` 256==0) (checkpoint control GrammarWork 1)
          tailProblems <- finish (index+1) rest
          let !result = problem:tailProblems
          pure result
  result <- finish 0 (violations final)
  checkpoint control GrammarWork 0
  pure result
  where
    tokens = streamTokens (treeStream tree)
    domain = domainOf snapshot
    size = B.length (snapshotBytes snapshot)
    SyntaxId (_,_,rootPolicy,_) = nodeId (treeRoot tree)
    tick :: Check ()
    tick = liftIO (checkpoint control GrammarWork 1)
    check :: Bool -> String -> Maybe ByteRange -> Check ()
    check condition message range = when condition $ do
      let !problem = SyntaxViolation message range
      modify' (\s -> s {violations=violations s Seq.|> problem})
    checks = do
      check (domainOf (streamSnapshot (treeStream tree))/=domain)
        "snapshot identity/revision/content mismatch" Nothing
      check (nodeTokenStart (treeRoot tree)/=0 || nodeTokenEnd (treeRoot tree)/=V.length tokens)
        "root does not cover the complete token stream" Nothing
      check (nodeKind (treeRoot tree)/=rootKind (treeEntry tree)) "entry point and root kind disagree" Nothing
      checkTokens 0 0
      walk 0 (treeRoot tree)
      physical <- gets seenPhysical
      missing <- gets seenMissing
      check (IS.size physical/=V.length tokens || IM.keysSet missing/=IM.keysSet (treeMissing tree))
        "unreferenced physical or missing token" Nothing
      mapM_ checkMissing (IM.toList (treeMissing tree))
      mapM_ checkDiagnostic (treeDiagnostics tree)
      when strict $ do
        check (not (null (treeDiagnostics tree))) "strict syntax contains diagnostics" Nothing
        check (not (null (streamDiagnostics (treeStream tree)))) "strict syntax contains lexical diagnostics" Nothing
        check (not (IM.null (treeMissing tree))) "strict syntax contains missing tokens" Nothing
      tick
    checkTokens !ordinal !offset
      | ordinal==V.length tokens = do
          check (offset/=size) "physical tokens do not cover every source byte" Nothing
          check (V.null tokens) "missing end-of-file token" Nothing
      | otherwise = do
          when (ordinal `mod` 256==0) tick
          let token=tokens V.! ordinal
              range@(ByteRange start end)=tokenRange token
              eof=tokenKind token==EndOfFile
          check (tokenId token/=TokenId (domain,ordinal) || tokenPresence token/=Physical)
            "invalid physical token identity/presence" (Just range)
          check (start/=offset || end<start || end>size || (end==start && not eof))
            "token ranges must partition the source in order" (Just range)
          check ((eof && (ordinal/=V.length tokens-1 || start/=size || end/=size)) ||
            (ordinal==V.length tokens-1 && not eof)) "EOF must be the final zero-width token at the source end" (Just range)
          when strict $ check (tokenKind token==InvalidToken) "strict syntax contains invalid lexical tokens" (Just range)
          checkTokens (ordinal+1) end
    walk :: Int -> SyntaxNode -> Check ()
    walk !depth current = do
      liftIO $ withinDepth control depth
      tick
      let SyntaxId (actualDomain,entry,policy,ordinal)=nodeId current
          start=nodeTokenStart current; end=nodeTokenEnd current
      check (actualDomain/=domain || entry/=treeEntry tree || policy/=rootPolicy)
        "syntax identity belongs to another revision, entry point or policy" Nothing
      check (start<0 || end<start || end>V.length tokens) "node interval is outside its token stream" Nothing
      seen <- gets (IM.member ordinal . seenNodes)
      if seen then check True "cyclic or duplicate syntax node identity" Nothing else do
        modify' (\s -> s {seenNodes=IM.insert ordinal (start,end) (seenNodes s)})
        check (nodeKind current==ErrorSyntax && null (treeDiagnostics tree)) "error node has no diagnostic" Nothing
        (!position,!shape,!count,!alternating,!damaged,!first,!lastToken,!directCount) <-
          children current depth 0 start (initialShape (nodeKind current)) 0 True False Nothing Nothing 0
        check (position/=end) "node children do not cover their parent interval" Nothing
        unless damaged $ do
          let shapeValid = if nodeKind current==InfixChain then count>=3 && odd count && alternating else finishShape shape
          check (not shapeValid) "required grammatical child roles or kinds are absent, reordered or duplicated" Nothing
          check (not (envelopeValid (tokenEnvelope (nodeKind current)) first lastToken directCount))
            "node token envelope disagrees with its syntax kind" Nothing
        expected <- gets nextOrdinal
        check (ordinal/=expected) "node IDs are not deterministic postorder ordinals" Nothing
        modify' (\s -> s {nextOrdinal=expected+1})
    children current depth !index !position !shape !count !alternating !damaged !first !lastToken !directCount
      | index==V.length (nodeChildren current) = pure (position,shape,count,alternating,damaged,first,lastToken,directCount)
      | otherwise = do
          when (index `mod` 256==0) tick
          case nodeChildren current V.! index of
            NodeChild role child -> do
              check (not (roleAcceptsKind role (nodeKind child))) "invalid grammatical child role or kind" Nothing
              check (nodeTokenStart child/=position || nodeTokenEnd child>nodeTokenEnd current || nodeTokenEnd child<position)
                "overlapping, reordered or escaping node child" Nothing
              walk (depth+1) child
              let !next = stepShape shape role (nodeKind child)
                  !isAlternating = alternating && role==(if even count then ValueRole else OperatorRole)
              children current depth (index+1) (nodeTokenEnd child) next (count+1) isAlternating
                (damaged || role==ErrorRole) first lastToken directCount
            TokenChild role ident -> case lookupToken tree ident of
              Nothing -> do
                check True "token reference belongs to another revision or is absent" Nothing
                children current depth (index+1) position shape count alternating damaged first lastToken directCount
              Just token -> do
                let physical=tokenPresence token==Physical
                    ordinal=tokenOrdinal ident
                when (nodeKind current==OperatorReference && not (isTrivia (tokenKind token))) $
                  check (tokenKind token `notElem` [Operator,Symbol "(",Symbol ")"])
                    "operator reference contains a non-operator token" Nothing
                check (role/=tokenRole (tokenKind token)) "token child role disagrees with its lexical category" Nothing
                if physical then do
                  check (ordinal/=position) "overlapping or reordered physical token child" Nothing
                  used <- gets (IS.member ordinal . seenPhysical)
                  check used "token is referenced more than once" Nothing
                  modify' (\s -> s {seenPhysical=IS.insert ordinal (seenPhysical s)})
                else do
                  let ByteRange a b=tokenRange token
                  check (a/=b || not (inNode current a b)) "missing token is outside its enclosing node" (Just (tokenRange token))
                  used <- gets (IM.findWithDefault 0 ordinal . seenMissing)
                  check (used/=0) "token is referenced more than once" Nothing
                  modify' (\s -> s {seenMissing=IM.insert ordinal (used+1) (seenMissing s)})
                let significant=not (isTrivia (tokenKind token)) && tokenKind token/=EndOfFile
                    first'=if significant && first==Nothing then Just token else first
                    last'=if significant then Just token else lastToken
                children current depth (index+1) (if physical then position+1 else position) shape count alternating
                  (damaged || not physical) first' last' (directCount+if significant then 1 else 0)
    checkMissing (ordinal,token) = do
      tick
      let ByteRange start end=tokenRange token
      check (ordinal>=0 || tokenId token/=TokenId (domain,ordinal) || tokenPresence token/=Missing)
        "invalid missing-token identity or presence" Nothing
      check (start/=end || start<0 || end>size) "missing token has nonempty or out-of-bounds range" (Just (tokenRange token))
      let insertions=length [() | d<-treeDiagnostics tree, syntaxDiagnosticRecovery d==InsertedToken (tokenId token)]
      check (insertions/=1) "missing token lacks exactly one insertion diagnostic" Nothing
    checkDiagnostic diagnostic = do
      tick
      let span'=syntaxDiagnosticSpan diagnostic
          ByteRange start end=documentSpanBytes span'
          SyntaxDomain doc revision _=domain
      check (documentSpanDocument span'/=doc || documentSpanRevision span'/=revision || start<0 || end<start || end>size)
        "diagnostic refers to another snapshot or invalid range" Nothing
      case syntaxDiagnosticContext diagnostic of
        Nothing -> check True "diagnostic has no valid enclosing syntax identity" Nothing
        Just (SyntaxId (actual,entry,policy,ordinal)) -> do
          enclosing <- gets (IM.lookup ordinal . seenNodes)
          check (actual/=domain || entry/=treeEntry tree || policy/=rootPolicy ||
            maybe True (\(a,b)->not (inInterval a b start end)) enclosing)
            "diagnostic has no valid enclosing syntax identity" Nothing
      case syntaxDiagnosticRecovery diagnostic of
        InsertedToken ident -> check (maybe True ((/=Missing) . tokenPresence) (lookupToken tree ident))
          "insertion diagnostic refers to no missing token" Nothing
        SkippedTokens (ByteRange a b) -> check (a<0 || b<a || b>size) "skipped recovery range is invalid" Nothing
        NoRecovery -> pure ()
    inNode current = inInterval (nodeTokenStart current) (nodeTokenEnd current)
    inInterval a b x y = case (tokens V.!? a,tokens V.!? (if a==b then a else b-1)) of
      (Just first,Just lastToken) -> byteRangeStart (tokenRange first)<=x && y<=byteRangeEnd (tokenRange lastToken)
      _ -> False
    spelling token = case tokenPresence token of
      Missing -> case tokenKind token of Symbol s->TE.encodeUtf8 (T.pack s); Keyword s->TE.encodeUtf8 (T.pack s); _->B.empty
      Physical -> let ByteRange a b=tokenRange token in B.take (b-a) (B.drop a (snapshotBytes snapshot))
    matches expected token = spelling token==TE.encodeUtf8 (T.pack expected)
    envelopeValid AnyTokens _ _ _ = True
    envelopeValid IdentifierToken first _ n = n==1 && maybe False ((==Identifier) . tokenKind) first
    envelopeValid ReferenceToken first _ n = n==1 && maybe False (\t->tokenKind t==Identifier || tokenKind t==Keyword "super") first
    envelopeValid LiteralToken first _ n = n==1 && maybe False (\t->tokenKind t `elem` [IntegerLiteral,FloatingLiteral,CharacterLiteral,StringLiteral]) first
    envelopeValid OperatorToken first lastToken n = (n==1 && maybe False ((==Operator) . tokenKind) first) ||
      (n==3 && maybe False (matches "(") first && maybe False (matches ")") lastToken)
    envelopeValid (Prefix []) first _ _ = maybe False ((==Identifier) . tokenKind) first
    envelopeValid (Prefix choices) first _ _ = maybe False (\t->any (`matches` t) choices) first
    envelopeValid (Delimited opening closing) first lastToken _ =
      maybe False (matches opening) first && maybe False (matches closing) lastToken

rootKind :: SyntaxEntry -> SyntaxKind
rootKind ModuleEntry=ModuleSyntax
rootKind DeclarationEntry=DeclarationSyntax
rootKind ExpressionEntry=ExpressionSyntax
rootKind TypeEntry=TypeSyntax
