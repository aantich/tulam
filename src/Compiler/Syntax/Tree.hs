module Compiler.Syntax.Tree
  ( SyntaxId, SyntaxEntry(..), SyntaxPolicy(..), SyntaxKind(..), ChildRole(..)
  , SyntaxTree, treeEntry, treeRoot, treeDiagnostics, treeSnapshot, treeTokenStream
  , SyntaxNode, nodeId, nodeKind, nodeChildren, nodeTokenInterval, nodeByteRange
  , SyntaxChild(..), lookupToken, findNode, parentOf, syntaxAtByte
  ) where

import Compiler.Syntax.Internal hiding (treeEntry, treeRoot, treeDiagnostics, nodeId, nodeKind, nodeChildren)
import qualified Compiler.Syntax.Internal as Internal
import Compiler.Source.Snapshot
import qualified Data.Vector as V
import qualified Data.IntMap.Strict as IM
import Data.List (find)

treeSnapshot :: SyntaxTree -> DocumentSnapshot
treeSnapshot = streamSnapshot . treeStream

treeTokenStream :: SyntaxTree -> TokenStream
treeTokenStream = treeStream

nodeTokenInterval :: SyntaxNode -> (Int, Int)
nodeTokenInterval node = (nodeTokenStart node, nodeTokenEnd node)

lookupToken :: SyntaxTree -> TokenId -> Maybe SyntaxToken
lookupToken tree ident@(TokenId (domain, ordinal))
  | domain /= domainOf (treeSnapshot tree) = Nothing
  | otherwise = do
      token <- if ordinal < 0 then IM.lookup ordinal (treeMissing tree)
        else streamTokens (treeStream tree) V.!? ordinal
      if tokenId token == ident then Just token else Nothing

nodeByteRange :: SyntaxTree -> SyntaxNode -> Maybe ByteRange
nodeByteRange tree node = do
  let SyntaxId (domain, entry, policy, _) = nodeId node
      SyntaxId (_, _, rootPolicy, _) = nodeId (treeRoot tree)
  if domain == domainOf (treeSnapshot tree) && entry == treeEntry tree && policy == rootPolicy
    then pure () else Nothing
  first <- streamTokens (treeStream tree) V.!? nodeTokenStart node
  let start = byteRangeStart (tokenRange first)
  if nodeTokenStart node == nodeTokenEnd node then pure (ByteRange start start)
    else do
      lastToken <- streamTokens (treeStream tree) V.!? (nodeTokenEnd node - 1)
      pure (ByteRange start (byteRangeEnd (tokenRange lastToken)))

findNode :: SyntaxTree -> SyntaxId -> Maybe SyntaxNode
findNode tree sought = visit (treeRoot tree)
  where
    visit node | nodeId node == sought = Just node
    visit node = firstJust [visit child | NodeChild _ child <- V.toList (nodeChildren node)]

parentOf :: SyntaxTree -> SyntaxId -> Maybe SyntaxNode
parentOf tree sought = visit (treeRoot tree)
  where
    visit node = case find ((== sought) . nodeId) children of
      Just _ -> Just node
      Nothing -> firstJust (map visit children)
      where children = [child | NodeChild _ child <- V.toList (nodeChildren node)]

syntaxAtByte :: SyntaxTree -> Int -> Maybe SyntaxNode
syntaxAtByte tree offset = visit True (treeRoot tree)
  where
    visit isRoot node = do
      ByteRange start end <- nodeByteRange tree node
      let contains = start <= offset && (offset < end ||
            (start == end && offset == start) || (isRoot && offset == end))
      if not contains then Nothing else
        case firstJust [visit False child | NodeChild _ child <- V.toList (nodeChildren node)] of
          Just child -> Just child
          Nothing -> Just node

firstJust :: [Maybe a] -> Maybe a
firstJust [] = Nothing
firstJust (Just x:_) = Just x
firstJust (Nothing:xs) = firstJust xs

treeEntry :: SyntaxTree -> SyntaxEntry
treeEntry = Internal.treeEntry
treeRoot :: SyntaxTree -> SyntaxNode
treeRoot = Internal.treeRoot
treeDiagnostics :: SyntaxTree -> [SyntaxDiagnostic]
treeDiagnostics = Internal.treeDiagnostics
nodeId :: SyntaxNode -> SyntaxId
nodeId = Internal.nodeId
nodeKind :: SyntaxNode -> SyntaxKind
nodeKind = Internal.nodeKind
nodeChildren :: SyntaxNode -> V.Vector SyntaxChild
nodeChildren = Internal.nodeChildren
