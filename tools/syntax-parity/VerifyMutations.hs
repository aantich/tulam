{-# LANGUAGE OverloadedStrings #-}
-- Standalone verifier mutation tests. Compile with -isrc in an isolated output
-- directory so private constructors never become part of the library API.
module Main where

import Compiler.Syntax.Internal
import Compiler.Syntax.Control
import Compiler.Syntax.Lex
import Compiler.Syntax.Parse
import Compiler.Syntax.Verify
import Compiler.Source.Snapshot
import Control.Monad (forM_,unless)
import qualified Data.Vector as V
import qualified Data.IntMap.Strict as IM
import System.Timeout (timeout)

main :: IO ()
main = do
  let snapshot=mkDocumentSnapshot (DocumentId (WorkspaceId "mutation") "input") (DocumentRevision 1)
        (VirtualLocator "input") RoleInteractiveCell ReplSnapshot "if True then 1 else 2"
  control<-fresh
  Right tokens<-lexSnapshot control snapshot
  SyntaxComplete tree<-parseTokens control StrictArtifact ExpressionEntry tokens
  let root=treeRoot tree
      stream=treeStream tree
      physical=streamTokens stream
      first=V.head physical
      TokenId (domain,_)=tokenId first
      changeFirst f=tree {treeStream=stream {streamTokens=physical V.// [(0,f first)]}}
      mapNodes f node=f node {nodeChildren=V.map (\child->case child of
        NodeChild role nested->NodeChild role (mapNodes f nested); other->other) (nodeChildren node)}
      alterRole node=if nodeKind node==IfExpression then node {nodeChildren=V.map (\child->case child of
        NodeChild ConditionRole nested->NodeChild ElseRole nested; other->other) (nodeChildren node)} else node
      SyntaxId (rootDomain,entry,policy,ordinal)=nodeId root
      missingId=TokenId (domain,-1)
      cycleNode=root {nodeChildren=V.singleton (NodeChild ValueRole cycleNode)}
      alterLeaf replacement node = if nodeKind node==NameReference then node {nodeKind=replacement} else node
      dag 0 = root
      dag n = let child=dag (n-1) in root
        { nodeId=SyntaxId (rootDomain,entry,policy,ordinal+n)
        , nodeChildren=V.fromList [NodeChild ValueRole child,NodeChild ValueRole child] }
      cases=
        [ ("byte gap",changeFirst (\t->t {tokenRange=ByteRange 1 2}))
        , ("foreign token identity",changeFirst (\t->t {tokenId=TokenId (SyntaxDomain (DocumentId (WorkspaceId "other") "input") (DocumentRevision 1) (snapshotContentHash snapshot),0)}))
        , ("wrong physical presence",changeFirst (\t->t {tokenPresence=Missing}))
        , ("missing EOF",tree {treeStream=stream {streamTokens=V.init physical}})
        , ("wrong root kind",tree {treeRoot=root {nodeKind=ModuleSyntax}})
        , ("reordered children",tree {treeRoot=root {nodeChildren=V.reverse (nodeChildren root)}})
        , ("invalid child role",tree {treeRoot=mapNodes alterRole root})
        , ("missing-token orphan",tree {treeMissing=IM.singleton (-1) (SyntaxToken missingId (Symbol ")") (ByteRange 0 0) Missing)})
        , ("nonzero ordinal base",tree {treeRoot=root {nodeId=SyntaxId (rootDomain,entry,policy,ordinal+100)}})
        , ("escaping interval",tree {treeRoot=root {nodeTokenEnd=V.length physical+1}})
        , ("cyclic tree",tree {treeRoot=cycleNode})
        , ("application without callee or arguments",tree {treeRoot=mapNodes (alterLeaf ApplicationExpression) root})
        , ("lambda without parameter list",tree {treeRoot=mapNodes (alterLeaf LambdaExpression) root})
        , ("function without header",tree {treeRoot=mapNodes (alterLeaf FunctionDeclaration) root})
        , ("literal disguised as name",tree {treeRoot=mapNodes (\n->if nodeKind n==LiteralExpression then n {nodeKind=NameReference} else n) root})
        , ("declaration in condition role",tree {treeRoot=mapNodes (alterLeaf TypeDeclaration) root})
        , ("shared malformed DAG remains bounded",tree {treeRoot=dag 30})
        ]
  forM_ cases $ \(label,mutated)->do
    gateControl<-fresh
    result<-timeout 1000000 (verifySyntaxStructure gateControl snapshot mutated)
    case result of
      Just (Right problems) | not (null problems)->putStrLn ("PASS "++label)
      _->fail ("mutation was accepted, cancelled, or hung: "++label)
  putStrLn (show (length cases)++" malformed tree mutations rejected")

fresh :: IO SyntaxControl
fresh=newSyntaxControl defaultSyntaxLimits (pure False)
