{-# LANGUAGE OverloadedStrings #-}
module SyntaxSpec (syntaxTests) where

import Test.Hspec
import Compiler.Source.Snapshot
import Compiler.Syntax.Control
import Compiler.Syntax.Diagnostic
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Compiler.Syntax.Lex
import Compiler.Syntax.Parse
import Compiler.Syntax.Token
import Compiler.Syntax.Tree
import Compiler.Syntax.Verify
import Compiler.Stage
import Control.Monad (forM_)
import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (evaluate)
import Data.IORef
import Data.Either (isLeft)
import Data.List (nub, isInfixOf)
import Data.Maybe (fromJust)
import qualified Data.ByteString as B
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import System.Timeout (timeout)

syntaxTests :: Spec
syntaxTests = describe "lossless syntax boundary" $ do
  it "keeps exact UTF-8 bytes, CRLF, comments, trailing trivia and EOF" $ do
    let bytes=TE.encodeUtf8 "/// α\r\nfunction f(x:Int) = \"🙂\\u{1F642}\"; /* end */\r\n"
        source=snapshot 1 bytes
    control<-freshControl
    Right tokens<-lexSnapshot control source
    B.concat (map (fromJust . tokenBytes tokens) (V.toList (streamTokens tokens))) `shouldBe` bytes
    mapM_ (\kind -> map tokenKind (V.toList (streamTokens tokens)) `shouldContain` [kind]) [DocumentationComment,Whitespace,BlockComment,EndOfFile]
    result<-parseTokens control StrictArtifact ModuleEntry tokens
    expectStrict source control result

  it "keeps contextual words and non-keywords available as identifiers" $ do
    control<-freshControl
    Right tokens<-lexSnapshot control (snapshot 1 "on with resume return finally record realm runOn runAt marshal portable policy lazy force")
    filter (not . isTrivia) (map tokenKind (V.toList (streamTokens tokens))) `shouldBe` replicate 14 Identifier++[EndOfFile]

  it "does not nest block comments" $ do
    control<-freshControl
    Right tokens<-lexSnapshot control (snapshot 1 "/* outer /* text */ value answer=1;")
    tokenKind (V.head (streamTokens tokens)) `shouldBe` BlockComment
    map tokenKind (V.toList (streamTokens tokens)) `shouldContain` [Keyword "value"]

  it "rejects every invalid escape/scalar and accepts the closed escape set" $ do
    forM_ ["\"\\q\"","\"\\u{}\"","\"\\u{D800}\"","\"\\u{110000}\"","\"\\u{0000000}\"","'ab'","''","\"line\nend\""] $ \source -> do
      control<-freshControl
      Right tokens<-lexSnapshot control (snapshot 1 source)
      streamDiagnostics tokens `shouldSatisfy` (not . null)
    forM_ ["'🙂'","'\\u{10FFFF}'","\"\\\\\\\"\\'\\0\\n\\r\\t\\u{41}\""] $ \source -> do
      control<-freshControl
      Right tokens<-lexSnapshot control (snapshot 1 source)
      streamDiagnostics tokens `shouldBe` []

  it "retains invalid UTF-8 bytes and refuses a strict capability" $ do
    let source=snapshot 1 (B.pack [0x76,0x61,0x6c,0x75,0x65,0x20,0xff,0x3b])
    control<-freshControl
    Right tokens<-lexSnapshot control source
    map syntaxDiagnosticCode (streamDiagnostics tokens) `shouldContain` ["TLC-SOURCE-0013"]
    B.concat (map (fromJust . tokenBytes tokens) (V.toList (streamTokens tokens))) `shouldBe` snapshotBytes source
    SyntaxRecovered tree<-parseTokens control RecoveringEditor ModuleEntry tokens
    verified<-verifyStrictSyntax control source tree
    verified `shouldSatisfy` either (const False) isLeft

  forM_ grammarCases $ \(label,entry,text) -> it ("preserves "++label++" with one strict/recovering grammar") $ do
    let source=snapshot 7 (TE.encodeUtf8 (T.pack text))
    strictControl<-freshControl
    Right tokens<-lexSnapshot strictControl source
    strictResult<-parseTokens strictControl StrictArtifact entry tokens
    expectStrict source strictControl strictResult
    recoveringControl<-freshControl
    recoveringResult<-parseTokens recoveringControl RecoveringEditor entry tokens
    recoveringResult `shouldBe` strictResult

  it "rejects empty required blocks and incomplete extern headers" $ do
    forM_ ["effect Empty = {};", "handler Empty:Console = {};",
           "repr Nat as Int where {};", "algebra A(a:Type) = { derive {} };",
           "function empty() = let {} in 1;", "target native { extern function missing() };",
           "action (+)() = { Unit };", "target native { extern function missing():Int };"] $ \text -> do
      control <- freshControl
      let source = snapshot 1 text
      Right tokens <- lexSnapshot control source
      parsed <- parseTokens control StrictArtifact ModuleEntry tokens
      case parsed of
        SyntaxRecovered tree -> verifyStrictSyntax control source tree `shouldReturnSatisfy` either (const False) isLeft
        other -> expectationFailure (show text ++ ": " ++ show other)

  it "checks independent list/vector literal pattern source programs" $ do
    forM_ ["tests/syntax/programs/S01_ListLiteralPatterns.tl", "tests/syntax/programs/S02_VectorLiteralPatterns.tl"] $ \path -> do
      bytes <- B.readFile path
      tree <- checked ModuleEntry bytes
      let kinds = map nodeKind (nodes (treeRoot tree))
      kinds `shouldContain` [MatchArm]
      kinds `shouldSatisfy` any (`elem` [ListExpression,VectorExpression])

  it "keeps valid declarations around malformed separators at each list owner" $ do
    forM_ [ ("value prior=0; value broken=1,2; function intact()=2;", 1, 2, 0)
          , ("algebra A(a:Type) = { value first=1,2; function intact():Int=2 }; function after()=3;", 2, 1, 0)
          , ("function f()=let { x=1,2; function intact()=2 } in intact(); function after()=3;", 2, 0, 2)
          ] $ \(text,functions,values,locals) -> do
      control <- freshControl
      let source = snapshot 1 text
      Right tokens <- lexSnapshot control source
      SyntaxRecovered tree <- parseTokens control RecoveringEditor ModuleEntry tokens
      verifySyntaxStructure control source tree `shouldReturn` Right []
      let kinds = map nodeKind (nodes (treeRoot tree))
          count kind = length (filter (==kind) kinds)
      (count FunctionDeclaration,count ValueDeclaration,count LocalBinding)
        `shouldBe` (functions,values,locals)
      B.concat [fromJust (tokenBytes tokens token) | token <- V.toList (streamTokens tokens)] `shouldBe` text

  it "honors cancellation throughout verification and never seals cancelled work" $ do
    tree <- checked ExpressionEntry ("1" <> B.concat (replicate 30000 "+1"))
    cancelled <- newIORef False
    control <- newSyntaxControl defaultSyntaxLimits (readIORef cancelled)
    _ <- forkIO (threadDelay 1000 >> writeIORef cancelled True)
    result <- timeout 50000 (verifyStrictSyntax control (treeSnapshot tree) tree)
    result `shouldBe` Just (Left SyntaxCancelled)

  it "returns an already verified outcome without deferred whole-tree checks" $ do
    let bytes = "1" <> B.concat (replicate 30000 "+1")
        source = snapshot 1 bytes
    control <- freshControl
    Right tokens <- lexSnapshot control source
    SyntaxComplete tree <- parseTokens control StrictArtifact ExpressionEntry tokens
    Right result <- verifyStrictSyntax control source tree
    forced <- timeout 50000 (evaluate (either (const False) (const True) result))
    forced `shouldBe` Just True

  it "retains one flat operator chain without consulting fixity" $ do
    tree<-checked ExpressionEntry "a + b * c ++ d"
    let chains=filter ((==InfixChain) . nodeKind) (nodes (treeRoot tree))
    length chains `shouldBe` 1
    map childRole (V.toList (nodeChildren (head chains))) `shouldContain` [ValueRole,OperatorRole]
    let operands=[n | NodeChild ValueRole n<-V.toList (nodeChildren (head chains))]
    length operands `shouldBe` 4

  it "retains flat telescope fields and explicit nested tuple structure" $ do
    tree<-checked ExpressionEntry "{a,{b,c},d}"
    let tuples=filter ((==TupleExpression) . nodeKind) (nodes (treeRoot tree))
    map (length . filter isNode . V.toList . nodeChildren) tuples `shouldBe` [3,2]

  it "binds every identity and lookup to its exact revision" $ do
    first<-checked ExpressionEntry "x + 1"
    control<-freshControl
    let secondSource=snapshot 2 "x + 1"
    Right tokens<-lexSnapshot control secondSource
    SyntaxComplete second<-parseTokens control StrictArtifact ExpressionEntry tokens
    nodeId (treeRoot first) `shouldNotBe` nodeId (treeRoot second)
    findNode second (nodeId (treeRoot first)) `shouldBe` Nothing
    verifySyntaxStructure control secondSource first `shouldReturnSatisfy` either (const False) (not . null)
    let token=V.head (streamTokens (treeTokenStream first))
    tokenBytes (treeTokenStream second) token `shouldBe` Nothing

  it "provides parent and source-position views without mutable tree state" $ do
    tree<-checked ExpressionEntry "{1,2}"
    let descendants=nodes (treeRoot tree)
    length (nub (map nodeId descendants)) `shouldBe` length descendants
    let child=last descendants
    parentOf tree (nodeId child) `shouldSatisfy` maybe False (const True)
    syntaxAtByte tree 1 `shouldSatisfy` maybe False ((==LiteralExpression) . nodeKind)
    syntaxAtByte tree 99 `shouldBe` Nothing
    syntaxAtByte tree 2 `shouldSatisfy` maybe False ((==TupleExpression) . nodeKind)

  it "keeps differing recovery-policy trees in separate identity domains" $ do
    let source = snapshot 1 "function broken(x:Int = 1; function intact()=2;"
    strictControl <- freshControl
    Right tokens <- lexSnapshot strictControl source
    SyntaxRecovered strict <- parseTokens strictControl StrictArtifact ModuleEntry tokens
    recoveryControl <- freshControl
    SyntaxRecovered recovered <- parseTokens recoveryControl RecoveringEditor ModuleEntry tokens
    let strictIds = map nodeId (nodes (treeRoot strict))
        recoveryIds = map nodeId (nodes (treeRoot recovered))
    filter (`elem` strictIds) recoveryIds `shouldBe` []

  it "preserves later declarations and records bounded recovery actions" $ do
    let source=snapshot 1 "function broken(x:Int = 1; function intact() = 2;"
    control<-freshControl
    Right tokens<-lexSnapshot control source
    SyntaxRecovered tree<-parseTokens control RecoveringEditor ModuleEntry tokens
    let declarations=[n | n<-nodes (treeRoot tree), nodeKind n==FunctionDeclaration]
    length declarations `shouldBe` 1
    verifySyntaxStructure control source tree `shouldReturn` Right []
    verifyStrictSyntax control source tree `shouldReturnSatisfy` either (const False) isLeft
    map syntaxDiagnosticRecovery (treeDiagnostics tree) `shouldSatisfy` any isSkipped

  it "represents a missing delimiter explicitly and never seals it" $ do
    let source=snapshot 1 "function broken(x:Int):Int = (x+1 /* gap */ ; function intact()=2;"
    control<-freshControl
    Right tokens<-lexSnapshot control source
    SyntaxRecovered tree<-parseTokens control RecoveringEditor ModuleEntry tokens
    map syntaxDiagnosticRecovery (treeDiagnostics tree) `shouldSatisfy` any isInsertion
    let inserted = [ident | diagnostic <- treeDiagnostics tree, InsertedToken ident <- [syntaxDiagnosticRecovery diagnostic]]
        ownsInsertion node = any (\child -> case child of TokenChild _ ident -> ident `elem` inserted; _ -> False) (V.toList (nodeChildren node))
    filter ownsInsertion (nodes (treeRoot tree)) `shouldSatisfy` any ((==ParenthesizedExpression) . nodeKind)
    verifySyntaxStructure control source tree `shouldReturn` Right []
    verifyStrictSyntax control source tree `shouldReturnSatisfy` either (const False) isLeft

  it "terminates deterministic insert/delete/replace edits without losing bytes" $ do
    let original="function f(x:Int):Int = x+1; function g() = 2;"
        edits=[B.take i original<>replacement<>B.drop (i+removed) original |
          i<-[0..B.length original], (removed,replacement)<-[(0,"{"),(0,")"),(1,""),(1,"\255")]]
    result<-timeout 5000000 $ forM_ edits $ \bytes -> do
      control<-freshControl
      let source=snapshot 1 bytes
      Right tokens<-lexSnapshot control source
      parsed<-parseTokens control RecoveringEditor ModuleEntry tokens
      case parsed of
        SyntaxStopped _ -> pure ()
        _ -> do
          let tree=case parsed of SyntaxComplete t->t; SyntaxRecovered t->t
          violations <- verifySyntaxStructure control source tree
          unlessSyntaxClean bytes violations
          B.concat (map (fromJust . tokenBytes tokens) (V.toList (streamTokens tokens))) `shouldBe` bytes
    result `shouldSatisfy` maybe False (const True)

  it "honors cancellation before work and inside a long token" $ do
    cancelled<-newIORef True
    control<-newSyntaxControl defaultSyntaxLimits (readIORef cancelled)
    lexSnapshot control (snapshot 1 "value x=1;") `shouldReturn` Left SyntaxCancelled
    writeIORef cancelled False
    second<-newSyntaxControl defaultSyntaxLimits (readIORef cancelled)
    let source=snapshot 1 ("/*"<>B.replicate 4000000 97<>"*/")
    _<-evaluate (snapshotContentHash source)
    _<-forkIO (threadDelay 1000 >> writeIORef cancelled True)
    result<-timeout 50000 (lexSnapshot second source)
    result `shouldBe` Just (Left SyntaxCancelled)

  it "reports explicit resource limits instead of a successful partial parse" $ do
    limited<-newSyntaxControl (defaultSyntaxLimits {syntaxTokenLimit=2}) (pure False)
    lexSnapshot limited (snapshot 1 "x + y") `shouldReturn` Left (SyntaxResourceLimit "tokens" 2)
    limitedDepth<-newSyntaxControl (defaultSyntaxLimits {syntaxDepthLimit=16}) (pure False)
    Right tokens<-lexSnapshot limitedDepth (snapshot 1 (TE.encodeUtf8 (T.pack (concat (replicate 100 "Int -> ")++"Int"))))
    parseTokens limitedDepth StrictArtifact TypeEntry tokens `shouldReturn` SyntaxStopped (SyntaxResourceLimit "nesting depth" 16)

  it "bounds malformed comment diagnostics while scanning the token" $ do
    control <- newSyntaxControl (defaultSyntaxLimits {syntaxRecoveryLimit=4}) (pure False)
    result <- timeout 50000 (lexSnapshot control (snapshot 1 ("/*" <> B.replicate 100000 255 <> "*/")))
    result `shouldBe` Just (Left (SyntaxResourceLimit "recovery" 4))

  it "distinguishes constructor syntax from updating a lowercase value" $ do
    constructed <- checked ExpressionEntry "Point { x=1 }"
    updated <- checked ExpressionEntry "point { x=1 }"
    map nodeKind (nodes (treeRoot constructed)) `shouldContain` [ConstructionExpression]
    map nodeKind (nodes (treeRoot updated)) `shouldContain` [UpdateExpression]

  it "serializes exact revision-bound syntax diagnostics at their registered owner" $ do
    control <- freshControl
    Right tokens <- lexSnapshot control (snapshot 8 (B.pack [255]))
    let diagnostic = head (streamDiagnostics tokens)
    case syntaxDiagnosticValue diagnostic of
      Aeson.Object fields -> do
        KeyMap.lookup "code" fields `shouldBe` Just (Aeson.String "TLC-SOURCE-0013")
        KeyMap.lookup "stage" fields `shouldBe` Just (Aeson.String "input")
        KeyMap.lookup "span" fields `shouldSatisfy` maybe False (const True)
      _ -> expectationFailure "expected structured diagnostic object"

  it "registers actual syntax dependencies and forbids semantic imports" $ do
    fmap operationPredecessors (lookupPass (PassId "syntax.lex")) `shouldBe` Just [PassId "input.publish"]
    fmap operationPredecessors (lookupPass (PassId "syntax.parse")) `shouldBe` Just [PassId "syntax.lex"]
    fmap operationPredecessors (lookupPass (PassId "syntax.verify")) `shouldBe` Just [PassId "syntax.parse"]
    forM_ ["Internal","Control","Token","Tree","Lex","Parse","Verify"] $ \name -> do
      source<-readFile ("src/Compiler/Syntax/"++name++".hs")
      let imports=filter (isInfixOf "import ") (lines source)
      forM_ ["import Surface","import State","import TypeCheck","import Pipeline","import Backends.","import Compiler.RuntimeCore"] $ \forbidden ->
        imports `shouldSatisfy` all (not . isInfixOf forbidden)

freshControl :: IO SyntaxControl
freshControl=newSyntaxControl defaultSyntaxLimits (pure False)
snapshot :: Int -> B.ByteString -> DocumentSnapshot
snapshot revision=mkDocumentSnapshot (DocumentId (WorkspaceId "syntax-test") "input")
  (DocumentRevision revision) (VirtualLocator "input") RoleInteractiveCell ReplSnapshot
expectStrict :: DocumentSnapshot -> SyntaxControl -> ParseResult -> Expectation
expectStrict source control result=case result of
  SyntaxComplete tree -> do
    verified<-verifyStrictSyntax control source tree
    verified `shouldSatisfy` either (const False) (either (const False) (const True))
  SyntaxRecovered tree -> expectationFailure (show (treeDiagnostics tree))
  SyntaxStopped stop -> expectationFailure (show stop)
checked :: SyntaxEntry -> B.ByteString -> IO SyntaxTree
checked entry bytes=do
  control<-freshControl
  let source=snapshot 1 bytes
  Right tokens<-lexSnapshot control source
  result<-parseTokens control StrictArtifact entry tokens
  expectStrict source control result
  case result of SyntaxComplete tree->pure tree; _->fail "expected strict syntax"
nodes :: SyntaxNode -> [SyntaxNode]
nodes root=root:concat [nodes n | NodeChild _ n<-V.toList (nodeChildren root)]
childRole :: SyntaxChild -> ChildRole
childRole (NodeChild role _)=role
childRole (TokenChild role _)=role
isNode :: SyntaxChild -> Bool
isNode NodeChild{}=True
isNode _=False
isSkipped :: RecoveryAction -> Bool
isSkipped SkippedTokens{}=True
isSkipped _=False
isInsertion :: RecoveryAction -> Bool
isInsertion InsertedToken{}=True
isInsertion _=False
shouldReturnSatisfy :: Show a => IO a -> (a->Bool) -> Expectation
shouldReturnSatisfy action predicate=action >>= (`shouldSatisfy` predicate)

grammarCases :: [(String,SyntaxEntry,String)]
grammarCases =
  [ ("module headers and filters",ModuleEntry,"module Math.Matrix; import Core; import Math.Algebra (Field,zero); open Core; export (Matrix,multiply); default target compute; type Matrix;")
  , ("sum constructors, spread and GADT results",ModuleEntry,"type Vec(a:Type,n:Nat) = VNil : Vec(a,Z) + VCons * head:a * tail:Vec(a,n) : Vec(a,Succ(n)) deriving Eq,Show; type Point = x:Int * y:Int; type Point3D = ..Point * z:Int;")
  , ("computed data and opaque declarations",ModuleEntry,"type Generated(a:Type) = schema(dataCode(reflect(Source(a)))); opaque type Hidden = Int; private value answer:Int=42; primitive Int;")
  , ("implicit parameters, constraints and placement",ModuleEntry,"function maximum[a:Type](xs:c(a)):Maybe(a) requires Foldable(c),Ord(a) on compute = intrinsic;")
  , ("algebra declarations, laws and derivation",ModuleEntry,"algebra Eq(a:Type) = { function (==)(x:a,y:a):Bool; law reflexive(x:a) = x === x; derive { function (==)(x:a,y:a) = True } }; instance Eq(Int) as machine = intrinsic;")
  , ("repr declarations and invariants",ModuleEntry,"repr Nat as Int default where { function toRepr(x:Nat):Int = 0; function fromRepr(x:Int):Nat=Z; invariant(x:Int)=x >= 0 };")
  , ("effect declarations and contextual handler clauses",ModuleEntry,"effect State(s:Type) requires Resumption(Many) = { function get():s }; handler Local(initial:s):State(s) = { let cell=initial; return(item)=item; finally()=Unit; function get()=cell };")
  , ("classes and method modifiers",ModuleEntry,"abstract class Animal(name:String) = { function speak():String }; sealed class Dog(name:String) extends Animal(name) implements Show(Dog) = { override final function speak():String=name };")
  , ("target blocks and extern headers",ModuleEntry,"target dotnet { extern function writeLine(text:String):Unit; function write(text:String):Unit=intrinsic; };")
  , ("fixity declarations as source data",ModuleEntry,"infixl 6 (+); infixr 5 (++); infix 4 (==);")
  , ("dependent n-ary products",TypeEntry,"forall (a:Type)(n:Nat). (x:a) * Vec(a,n) * a")
  , ("value projections in dependent types",TypeEntry,"PropEq(Nat,packet.n,packet.n)")
  , ("Unicode quantifiers",TypeEntry,"∀ (a:Type). ∃ (b:Type). {a,b}")
  , ("existentials and open records",TypeEntry,"exists (a:Type). { item:a, display:a -> String, ..r }")
  , ("positional type telescopes",TypeEntry,"{Int, Bool, {String, Char}}")
  , ("arrows, universes and effect rows",TypeEntry,"(a:Type12) -> Eff { left:State(a), right:Console | e } a")
  , ("anonymous functions and canonical patterns",ExpressionEntry,"fn(xs) = match | Nil -> 0 | Cons * head * tail -> head")
  , ("literal list patterns",ExpressionEntry,"match xs | [] -> 0 | [1,2] -> 12 | _ -> 99")
  , ("literal vectors in tuple patterns",ExpressionEntry,"match input | {<1,2>,3} -> 4 | _ -> 0")
  , ("named patterns and nested tuple patterns",ExpressionEntry,"match point | Point { x = px, y = py } -> {px,py}")
  , ("flat handler installations",ExpressionEntry,"handle action { x <- get(); put(x+1) } with { state = Local(0), console = Silent }")
  , ("let blocks and sequential functions",ExpressionEntry,"let { x=1; function double(n:Int):Int=n*2; y=double(x) } in x+y")
  , ("unpack and record projection",ExpressionEntry,"unpack item as (a,x) in x.display(x.item)")
  , ("constructor application and postfix calls",ExpressionEntry,"Point { x=1, y=2 }.move(3).x")
  , ("lists and vectors",ExpressionEntry,"{[1,2,3],<1.0,2.0>,{1,{2,3}}}")
  , ("casts followed by annotations",ExpressionEntry,"(x as Int) : Int")
  , ("explicit lazy expressions and parameters",ExpressionEntry,"fn(~xs:List(Int)) = ~xs")
  , ("contextual words as operands",ExpressionEntry,"handle with with handlerValue")
  , ("contextual words in type positions",ModuleEntry,"function f(x:on):on = x;")
  , ("action declarations",ModuleEntry,"action main():Eff { console:Console } Unit requires Show(Int) on compute = { x=1; putStrLn(show(x)); };")
  ]

unlessSyntaxClean :: B.ByteString -> Either SyntaxStop [SyntaxViolation] -> Expectation
unlessSyntaxClean bytes result = if result == Right [] then pure () else expectationFailure (show bytes ++ ": " ++ show result)
