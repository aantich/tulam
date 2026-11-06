{-# LANGUAGE TupleSections #-}
-- One source-shaped grammar; strict and recovering modes differ only in error
-- policy. Fixity, resolution, desugaring and type checking are later owners.
module Compiler.Syntax.Parse (ParseResult(..), parseTokens) where

import Compiler.Syntax.Internal
import Compiler.Syntax.Control
import Compiler.Source.Snapshot
import Control.Exception (try, evaluate)
import Control.Monad (when, unless, void)
import Control.Monad.Except
import Control.Monad.State.Strict
import qualified Data.ByteString as B
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import qualified Data.Vector as V
import qualified Data.IntMap.Strict as IM
import qualified Data.Set as S
import Data.Char (isUpper, isLower)
import Data.List (sortOn)
import Data.Maybe (catMaybes)

data ParseResult = SyntaxComplete SyntaxTree | SyntaxRecovered SyntaxTree | SyntaxStopped SyntaxStop
  deriving (Show, Eq)
data ParseIssue = ParseIssue [ExpectedSyntax] Int String

data ParseState = ParseState
  { psStream :: !TokenStream, psEntry :: !SyntaxEntry, psPolicy :: !SyntaxPolicy
  , psControl :: SyntaxControl, psPosition :: !Int, psDepth :: !Int
  , psMissing :: !(IM.IntMap (Int, SyntaxToken)), psOwned :: !(S.Set Int)
  , psDiagnostics :: [SyntaxDiagnostic]
  }
type P = ExceptT ParseIssue (StateT ParseState IO)

parseTokens :: SyntaxControl -> SyntaxPolicy -> SyntaxEntry -> TokenStream -> IO ParseResult
parseTokens control policy entry stream = do
  outcome <- try $ do
    let initial = ParseState stream entry policy control 0 0 IM.empty S.empty []
    (result, state) <- runStateT (runExceptT complete) initial
    case result of
      Left _ -> error "syntax entry recovery failed to produce its lossless error tree"
      Right draft -> do
        let diagnostics = streamDiagnostics stream ++ reverse (psDiagnostics state)
            identityPolicy = if null diagnostics then StrictArtifact else policy
        -- Numbering and origin attachment are real parse work, including their
        -- cancellation checks; no large pure traversal escapes this action.
        (root, (_, owners)) <- runStateT (numberNode identityPolicy 0 draft) (0, IM.empty)
        attached <- mapM (attachContext owners root) diagnostics
        checkpoint control GrammarWork 0
        evaluate (SyntaxTree stream entry root (IM.map snd (psMissing state)) attached)
  pure $ case outcome of
    Left stop -> SyntaxStopped stop
    Right tree | null (treeDiagnostics tree) -> SyntaxComplete tree
    Right tree -> SyntaxRecovered tree
  where
    rootKind = case entry of
      ModuleEntry -> ModuleSyntax
      DeclarationEntry -> DeclarationSyntax
      ExpressionEntry -> ExpressionSyntax
      TypeEntry -> TypeSyntax
    complete = catchError (node rootKind $ do
      children <- case entry of
        ModuleEntry -> moduleItems
        DeclarationEntry -> do d <- declaration; optionalToken ";"; pure [(DeclarationRole,d)]
        ExpressionEntry -> one ValueRole (expression [])
        TypeEntry -> one TypeRole (typeExpression [])
      expect "<eof>"
      pure children) $ \issue -> do
        recordIssue issue NoRecovery
        end <- gets (V.length . streamTokens . psStream)
        modify (\s -> s {psPosition=end})
        reclaimMissing 0 end
        err <- makeNode ErrorSyntax 0 end []
        makeNode rootKind 0 end [(ErrorRole,err)]
    numberNode :: SyntaxPolicy -> Int -> SyntaxNode -> StateT (Int, IM.IntMap SyntaxId) IO SyntaxNode
    numberNode identityPolicy depth current = do
      liftIO $ withinDepth control depth
      liftIO $ checkpoint control GrammarWork 1
      children <- V.mapM (numberChild identityPolicy (depth+1)) (nodeChildren current)
      (ordinal, owners) <- get
      let SyntaxId (domain, mode, _, _) = nodeId current
          ident = SyntaxId (domain, mode, identityPolicy, ordinal)
          owned = [tokenOrdinal token | TokenChild _ token <- V.toList children, tokenOrdinal token < 0]
          owners' = foldr (\token -> IM.insert token ident) owners owned
          result = current {nodeId=ident, nodeChildren=children}
      put (ordinal+1, owners')
      liftIO (evaluate result)
    numberChild identityPolicy depth (NodeChild role child) =
      NodeChild role <$> numberNode identityPolicy depth child
    numberChild _ _ token = liftIO (checkpoint control GrammarWork 1) >> pure token
    attachContext owners root diagnostic = do
      checkpoint control GrammarWork 1
      context <- case syntaxDiagnosticRecovery diagnostic of
        InsertedToken ident | Just owner <- IM.lookup (tokenOrdinal ident) owners -> pure owner
        _ -> nodeId <$> owner root
      evaluate diagnostic { syntaxDiagnosticContext = Just context }
      where
        owner current = seek 0
          where
            children = nodeChildren current
            seek index
              | index == V.length children = pure current
              | otherwise = do
                  when (index `mod` 256 == 0) (checkpoint control GrammarWork 1)
                  case children V.! index of
                    NodeChild _ child | encloses child -> owner child
                    _ -> seek (index+1)
        encloses current =
          let tokens=streamTokens stream; begin=nodeTokenStart current; end=nodeTokenEnd current
              startByte=maybe (B.length (snapshotBytes (streamSnapshot stream))) (byteRangeStart . tokenRange) (tokens V.!? begin)
              endByte=maybe startByte (byteRangeEnd . tokenRange) (tokens V.!? (end-1))
              ByteRange a b=documentSpanBytes (syntaxDiagnosticSpan diagnostic)
          in startByte <= a && b <= endByte

nested :: P a -> P a
nested action = do
  depth <- gets ((+1) . psDepth)
  control <- gets psControl
  liftIO $ withinDepth control depth
  modify (\s -> s { psDepth = depth })
  result <- action `catchError` (\problem -> modify (\s -> s { psDepth = depth-1 }) >> throwError problem)
  modify (\s -> s { psDepth = depth-1 })
  pure result

node :: SyntaxKind -> P [(ChildRole,SyntaxNode)] -> P SyntaxNode
node kind body = do
  start <- gets psPosition
  depth <- gets ((+1) . psDepth)
  control <- gets psControl
  liftIO $ withinDepth control depth
  modify (\s -> s {psDepth=depth})
  children <- body `catchError` (\problem -> modify (\s -> s {psDepth=depth-1}) >> throwError problem)
  end <- gets psPosition
  modify (\s -> s {psDepth=depth-1})
  makeNode kind start end children

makeNode :: SyntaxKind -> Int -> Int -> [(ChildRole,SyntaxNode)] -> P SyntaxNode
makeNode kind start end children = do
  state <- get
  liftIO $ checkpoint (psControl state) NodeWork 1
  let tokens=streamTokens (psStream state)
      missing=[(position,ordinal,token) | (ordinal,(position,token)) <- IM.toList (psMissing state)
        , not (S.member ordinal (psOwned state)), position >= start, position <= end]
      domain=domainOf (streamSnapshot (psStream state))
      gaps position remaining = case remaining of
        [] -> raw position end
        (role,child):rest -> raw position (nodeTokenStart child) ++ [NodeChild role child] ++ gaps (nodeTokenEnd child) rest
      raw a b
        | null missing = [TokenChild (tokenRole (tokenKind t)) (tokenId t) | i <- [a..b-1], let t=tokens V.! i]
        | otherwise = concat [at i ++ [TokenChild (tokenRole (tokenKind t)) (tokenId t) | i < b, let t=tokens V.! i] | i <- [a..b]]
      at i = [TokenChild (tokenRole (tokenKind t)) (tokenId t) | (position,_,t) <- sortOn (\(_,o,_) -> negate o) missing, position==i]
      -- Endpoint missing tokens belong to exactly one gap. Gap ranges share a
      -- boundary at child nodes, so remove duplicate references deterministically.
      uniqueTokens = snd . foldl unique (S.empty, [])
      unique (seen,acc) child@(TokenChild _ ident)
        | tokenOrdinal ident < 0 && S.member ident seen = (seen,acc)
        | otherwise = (S.insert ident seen, child:acc)
      unique (seen,acc) child = (seen,child:acc)
      assembled=if null missing then gaps start children else reverse (uniqueTokens (gaps start children))
  modify (\s -> s {psOwned=S.union (psOwned s) (S.fromList [o | (_,o,_)<-missing])})
  -- Materialize large flat child vectors here, with bounded cancellation,
  -- rather than leaving V.fromList to run during later numbering/verification.
  materialized <- V.unfoldrM (\(index,remaining) -> do
    when (index `mod` 256==0) (liftIO $ checkpoint (psControl state) GrammarWork 1)
    case remaining of
      [] -> pure Nothing
      child:rest -> do
        forced <- liftIO (evaluate child)
        pure (Just (forced,(index+1,rest)))) (0::Int,assembled)
  pure (SyntaxNode (SyntaxId (domain,psEntry state,psPolicy state,-1)) kind start end materialized)

peekAt :: Int -> P (Int,SyntaxToken,String)
peekAt distance = do
  state <- get
  liftIO $ checkpoint (psControl state) GrammarWork 1
  let tokens=streamTokens (psStream state)
      seek i n = do
        when (i `mod` 256==0) (liftIO $ checkpoint (psControl state) GrammarWork 1)
        if i >= V.length tokens then pure (V.length tokens-1, V.last tokens)
        else if isTrivia (tokenKind (tokens V.! i)) then seek (i+1) n
        else if n > 0 then seek (i+1) (n-1)
        else pure (i,tokens V.! i)
  (position,token)<-seek (psPosition state) distance
  let ByteRange begin end=tokenRange token
      text=if tokenKind token==EndOfFile then "<eof>" else T.unpack (TE.decodeUtf8With TE.lenientDecode
        (B.take (end-begin) (B.drop begin (snapshotBytes (streamSnapshot (psStream state))))))
  pure (position,token,text)

peek :: P String
peek = (\(_,_,text)->text) <$> peekAt 0
at :: String -> P Bool
at text = (== text) <$> peek
atAny :: [String] -> P Bool
atAny texts = (`elem` texts) <$> peek
consume :: P ()
consume = do (position,_,_)<-peekAt 0; modify (\s -> s {psPosition=position+1})
optionalToken :: String -> P ()
optionalToken text = at text >>= \yes -> when yes consume
failure :: [ExpectedSyntax] -> String -> P a
failure expected message = do (position,_,_)<-peekAt 0; throwError (ParseIssue expected position message)
expect :: String -> P ()
expect text = do
  yes <- at text
  if yes then consume else do
    actual <- peek
    policy <- gets psPolicy
    if policy==RecoveringEditor && text `elem` [")", "]", "}", ";", ",", "=", "->", "in", "then", "else", "with"] &&
       (actual `elem` ["<eof>", ")", "]", "}", ";", "|"] || actual `elem` declarationStarts)
      then insertMissing text else failure [ExpectedSpelling text] ("expected "++text)

insertMissing :: String -> P ()
insertMissing text = do
  state <- get
  (position,actual,_)<-peekAt 0
  liftIO $ checkpoint (psControl state) RecoveryWork 1
  let ordinal=negate (IM.size (psMissing state)+1)
      domain=domainOf (streamSnapshot (psStream state))
      offset=byteRangeStart (tokenRange actual)
      kind=if text `elem` ["in","then","else"] then Keyword text else Symbol text
      token=SyntaxToken (TokenId (domain,ordinal)) kind (ByteRange offset offset) Missing
  -- One insertion for this expected token at this input position; repetition is
  -- a grammar failure, never a loop that consumes only the recovery budget.
  if any (\(p,t)->p==position && tokenKind t==kind) (IM.elems (psMissing state))
    then failure [ExpectedSpelling text] "repeated missing token at recovery boundary"
    else do
      modify (\s -> s {psPosition=position, psMissing=IM.insert ordinal (position,token) (psMissing s)})
      recordIssue (ParseIssue [ExpectedSpelling text] position ("missing "++text)) (InsertedToken (tokenId token))

recordIssue :: ParseIssue -> RecoveryAction -> P ()
recordIssue (ParseIssue expected position message) recovery = do
  state <- get
  let snapshot=streamSnapshot (psStream state)
      token=streamTokens (psStream state) V.! min position (V.length (streamTokens (psStream state))-1)
      diagnosticRange = case recovery of
        InsertedToken _ -> let start=byteRangeStart (tokenRange token) in ByteRange start start
        _ -> tokenRange token
      diagnostic=SyntaxDiagnostic "TLC-PARSE-0001"
        (DocumentSpan (snapshotDocumentId snapshot) (snapshotRevision snapshot) diagnosticRange)
        expected (tokenKind token) message recovery Nothing
  modify (\s -> s {psDiagnostics=diagnostic:psDiagnostics s})

one :: ChildRole -> P SyntaxNode -> P [(ChildRole,SyntaxNode)]
one role parser = (:[]) . (role,) <$> parser
optionalNode :: String -> ChildRole -> P SyntaxNode -> P [(ChildRole,SyntaxNode)]
optionalNode trigger role parser = at trigger >>= \yes -> if yes then one role parser else pure []
name :: P ()
name = do (_,token,_)<-peekAt 0; if tokenKind token==Identifier then consume else failure [ExpectedCategory "identifier"] "expected identifier"
upperName :: P ()
upperName = namedCase isUpper "uppercase name"
lowerName :: P ()
lowerName = namedCase (\c -> isLower c || c=='_') "lowercase name"
namedCase :: (Char->Bool) -> String -> P ()
namedCase predicate label = do
  text <- peek
  case text of
    c:_ | predicate c -> name
    _ -> failure [ExpectedCategory label] ("expected " ++ label)
operatorName :: P SyntaxNode
operatorName = node OperatorReference $ do
  expect "("
  (_,token,_)<-peekAt 0
  unless (tokenKind token==Operator) (failure [ExpectedCategory "operator"] "expected operator name")
  consume; expect ")"; pure []
functionName :: P [(ChildRole,SyntaxNode)]
functionName = at "(" >>= \yes -> if yes then one NameRole operatorName else lowerName >> pure []

-- Blocks and separated lists own synchronization. Skipping tracks delimiter
-- depth so an inner semicolon cannot be mistaken for a later declaration.
separated :: String -> String -> Bool -> ChildRole -> P SyntaxNode -> P [(ChildRole,SyntaxNode)]
separated closing separator trailing role item = loop
  where
    loop = do
      done<-at closing
      if done then pure [] else do
        start<-gets psPosition
        parsed <- catchError item (recoverItem start)
        let result = [(if nodeKind parsed==ErrorSyntax then ErrorRole else role, parsed)]
        doneNow <- at closing
        eofNow <- at "<eof>"
        if doneNow || eofNow then pure result else do
          separatorStart <- gets psPosition
          separatorErrors <- catchError (expect separator >> pure []) $ \problem -> do
            recovered <- recoverItem separatorStart problem
            -- Synchronization leaves the separator or next declaration intact.
            optionalToken separator
            pure [(ErrorRole,recovered)]
          ended <- at closing
          when (ended && not trailing && null separatorErrors)
            (failure [ExpectedCategory "list item"] "trailing separator is not allowed here")
          rest <- loop
          pure (result ++ separatorErrors ++ rest)
    recoverItem start problem = do
      policy <- gets psPolicy
      if policy==StrictArtifact then throwError problem else do
        control <- gets psControl
        liftIO $ checkpoint control RecoveryWork 1
        recoverUntil start closing separator
        end <- gets psPosition
        stream <- gets psStream
        let tokens = streamTokens stream
            byteAt index = byteRangeStart (tokenRange (tokens V.! min index (V.length tokens-1)))
        recordIssue problem (SkippedTokens (ByteRange (byteAt start) (byteAt end)))
        reclaimMissing start end
        makeNode ErrorSyntax start end []

-- Failed grammar nodes are discarded as a unit; any missing tokens they
-- owned must transfer to the retained error node covering that same interval.
reclaimMissing :: Int -> Int -> P ()
reclaimMissing start end = modify $ \state -> state
  { psOwned = S.filter (\ordinal -> case IM.lookup ordinal (psMissing state) of
      Just (position, _) -> position < start || position > end
      Nothing -> False) (psOwned state) }

recoverUntil :: Int -> String -> String -> P ()
recoverUntil start closing separator = go (0::Int)
  where
    go depth = do
      (position,_,text)<-peekAt 0
      if text=="<eof>" || (depth==0 && (text==closing || text==separator ||
           (position>start && text `elem` declarationStarts))) then pure ()
      else do
        consume
        let nextDepth
              | text `elem` ["(","[","{"] = depth+1
              | text `elem` [")","]","}"] = max 0 (depth-1)
              | otherwise = depth
        go nextDepth

block :: SyntaxKind -> P SyntaxNode -> P SyntaxNode
block = declarationBlock False False

nonEmptyBlock :: SyntaxKind -> P SyntaxNode -> P SyntaxNode
nonEmptyBlock = declarationBlock True False

declarationBlock :: Bool -> Bool -> SyntaxKind -> P SyntaxNode -> P SyntaxNode
declarationBlock nonempty terminated kind item = node kind $ do
  expect "{"
  empty <- at "}"
  when (nonempty && empty) (failure [ExpectedCategory "block member"] "empty block is not allowed here")
  children <- separated "}" ";" True MemberRole item
  when (terminated && not (null children)) requireTerminator
  expect "}"
  pure children

commaList :: SyntaxKind -> String -> String -> Bool -> ChildRole -> P SyntaxNode -> P SyntaxNode
commaList kind opening closing nonempty role item = node kind $ do
  expect opening
  empty<-at closing
  when (nonempty && empty) (failure [ExpectedCategory "list item"] "empty list is not allowed here")
  children<-separated closing "," False role item
  expect closing; pure children

declarationStarts :: [String]
declarationStarts = ["type","opaque","primitive","function","action","value","structure","algebra","trait","morphism","bridge","instance","repr","effect","handler","class","abstract","sealed","target","infix","infixl","infixr","private"]

moduleItems :: P [(ChildRole,SyntaxNode)]
moduleItems = do
  header<-optionalNode "module" HeaderRole (node ModuleHeader (expect "module" >> one NameRole moduleName) <* expect ";")
  imports<-importsLoop
  exports<-optionalNode "export" HeaderRole (node ExportDeclaration (expect "export" >> one ElementRole importNames) <* expect ";")
  target<-optionalNode "default" HeaderRole (node DefaultTarget (expect "default" >> expect "target" >> one ValueRole (expression [";"])) <* expect ";")
  declarations<-separated "<eof>" ";" True DeclarationRole declaration
  -- At module scope every declaration has a terminator, including the last.
  -- separated consumes separators between items; check the final physical token.
  when (not (null declarations)) requireTerminator
  pure (header++imports++exports++target++declarations)
  where
    importsLoop = do
      text<-peek
      if text `elem` ["import","open"] then do
        decl<-node (if text=="import" then ImportDeclaration else OpenDeclaration) $ do
          consume; path<-one NameRole moduleName
          filt<-if text=="import" then do
            hide<-at "hiding"; paren<-at "("
            if hide || paren then one ElementRole (node ImportFilter $ optionalToken "hiding" >> one ElementRole importNames) else pure []
            else pure []
          qualifier<-optionalNode "target" HeaderRole (node TargetQualifier (expect "target" >> name >> pure []))
          expect ";"; pure (path++filt++qualifier)
        rest<-importsLoop; pure ((HeaderRole,decl):rest)
      else pure []
    importNames=commaList ArgumentList "(" ")" True NameRole (node NameReference (name >> pure []))
requireTerminator :: P ()
requireTerminator = do
  position <- gets psPosition
  tokens <- gets (streamTokens . psStream)
  let previous index
        | index < 0 = False
        | isTrivia (tokenKind (tokens V.! index)) = previous (index-1)
        | otherwise = tokenKind (tokens V.! index) == Symbol ";"
  unless (previous (position-1)) (expect ";")

moduleName :: P SyntaxNode
moduleName = node ModuleName (upperName >> parts >> pure [])
  where parts=at "." >>= \yes -> when yes (consume >> upperName >> parts)

declaration :: P SyntaxNode
declaration = do
  keyword<-peek
  case keyword of
    "private" -> node PrivateDeclaration (consume >> one DeclarationRole declaration)
    "opaque" -> node OpaqueDeclaration $ do consume; expect "type"; upperName; bs<-binders; expect "="; ty<-one TypeRole (typeExpression []); pure (bs++ty)
    "type" -> typeDeclaration
    "primitive" -> node PrimitiveDeclaration (consume >> upperName >> binders)
    "function" -> functionDeclaration FunctionDeclaration
    "action" -> functionDeclaration ActionDeclaration
    "value" -> node ValueDeclaration $ do consume; lowerName; ret<-returnClause; body<-optionalBody; pure (ret++body)
    _ | keyword `elem` ["structure","algebra","trait","morphism","bridge"] -> node StructureDeclaration $ do
      consume; upperName; bs<-binders; ext<-referenceClause "extends" ExtendsClause; req<-referenceClause "requires" RequiresClause
      expect "="; members<-one BodyRole (block DeclarationBlock structureMember); pure (bs++ext++req++members)
    "instance" -> node InstanceDeclaration $ do
      consume; upperName; args<-one TypeRole typeArguments
      tag<-optionalNode "as" HeaderRole (node InstanceTag (consume >> lowerName >> pure []))
      req<-referenceClause "requires" RequiresClause; expect "="
      special<-atAny ["intrinsic","derive"]
      body<-if special then consume >> pure [] else one BodyRole (block DeclarationBlock instanceMember)
      pure (args++tag++req++body)
    "repr" -> node ReprDeclaration $ do
      consume; from<-one TypeRole (typeExpression ["as"]); expect "as"; to<-one TypeRole (typeExpression ["default","where"])
      optionalToken "default"; expect "where"; body<-one BodyRole (nonEmptyBlock DeclarationBlock reprMember); pure (from++to++body)
    "effect" -> node EffectDeclaration $ do
      consume; upperName; bs<-binders; req<-referenceClause "requires" RequiresClause; expect "="
      body<-one BodyRole (nonEmptyBlock DeclarationBlock (functionDeclaration FunctionDeclaration)); pure (bs++req++body)
    "handler" -> node HandlerDeclaration $ do
      consume; upperName; ps<-optionalParameters; expect ":"; ty<-one TypeRole (typeExpression ["="])
      expect "="; optionalToken "default"; body<-one BodyRole (nonEmptyBlock DeclarationBlock handlerMember); pure (ps++ty++body)
    _ | keyword `elem` ["class","abstract","sealed"] -> node ClassDeclaration $ do
      when (keyword/="class") consume; expect "class"; upperName; ps<-optionalParameters
      ext<-optionalNode "extends" HeaderRole (node ExtendsClause $ do consume; upperName; optionalNode "(" ElementRole (arguments []))
      impl<-referenceClause "implements" ImplementsClause; expect "="
      body<-one BodyRole (block DeclarationBlock method); pure (ps++ext++impl++body)
    "target" -> node TargetDeclaration $ do consume; name; one BodyRole (declarationBlock False True DeclarationBlock targetMember)
    _ | keyword `elem` ["infix","infixl","infixr"] -> node FixityDeclaration $ do
      consume; (_,token,text)<-peekAt 0
      unless (tokenKind token==IntegerLiteral && text `elem` map show [0::Int ..9]) (failure [ExpectedCategory "precedence 0 through 9"] "invalid fixity precedence")
      consume; first<-operatorName; rest<-moreComma operatorName; pure (map (OperatorRole,) (first:rest))
    _ -> failure [ExpectedCategory "declaration"] "expected declaration"
  where
    method=node MethodDeclaration $ do
      let modifiers=atAny ["override","final","static"] >>= \yes -> when yes (consume >> modifiers)
      modifiers; one DeclarationRole (functionDeclaration FunctionDeclaration)
    targetMember=at "extern" >>= \yes -> if yes then node ExternDeclaration (do
      consume
      expect "function"
      nm <- functionName
      ps <- one ParameterRole (parameters ParameterList "(" ")" False)
      expect ":"
      result <- one TypeRole (typeExpression [])
      pure (nm ++ ps ++ result)) else do
      key<-peek; unless (key `elem` ["function","instance","handler","repr"]) (failure [ExpectedCategory "target declaration"] "unsupported target member")
      declaration

functionDeclaration :: SyntaxKind -> P SyntaxNode
functionDeclaration kind = node kind $ do
  expect (if kind==ActionDeclaration then "action" else "function")
  nm<-if kind==ActionDeclaration then lowerName >> pure [] else functionName
  implicit<-if kind==ActionDeclaration then pure [] else optionalNode "[" ParameterRole (parameters ImplicitParameterList "[" "]" True)
  ps<-one ParameterRole (parameters ParameterList "(" ")" False)
  ret<-returnClause; req<-referenceClause "requires" RequiresClause
  placement<-optionalNode "on" HeaderRole (node PlacementClause (consume >> one ValueRole (expression ["="])))
  body<-if kind==ActionDeclaration then expect "=" >> one BodyRole actionBlock else optionalBody
  pure (nm++implicit++ps++ret++req++placement++body)

parameters :: SyntaxKind -> String -> String -> Bool -> P SyntaxNode
parameters kind opening closing nonempty = commaList kind opening closing nonempty ParameterRole $ node Parameter $ do
  optionalToken "~"; lowerName; returnClause
optionalParameters :: P [(ChildRole,SyntaxNode)]
optionalParameters = optionalNode "(" ParameterRole (parameters ParameterList "(" ")" False)
binders :: P [(ChildRole,SyntaxNode)]
binders = optionalNode "(" ParameterRole (commaList BinderList "(" ")" True ParameterRole (node Parameter $ name >> expect ":" >> one TypeRole (typeExpression [])))
returnClause :: P [(ChildRole,SyntaxNode)]
returnClause = optionalNode ":" TypeRole (node ReturnClause (consume >> one TypeRole (typeExpression ["requires","on","="])))
referenceClause :: String -> SyntaxKind -> P [(ChildRole,SyntaxNode)]
referenceClause word kind = optionalNode word HeaderRole (node kind $ do
  consume; first<-structureReference; rest<-moreComma structureReference; pure (map (TypeRole,) (first:rest)))
structureReference :: P SyntaxNode
structureReference = node TypeApplication $ do
  upperName; args<-optionalNode "(" TypeRole typeArguments
  tag<-optionalNode "as" HeaderRole (node InstanceTag (consume >> lowerName >> pure []))
  pure (args++tag)
moreComma :: P a -> P [a]
moreComma parser = at "," >>= \yes -> if yes then consume >> ((:) <$> parser <*> moreComma parser) else pure []
optionalBody :: P [(ChildRole,SyntaxNode)]
optionalBody = at "=" >>= \yes -> if yes then consume >> body else pure []
  where body=at "intrinsic" >>= \special -> if special then consume >> pure [] else one BodyRole (expression [])

structureMember :: P SyntaxNode
structureMember = do
  word <- peek
  case word of
    "function" -> functionDeclaration FunctionDeclaration
    "value" -> declaration
    "law" -> lawDeclaration
    "derive" -> node DeriveDeclaration (consume >> one BodyRole (nonEmptyBlock DeclarationBlock (functionDeclaration FunctionDeclaration)))
    _ -> failure [ExpectedCategory "structure member"] "expected function, value, law, or derive"
instanceMember :: P SyntaxNode
instanceMember = do word<-peek; if word=="derive" then failure [ExpectedCategory "instance member"] "derive block belongs to a structure" else structureMember
reprMember :: P SyntaxNode
reprMember = at "invariant" >>= \yes -> if yes then node InvariantDeclaration $ do
  consume; ps<-one ParameterRole (parameters ParameterList "(" ")" False); expect "="; val<-one BodyRole (expression []); pure (ps++val)
  else functionDeclaration FunctionDeclaration
handlerMember :: P SyntaxNode
handlerMember = do
  word <- peek
  case word of
    "function" -> functionDeclaration FunctionDeclaration
    "return" -> node HandlerReturn $ do consume; expect "("; lowerName; expect ")"; expect "="; one BodyRole (expression [])
    "finally" -> node HandlerFinally $ do consume; expect "("; expect ")"; expect "="; one BodyRole (expression [])
    "let" -> node LocalBinding $ do consume; lowerName; expect "="; one ValueRole (expression [])
    _ -> localBinding
lawDeclaration :: P SyntaxNode
lawDeclaration = node LawDeclaration $ do
  expect "law"; lowerName; ps<-one ParameterRole (parameters ParameterList "(" ")" False); expect "="
  body<-one BodyRole (lawExpression []); pure (ps++body)
lawExpression :: [String] -> P SyntaxNode
lawExpression stops = node LawExpression $ do
  left<-node EqualityProposition $ do
    lhs<-one ValueRole (expression ("===":"==>":stops))
    rhs<-optionalNode "===" ValueRole (consume >> expression ("==>":stops))
    pure (lhs++rhs)
  right<-optionalNode "==>" BodyRole (consume >> lawExpression stops)
  pure ((ValueRole,left):right)

typeDeclaration :: P SyntaxNode
typeDeclaration = node TypeDeclaration $ do
  expect "type"; upperName; bs<-binders
  body<-optionalNode "=" BodyRole (consume >> node DataBody dataBody)
  derived<-optionalNode "deriving" HeaderRole (node DerivingClause $ do
    consume; upperName; let next=at "," >>= \yes -> when yes (consume >> upperName >> next)
    next; pure [])
  pure (bs++body++derived)
  where
    dataBody = do
      text<-peek; (_,next,_)<-peekAt 1
      if text `elem` ["exists","∃"] then one TypeRole (typeExpression ["deriving"])
      else if text==".." || text=="~" || (tokenKind next==Symbol ":" && not (null text) && (isLower (head text) || head text=='_')) then do
        first<-field; rest<-more "*" field; pure (map (FieldRole,) (first:rest))
      else if not (null text) && (isLower (head text) || head text=='_') then one ValueRole (expression ["deriving"])
      else do first<-constructor; rest<-more "+" constructor; pure (map (ElementRole,) (first:rest))
    constructor=node ConstructorDeclaration $ do
      upperName; fields<-more "*" field
      result<-optionalNode ":" TypeRole (consume >> typeExpression ["+","deriving"])
      pure (map (FieldRole,) fields++result)
    field = do
      spread <- at ".."
      if spread then node SpreadField (consume >> upperName >> pure [])
      else node FieldDeclaration $ do
        optionalToken "~"
        lowerName
        expect ":"
        one TypeRole (typeExpression ["*","+","deriving"])

more :: String -> P a -> P [a]
more separator parser = at separator >>= \yes -> if yes then consume >> ((:) <$> parser <*> more separator parser) else pure []

-- Type syntax keeps the specified grouping without building semantic Pi/Sigma
-- terms. A dependent binder is a source node, never a generated pair tree.
typeExpression :: [String] -> P SyntaxNode
typeExpression stops = nested $ do
  word<-peek
  if word `elem` ["forall","∀","exists","∃"] then node (if word `elem` ["forall","∀"] then ForallType else ExistsType) $ do
    consume
    first<-quantifiedBinder
    let loop=at "." >>= \done -> if done then pure [] else (:) <$> quantifiedBinder <*> loop
    rest<-loop; expect "."; body<-one TypeRole (typeExpression stops)
    pure (map (ParameterRole,) (first:rest)++body)
  else do
    lhs<-typeSum stops
    arrow<-at "->"
    if arrow && "->" `notElem` stops then do
      consume; rhs<-typeExpression stops
      combined ArrowType lhs [(TypeRole,lhs),(TypeRole,rhs)]
    else pure lhs
  where
    quantifiedBinder=node QuantifiedBinder $ do
      paren<-at "("
      if paren then do expect "("; name; expect ":"; ty<-one TypeRole (typeExpression []); expect ")"; pure ty
      else name >> pure []

typeSum :: [String] -> P SyntaxNode
typeSum stops = typeChain SumType "+" stops (typeProduct stops)
typeProduct :: [String] -> P SyntaxNode
typeProduct stops = typeChain ProductType "*" stops (typeAtom stops)
typeChain :: SyntaxKind -> String -> [String] -> P SyntaxNode -> P SyntaxNode
typeChain kind operator stops atom = do
  first<-atom
  rest<-if operator `elem` stops then pure [] else more operator atom
  if null rest then pure first else combined kind first (map (TypeRole,) (first:rest))

typeAtom :: [String] -> P SyntaxNode
typeAtom stops = do
  word<-peek
  base<-case word of
    "Eff" -> node EffectType $ do
      consume; row<-one TypeRole effectRow; result<-one TypeRole (typeExpression stops); pure (row++result)
    "(" -> do
      (_,t,_)<-peekAt 1; (_,_,second)<-peekAt 2
      if tokenKind t==Identifier && second==":" then node DependentBinder $ do
        consume; name; expect ":"; ty<-one TypeRole (typeExpression []); expect ")"; pure ty
      else node ParenthesizedExpression $ do consume; ty<-one TypeRole (typeExpression []); expect ")"; pure ty
    "{" -> do
      (_, first, _) <- peekAt 1
      (_, _, second) <- peekAt 2
      if tokenKind first == Identifier && second == ":"
        then recordType
        else commaList TupleExpression "{" "}" False TypeRole (typeExpression [])
    _ -> do
      (_,token,_)<-peekAt 0
      if tokenKind token==Identifier then node (if isUniverse word then UniverseType else TypeApplication) $ do
        consume; optionalNode "(" TypeRole typeArguments
      else if tokenKind token `elem` [IntegerLiteral,FloatingLiteral,CharacterLiteral,StringLiteral] then literalNode LiteralExpression
      else failure [ExpectedCategory "type atom"] "expected type name, dependent binder, effect row, record, or quantified type"
  projections base
  where
    isUniverse text = text=="Type" || (take 4 text=="Type" && not (null (drop 4 text)) && all (`elem` ['0'..'9']) (drop 4 text))
    projections base=at "." >>= \yes -> if yes then do
      consume; projectionName; result<-combined ProjectionExpression base [(TypeRole,base)]; projections result
      else pure base

typeArguments :: P SyntaxNode
typeArguments = commaList ArgumentList "(" ")" True TypeRole (typeExpression [])
recordType :: P SyntaxNode
recordType = node RecordType $ do
  expect "{"
  let field=node RecordTypeField $ do lowerName; expect ":"; one TypeRole (typeExpression [])
      loop=do
        tailRow<-at ".."
        if tailRow then one TypeRole (node RowTail (consume >> lowerName >> pure [])) else do
          first<-field; comma<-at ","
          rest<-if comma then consume >> loop else pure []
          pure ((FieldRole,first):rest)
  fields<-loop; expect "}"; pure fields

effectRow :: P SyntaxNode
effectRow = node EffectRow $ do
  expect "{"
  let field=node RecordTypeField $ do lowerName; expect ":"; one TypeRole (typeExpression [])
  empty<-atAny ["}","|"]
  fields<-if empty then pure [] else do first<-field; rest<-moreComma field; pure (map (FieldRole,) (first:rest))
  tailRow<-optionalNode "|" TypeRole (node RowTail (consume >> lowerName >> pure []))
  expect "}"; pure (fields++tailRow)

combined :: SyntaxKind -> SyntaxNode -> [(ChildRole,SyntaxNode)] -> P SyntaxNode
combined kind first children = do end<-gets psPosition; makeNode kind (nodeTokenStart first) end children

expression :: [String] -> P SyntaxNode
expression stops = do
  base<-infixExpression stops
  cast<-at "as"
  represented<-if cast && "as" `notElem` stops then do
    consume; ty<-typeExpression stops; combined ReprExpression base [(ValueRole,base),(TypeRole,ty)]
    else pure base
  annotation<-at ":"
  if annotation && ":" `notElem` stops then do
    consume; ty<-typeExpression stops; combined AnnotationExpression represented [(ValueRole,represented),(TypeRole,ty)]
    else pure represented

infixExpression :: [String] -> P SyntaxNode
infixExpression stops = do
  first<-prefixExpression stops
  let loop=do
        (_,token,text)<-peekAt 0
        if tokenKind token==Operator && text `notElem` stops then do
          op<-node OperatorReference (consume >> pure [])
          rhs<-prefixExpression stops; rest<-loop
          pure ((OperatorRole,op):(ValueRole,rhs):rest)
        else pure []
  rest<-loop
  if null rest then pure first else combined InfixChain first ((ValueRole,first):rest)

prefixExpression :: [String] -> P SyntaxNode
prefixExpression stops = do
  word<-peek
  if word=="~" then node LazyExpression (consume >> one ValueRole (expression stops))
  else if word=="-" then node PrefixExpression (consume >> one ValueRole (prefixExpression stops))
  else primary stops >>= postfix stops

primary :: [String] -> P SyntaxNode
primary stops = do
  word<-peek
  case word of
    "if" -> node IfExpression $ do
      consume; cond<-one ConditionRole (expression ["then"]); expect "then"
      yes<-one ThenRole (expression ("else":stops)); expect "else"; no<-one ElseRole (expression stops)
      pure (cond++yes++no)
    "let" -> node LetExpression $ do
      consume; braces<-at "{"
      bindings<-one DeclarationRole (if braces then nonEmptyBlock BindingBlock localBinding else localBinding)
      expect "in"; body<-one BodyRole (expression stops); pure (bindings++body)
    "fn" -> node LambdaExpression $ do
      consume; ps<-one ParameterRole (parameters ParameterList "(" ")" False)
      ret<-returnClause; expect "="; body<-one BodyRole (expression stops); pure (ps++ret++body)
    "match" -> node MatchExpression $ do
      consume; armsOnly<-at "|"
      scrutinee<-if armsOnly then pure [] else one ScrutineeRole (expression ("|":stops))
      first<-matchArm stops
      let loop=at "|" >>= \yes -> if yes then (:) <$> matchArm stops <*> loop else pure []
      rest<-loop; pure (scrutinee++map (ElementRole,) (first:rest))
    "handle" -> node HandleExpression $ do
      consume; body<-one BodyRole (expression ["with"]); expect "with"
      install<-at "{"
      handler<-one ValueRole (if install then commaList InstallationTelescope "{" "}" True FieldRole
        (node Installation $ lowerName >> expect "=" >> one ValueRole (expression [])) else expression stops)
      pure (body++handler)
    "unpack" -> node UnpackExpression $ do
      consume; packed<-one ValueRole (expression ["as"]); expect "as"; expect "("; lowerName; expect ","; lowerName; expect ")"; expect "in"
      body<-one BodyRole (expression stops); pure (packed++body)
    "action" -> node ActionExpression (consume >> one BodyRole actionBlock)
    "super" -> node NameReference (consume >> pure [])
    "(" -> do
      (_,next,_)<-peekAt 1; (_,_,end)<-peekAt 2
      if tokenKind next==Operator && end==")" then operatorName else node ParenthesizedExpression $ do
        consume; body<-one ValueRole (expression []); expect ")"; pure body
    "{" -> tupleExpression
    _ -> do
      (_,token,_)<-peekAt 0
      if tokenKind token==Identifier then node NameReference (consume >> pure [])
      else literalNode LiteralExpression

postfix :: [String] -> SyntaxNode -> P SyntaxNode
postfix stops base = do
  word<-peek
  if word `elem` stops then pure base else case word of
    "(" -> do args<-arguments []; result<-combined ApplicationExpression base [(ValueRole,base),(ElementRole,args)]; postfix stops result
    "." -> do consume; projectionName; result<-combined ProjectionExpression base [(ValueRole,base)]; postfix stops result
    "{" -> do
      fields<-commaList NamedTupleExpression "{" "}" True FieldRole namedField
      stream <- gets psStream
      let nameTokens = V.toList (V.slice (nodeTokenStart base) (nodeTokenEnd base-nodeTokenStart base) (streamTokens stream))
          spell token = let ByteRange a b=tokenRange token in TE.decodeUtf8With TE.lenientDecode (B.take (b-a) (B.drop a (snapshotBytes (streamSnapshot stream))))
          uppercase = case [T.uncons (spell token) | token<-nameTokens, tokenKind token==Identifier] of
            Just (first, _):_ -> isUpper first
            _ -> False
          kind=if nodeKind base==NameReference && uppercase then ConstructionExpression else UpdateExpression
      result<-combined kind base [(ValueRole,base),(FieldRole,fields)]; postfix stops result
    _ -> pure base

projectionName :: P ()
projectionName = do (_,token,_)<-peekAt 0; if tokenKind token==IntegerLiteral then consume else name
arguments :: [String] -> P SyntaxNode
arguments stops = commaList ArgumentList "(" ")" False ElementRole (expression stops)
literalNode :: SyntaxKind -> P SyntaxNode
literalNode kind = do
  word <- peek
  case word of
    "[" -> commaList ListExpression "[" "]" False ElementRole (expression [])
    "<" -> commaList VectorExpression "<" ">" True ElementRole (expression [">"])
    _ -> scalarLiteral kind

scalarLiteral :: SyntaxKind -> P SyntaxNode
scalarLiteral kind = node kind $ do
  (_,token,_)<-peekAt 0
  unless (tokenKind token `elem` [IntegerLiteral,FloatingLiteral,CharacterLiteral,StringLiteral])
    (failure [ExpectedCategory "literal or primary expression"] "expected expression")
  consume; pure []

tupleExpression :: P SyntaxNode
tupleExpression = do
  (_,first,_)<-peekAt 1; (_,_,second)<-peekAt 2
  if tokenKind first==Identifier && second=="=" then commaList NamedTupleExpression "{" "}" True FieldRole namedField
  else if tokenKind first==Identifier && second==":" then recordType
  else commaList TupleExpression "{" "}" False ElementRole (expression [])
namedField :: P SyntaxNode
namedField = node NamedField $ do lowerName; expect "="; one ValueRole (expression [])

localBinding :: P SyntaxNode
localBinding = node LocalBinding $ do
  optionalToken "function"; lowerName; ps<-optionalParameters; ret<-returnClause; expect "="
  body<-one BodyRole (expression ["in"]); pure (ps++ret++body)

matchArm :: [String] -> P SyntaxNode
matchArm stops = node MatchArm $ do
  expect "|"
  pats<-node PatternList $ do first<-patternExpression; rest<-moreComma patternExpression; pure (map (PatternRole,) (first:rest))
  expect "->"; body<-one BodyRole (expression ("|":stops)); pure ((PatternRole,pats):body)
patternExpression :: P SyntaxNode
patternExpression = do
  word<-peek
  case word of
    "{" -> commaList TuplePattern "{" "}" True PatternRole patternExpression
    "(" -> node ParenthesizedExpression $ do consume; pat<-one PatternRole patternExpression; expect ")"; pure pat
    _ -> do
      (_,token,_)<-peekAt 0
      if tokenKind token==Identifier then
        if not (null word) && isUpper (head word) then node ConstructorPattern $ do
          consume; named<-at "{"
          if named then one PatternRole (commaList NamedPattern "{" "}" True FieldRole (node PatternField $ lowerName >> expect "=" >> one PatternRole patternExpression))
          else do fields<-more "*" patternAtom; pure (map (PatternRole,) fields)
        else node VariablePattern (consume >> pure [])
      else literalNode LiteralPattern
  where
    patternAtom = do
      word<-peek
      if not (null word) && isUpper (head word) then node ConstructorPattern $ do
        upperName; optionalNode "{" PatternRole (commaList NamedPattern "{" "}" True FieldRole (node PatternField $ lowerName >> expect "=" >> one PatternRole patternExpression))
      else patternExpression

actionBlock :: P SyntaxNode
actionBlock = node ActionBlock $ do
  expect "{"
  empty<-at "}"; when empty (failure [ExpectedCategory "action statement"] "empty action block")
  statements<-separated "}" ";" True ElementRole actionStatement
  expect "}"; pure statements
  where
    actionStatement = do
      (_,first,_)<-peekAt 0; (_,_,next)<-peekAt 1
      if tokenKind first==Identifier && next `elem` ["<-","="] then node (if next=="<-" then ActionBind else ActionLet) $ do
        lowerName; consume; one ValueRole (expression [])
      else node ActionStatement (one ValueRole (expression []))
