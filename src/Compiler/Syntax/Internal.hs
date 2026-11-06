-- Private construction vocabulary. Public modules expose read-only views.
module Compiler.Syntax.Internal where

import Compiler.Source.Snapshot
import qualified Data.Vector as V
import qualified Data.IntMap.Strict as IM

data SyntaxDomain = SyntaxDomain !DocumentId !DocumentRevision !ContentHash
  deriving (Show, Eq, Ord)
newtype TokenId = TokenId (SyntaxDomain, Int) deriving (Show, Eq, Ord)
newtype SyntaxId = SyntaxId (SyntaxDomain, SyntaxEntry, SyntaxPolicy, Int) deriving (Show, Eq, Ord)

data SyntaxEntry = ModuleEntry | DeclarationEntry | ExpressionEntry | TypeEntry
  deriving (Show, Eq, Ord, Enum, Bounded)
data SyntaxPolicy = StrictArtifact | RecoveringEditor deriving (Show, Eq, Ord)

data TokenKind
  = Identifier | Keyword String | Operator | Symbol String
  | IntegerLiteral | FloatingLiteral | CharacterLiteral | StringLiteral
  | Whitespace | LineComment | DocumentationComment | BlockComment
  | InvalidToken | EndOfFile
  deriving (Show, Eq, Ord)
data TokenPresence = Physical | Missing deriving (Show, Eq, Ord)
data SyntaxToken = SyntaxToken
  { tokenId :: !TokenId, tokenKind :: !TokenKind
  , tokenRange :: !ByteRange, tokenPresence :: !TokenPresence
  } deriving (Show, Eq)

data ExpectedSyntax = ExpectedSpelling String | ExpectedCategory String
  deriving (Show, Eq, Ord)
data RecoveryAction = NoRecovery | InsertedToken !TokenId | SkippedTokens !ByteRange
  deriving (Show, Eq)
data SyntaxDiagnostic = SyntaxDiagnostic
  { syntaxDiagnosticCode :: String
  , syntaxDiagnosticSpan :: !DocumentSpan
  , syntaxDiagnosticExpected :: [ExpectedSyntax]
  , syntaxDiagnosticActual :: !TokenKind
  , syntaxDiagnosticMessage :: String
  , syntaxDiagnosticRecovery :: !RecoveryAction
  , syntaxDiagnosticContext :: Maybe SyntaxId
  } deriving (Show, Eq)

data TokenStream = TokenStream
  { streamSnapshot :: !DocumentSnapshot
  , streamTokens :: !(V.Vector SyntaxToken)
  , streamDiagnostics :: [SyntaxDiagnostic]
  } deriving (Show, Eq)

data SyntaxKind
  = ModuleSyntax | DeclarationSyntax | ExpressionSyntax | TypeSyntax
  | ModuleHeader | ImportDeclaration | OpenDeclaration | ExportDeclaration
  | DefaultTarget | PrivateDeclaration | OpaqueDeclaration | TypeDeclaration
  | PrimitiveDeclaration | FunctionDeclaration | ActionDeclaration | ValueDeclaration
  | StructureDeclaration | InstanceDeclaration | ReprDeclaration | InvariantDeclaration
  | EffectDeclaration | HandlerDeclaration | ClassDeclaration | TargetDeclaration
  | ExternDeclaration | FixityDeclaration | LawDeclaration | DeriveDeclaration
  | ModuleName | NameReference | OperatorReference | LiteralExpression
  | ParameterList | ImplicitParameterList | Parameter | BinderList | QuantifiedBinder
  | ReturnClause | RequiresClause | ExtendsClause | ImplementsClause | PlacementClause
  | DerivingClause | InstanceTag | ImportFilter | TargetQualifier
  | DeclarationBlock | HandlerReturn | HandlerFinally | MethodDeclaration
  | ConstructorDeclaration | FieldDeclaration | SpreadField | DataBody
  | TypeApplication | UniverseType | ArrowType | ProductType | SumType
  | ForallType | ExistsType | DependentBinder | RecordType | RecordTypeField
  | EffectType | EffectRow | RowTail | ProjectionExpression
  | ParenthesizedExpression | ArgumentList | ApplicationExpression
  | InfixChain | PrefixExpression | AnnotationExpression | ReprExpression
  | TupleExpression | NamedTupleExpression | NamedField | ConstructionExpression
  | UpdateExpression | ListExpression | VectorExpression | LazyExpression
  | IfExpression | LetExpression | BindingBlock | LocalBinding | LambdaExpression
  | MatchExpression | MatchArm | PatternList | ConstructorPattern | TuplePattern
  | NamedPattern | PatternField | LiteralPattern | VariablePattern
  | HandleExpression | InstallationTelescope | Installation | UnpackExpression
  | ActionExpression | ActionBlock | ActionBind | ActionLet | ActionStatement
  | LawExpression | EqualityProposition | ErrorSyntax
  deriving (Show, Eq, Ord, Enum, Bounded)

data ChildRole
  = KeywordRole | NameRole | OperatorRole | DelimiterRole | TriviaRole | LiteralRole
  | DeclarationRole | MemberRole | ParameterRole | TypeRole | ValueRole | BodyRole
  | FieldRole | ElementRole | PatternRole | ConditionRole | ThenRole | ElseRole
  | ScrutineeRole | HeaderRole | ErrorRole
  deriving (Show, Eq, Ord, Enum, Bounded)
data SyntaxChild = TokenChild !ChildRole !TokenId | NodeChild !ChildRole !SyntaxNode
  deriving (Show, Eq)
data SyntaxNode = SyntaxNode
  { nodeId :: !SyntaxId, nodeKind :: !SyntaxKind
  , nodeTokenStart :: !Int, nodeTokenEnd :: !Int
  , nodeChildren :: !(V.Vector SyntaxChild)
  } deriving (Show, Eq)
data SyntaxTree = SyntaxTree
  { treeStream :: !TokenStream, treeEntry :: !SyntaxEntry
  , treeRoot :: !SyntaxNode, treeMissing :: !(IM.IntMap SyntaxToken)
  , treeDiagnostics :: [SyntaxDiagnostic]
  } deriving (Show, Eq)

domainOf :: DocumentSnapshot -> SyntaxDomain
domainOf s = SyntaxDomain (snapshotDocumentId s) (snapshotRevision s) (snapshotContentHash s)

tokenOrdinal :: TokenId -> Int
tokenOrdinal (TokenId (_, n)) = n

isTrivia :: TokenKind -> Bool
isTrivia k = k `elem` [Whitespace, LineComment, DocumentationComment, BlockComment]

tokenRole :: TokenKind -> ChildRole
tokenRole k | isTrivia k = TriviaRole
tokenRole Identifier = NameRole
tokenRole (Keyword _) = KeywordRole
tokenRole Operator = OperatorRole
tokenRole k | k `elem` [IntegerLiteral, FloatingLiteral, CharacterLiteral, StringLiteral] = LiteralRole
tokenRole InvalidToken = ErrorRole
tokenRole _ = DelimiterRole
