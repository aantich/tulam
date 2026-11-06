{-# OPTIONS_GHC -Wincomplete-patterns -Werror=incomplete-patterns #-}
-- Structural schemas, not a second grammar. Every producer kind has an explicit
-- ordered child contract and a token envelope. New kinds require a new case.
module Compiler.Syntax.Schema
  ( ShapeState, initialShape, stepShape, finishShape, roleAcceptsKind, TokenEnvelope(..), tokenEnvelope ) where

import Compiler.Syntax.Internal
import Data.List (foldl')
import Data.Maybe (mapMaybe)

data Slot = Slot ChildRole [SyntaxKind] !Int !(Maybe Int) deriving Eq
newtype ShapeState = ShapeState [[Slot]]

one, optional, many, some :: ChildRole -> [SyntaxKind] -> Slot
one role kinds = Slot role kinds 1 (Just 1)
optional role kinds = Slot role kinds 0 (Just 1)
many role kinds = Slot role kinds 0 Nothing
some role kinds = Slot role kinds 1 Nothing
atLeastTwo :: ChildRole -> Slot
atLeastTwo role = Slot role [] 2 Nothing

initialShape :: SyntaxKind -> ShapeState
initialShape kind = ShapeState (schema kind)

stepShape :: ShapeState -> ChildRole -> SyntaxKind -> ShapeState
stepShape state ErrorRole ErrorSyntax = state
stepShape (ShapeState alternatives) role kind =
  let next = mapMaybe (advance role kind) alternatives
      forced = foldl' (\n slots -> n + length slots) 0 next
  in forced `seq` ShapeState next
  where
    advance _ _ [] = Nothing
    advance wanted child (Slot field kinds minimum maximum:rest)
      | wanted==field && (null kinds || child `elem` kinds) && maximum/=Just 0 =
          Just (Slot field kinds (max 0 (minimum-1)) (fmap (subtract 1) maximum):rest)
      | minimum==0 = advance wanted child rest
      | otherwise = Nothing

finishShape :: ShapeState -> Bool
finishShape (ShapeState alternatives) = any (all (\(Slot _ _ minimum _) -> minimum==0)) alternatives

-- Repetition of paired operator/value children is checked by the verifier's
-- streaming alternating-role state, rather than materializing a long role list.
schema :: SyntaxKind -> [[Slot]]
schema kind = case kind of
  ModuleSyntax -> [[many HeaderRole [], many DeclarationRole []]]
  DeclarationSyntax -> [[one DeclarationRole []]]
  ExpressionSyntax -> [[one ValueRole []]]
  TypeSyntax -> [[one TypeRole []]]
  ModuleHeader -> [[one NameRole [ModuleName]]]
  ImportDeclaration -> [[one NameRole [ModuleName], optional ElementRole [ImportFilter], optional HeaderRole [TargetQualifier]]]
  OpenDeclaration -> [[one NameRole [ModuleName]]]
  ExportDeclaration -> [[one ElementRole [ArgumentList]]]
  DefaultTarget -> [[one ValueRole []]]
  PrivateDeclaration -> [[one DeclarationRole []]]
  OpaqueDeclaration -> [[optional ParameterRole [BinderList], one TypeRole []]]
  TypeDeclaration -> [[optional ParameterRole [BinderList], optional BodyRole [DataBody], optional HeaderRole [DerivingClause]]]
  PrimitiveDeclaration -> [[optional ParameterRole [BinderList]]]
  FunctionDeclaration -> [[optional NameRole [OperatorReference], optional ParameterRole [ImplicitParameterList], one ParameterRole [ParameterList], optional TypeRole [ReturnClause], optional HeaderRole [RequiresClause], optional HeaderRole [PlacementClause], optional BodyRole []]]
  ActionDeclaration -> [[one ParameterRole [ParameterList], optional TypeRole [ReturnClause], optional HeaderRole [RequiresClause], optional HeaderRole [PlacementClause], one BodyRole [ActionBlock]]]
  ValueDeclaration -> [[optional TypeRole [ReturnClause], optional BodyRole []]]
  StructureDeclaration -> [[optional ParameterRole [BinderList], optional HeaderRole [ExtendsClause], optional HeaderRole [RequiresClause], one BodyRole [DeclarationBlock]]]
  InstanceDeclaration -> [[one TypeRole [ArgumentList], optional HeaderRole [InstanceTag], optional HeaderRole [RequiresClause], optional BodyRole [DeclarationBlock]]]
  ReprDeclaration -> [[one TypeRole [], one TypeRole [], one BodyRole [DeclarationBlock]]]
  InvariantDeclaration -> [[one ParameterRole [ParameterList], one BodyRole []]]
  EffectDeclaration -> [[optional ParameterRole [BinderList], optional HeaderRole [RequiresClause], one BodyRole [DeclarationBlock]]]
  HandlerDeclaration -> [[optional ParameterRole [ParameterList], one TypeRole [], one BodyRole [DeclarationBlock]]]
  ClassDeclaration -> [[optional ParameterRole [ParameterList], optional HeaderRole [ExtendsClause], optional HeaderRole [ImplementsClause], one BodyRole [DeclarationBlock]]]
  TargetDeclaration -> [[one BodyRole [DeclarationBlock]]]
  ExternDeclaration -> [[optional NameRole [OperatorReference], one ParameterRole [ParameterList], one TypeRole []]]
  FixityDeclaration -> [[some OperatorRole [OperatorReference]]]
  LawDeclaration -> [[one ParameterRole [ParameterList], one BodyRole [LawExpression]]]
  DeriveDeclaration -> [[one BodyRole [DeclarationBlock]]]
  ModuleName -> [[]]
  NameReference -> [[]]
  OperatorReference -> [[]]
  LiteralExpression -> [[]]
  ParameterList -> [[many ParameterRole [Parameter]]]
  ImplicitParameterList -> [[some ParameterRole [Parameter]]]
  Parameter -> [[optional TypeRole []]]
  BinderList -> [[some ParameterRole [Parameter]]]
  QuantifiedBinder -> [[optional TypeRole []]]
  ReturnClause -> [[one TypeRole []]]
  RequiresClause -> [[some TypeRole [TypeApplication]]]
  ExtendsClause -> [[some TypeRole [TypeApplication]], [optional ElementRole [ArgumentList]]]
  ImplementsClause -> [[some TypeRole [TypeApplication]]]
  PlacementClause -> [[one ValueRole []]]
  DerivingClause -> [[]]
  InstanceTag -> [[]]
  ImportFilter -> [[one ElementRole [ArgumentList]]]
  TargetQualifier -> [[]]
  DeclarationBlock -> [[many MemberRole []]]
  HandlerReturn -> [[one BodyRole []]]
  HandlerFinally -> [[one BodyRole []]]
  MethodDeclaration -> [[one DeclarationRole [FunctionDeclaration]]]
  ConstructorDeclaration -> [[many FieldRole [FieldDeclaration,SpreadField], optional TypeRole []]]
  FieldDeclaration -> [[one TypeRole []]]
  SpreadField -> [[]]
  DataBody -> [[one TypeRole []], [one ValueRole []], [some FieldRole [FieldDeclaration,SpreadField]], [some ElementRole [ConstructorDeclaration]]]
  TypeApplication -> [[optional TypeRole [ArgumentList], optional HeaderRole [InstanceTag]]]
  UniverseType -> [[]]
  ArrowType -> [[one TypeRole [],one TypeRole []]]
  ProductType -> [[atLeastTwo TypeRole]]
  SumType -> [[atLeastTwo TypeRole]]
  ForallType -> [[some ParameterRole [QuantifiedBinder], one TypeRole []]]
  ExistsType -> [[some ParameterRole [QuantifiedBinder], one TypeRole []]]
  DependentBinder -> [[one TypeRole []]]
  RecordType -> [[many FieldRole [RecordTypeField], optional TypeRole [RowTail]]]
  RecordTypeField -> [[one TypeRole []]]
  EffectType -> [[one TypeRole [EffectRow], one TypeRole []]]
  EffectRow -> [[many FieldRole [RecordTypeField], optional TypeRole [RowTail]]]
  RowTail -> [[]]
  ProjectionExpression -> [[one ValueRole []], [one TypeRole []]]
  ParenthesizedExpression -> [[one ValueRole []], [one TypeRole []], [one PatternRole []]]
  ArgumentList -> [[many ElementRole []], [some TypeRole []], [some NameRole [NameReference]]]
  ApplicationExpression -> [[one ValueRole [],one ElementRole [ArgumentList]]]
  InfixChain -> [[many ValueRole []]] -- special streaming check in Verify
  PrefixExpression -> [[one ValueRole []]]
  AnnotationExpression -> [[one ValueRole [],one TypeRole []]]
  ReprExpression -> [[one ValueRole [],one TypeRole []]]
  TupleExpression -> [[many ElementRole []],[many TypeRole []]]
  NamedTupleExpression -> [[some FieldRole [NamedField]]]
  NamedField -> [[one ValueRole []]]
  ConstructionExpression -> [[one ValueRole [],one FieldRole [NamedTupleExpression]]]
  UpdateExpression -> [[one ValueRole [],one FieldRole [NamedTupleExpression]]]
  ListExpression -> [[many ElementRole []]]
  VectorExpression -> [[some ElementRole []]]
  LazyExpression -> [[one ValueRole []]]
  IfExpression -> [[one ConditionRole [],one ThenRole [],one ElseRole []]]
  LetExpression -> [[one DeclarationRole [LocalBinding,BindingBlock],one BodyRole []]]
  BindingBlock -> [[some MemberRole [LocalBinding]]]
  LocalBinding -> [[optional ParameterRole [ParameterList],optional TypeRole [ReturnClause],one BodyRole []], [one ValueRole []]]
  LambdaExpression -> [[one ParameterRole [ParameterList],optional TypeRole [ReturnClause],one BodyRole []]]
  MatchExpression -> [[optional ScrutineeRole [],some ElementRole [MatchArm]]]
  MatchArm -> [[one PatternRole [PatternList],one BodyRole []]]
  PatternList -> [[some PatternRole []]]
  ConstructorPattern -> [[many PatternRole []]]
  TuplePattern -> [[some PatternRole []]]
  NamedPattern -> [[some FieldRole [PatternField]]]
  PatternField -> [[one PatternRole []]]
  LiteralPattern -> [[]]
  VariablePattern -> [[]]
  HandleExpression -> [[one BodyRole [],one ValueRole []]]
  InstallationTelescope -> [[some FieldRole [Installation]]]
  Installation -> [[one ValueRole []]]
  UnpackExpression -> [[one ValueRole [],one BodyRole []]]
  ActionExpression -> [[one BodyRole [ActionBlock]]]
  ActionBlock -> [[some ElementRole [ActionBind,ActionLet,ActionStatement]]]
  ActionBind -> [[one ValueRole []]]
  ActionLet -> [[one ValueRole []]]
  ActionStatement -> [[one ValueRole []]]
  LawExpression -> [[one ValueRole [EqualityProposition],optional BodyRole [LawExpression]]]
  EqualityProposition -> [[one ValueRole [],optional ValueRole []]]
  ErrorSyntax -> [[]]

data TokenEnvelope = AnyTokens | IdentifierToken | ReferenceToken | LiteralToken
                   | OperatorToken | Prefix [String] | Delimited String String

-- Keywords/envelopes supplement child cardinalities without parsing a second
-- time. Token category and complete byte coverage are independently verified.
tokenEnvelope :: SyntaxKind -> TokenEnvelope
tokenEnvelope kind = case kind of
  ModuleSyntax -> AnyTokens
  DeclarationSyntax -> AnyTokens
  ExpressionSyntax -> AnyTokens
  TypeSyntax -> AnyTokens
  ModuleHeader -> Prefix ["module"]
  ImportDeclaration -> Prefix ["import"]
  OpenDeclaration -> Prefix ["open"]
  ExportDeclaration -> Prefix ["export"]
  DefaultTarget -> Prefix ["default"]
  PrivateDeclaration -> Prefix ["private"]
  OpaqueDeclaration -> Prefix ["opaque"]
  TypeDeclaration -> Prefix ["type"]
  PrimitiveDeclaration -> Prefix ["primitive"]
  FunctionDeclaration -> Prefix ["function"]
  ActionDeclaration -> Prefix ["action"]
  ValueDeclaration -> Prefix ["value"]
  StructureDeclaration -> Prefix ["structure","algebra","trait","morphism","bridge"]
  InstanceDeclaration -> Prefix ["instance"]
  ReprDeclaration -> Prefix ["repr"]
  InvariantDeclaration -> Prefix ["invariant"]
  EffectDeclaration -> Prefix ["effect"]
  HandlerDeclaration -> Prefix ["handler"]
  ClassDeclaration -> Prefix ["class","abstract","sealed"]
  TargetDeclaration -> Prefix ["target"]
  ExternDeclaration -> Prefix ["extern"]
  FixityDeclaration -> Prefix ["infix","infixl","infixr"]
  LawDeclaration -> Prefix ["law"]
  DeriveDeclaration -> Prefix ["derive"]
  ModuleName -> Prefix []
  NameReference -> ReferenceToken
  OperatorReference -> OperatorToken
  LiteralExpression -> LiteralToken
  ParameterList -> Delimited "(" ")"
  ImplicitParameterList -> Delimited "[" "]"
  Parameter -> AnyTokens
  BinderList -> Delimited "(" ")"
  QuantifiedBinder -> AnyTokens
  ReturnClause -> Prefix [":"]
  RequiresClause -> Prefix ["requires"]
  ExtendsClause -> Prefix ["extends"]
  ImplementsClause -> Prefix ["implements"]
  PlacementClause -> Prefix ["on"]
  DerivingClause -> Prefix ["deriving"]
  InstanceTag -> Prefix ["as"]
  ImportFilter -> AnyTokens
  TargetQualifier -> Prefix ["target"]
  DeclarationBlock -> Delimited "{" "}"
  HandlerReturn -> Prefix ["return"]
  HandlerFinally -> Prefix ["finally"]
  MethodDeclaration -> AnyTokens
  ConstructorDeclaration -> Prefix []
  FieldDeclaration -> AnyTokens
  SpreadField -> Prefix [".."]
  DataBody -> AnyTokens
  TypeApplication -> Prefix []
  UniverseType -> IdentifierToken
  ArrowType -> AnyTokens
  ProductType -> AnyTokens
  SumType -> AnyTokens
  ForallType -> Prefix ["forall","∀"]
  ExistsType -> Prefix ["exists","∃"]
  DependentBinder -> Delimited "(" ")"
  RecordType -> Delimited "{" "}"
  RecordTypeField -> Prefix []
  EffectType -> Prefix ["Eff"]
  EffectRow -> Delimited "{" "}"
  RowTail -> Prefix ["..","|"]
  ProjectionExpression -> AnyTokens
  ParenthesizedExpression -> Delimited "(" ")"
  ArgumentList -> Delimited "(" ")"
  ApplicationExpression -> AnyTokens
  InfixChain -> AnyTokens
  PrefixExpression -> Prefix ["-"]
  AnnotationExpression -> AnyTokens
  ReprExpression -> AnyTokens
  TupleExpression -> Delimited "{" "}"
  NamedTupleExpression -> Delimited "{" "}"
  NamedField -> Prefix []
  ConstructionExpression -> AnyTokens
  UpdateExpression -> AnyTokens
  ListExpression -> Delimited "[" "]"
  VectorExpression -> Delimited "<" ">"
  LazyExpression -> Prefix ["~"]
  IfExpression -> Prefix ["if"]
  LetExpression -> Prefix ["let"]
  BindingBlock -> Delimited "{" "}"
  LocalBinding -> AnyTokens
  LambdaExpression -> Prefix ["fn"]
  MatchExpression -> Prefix ["match"]
  MatchArm -> Prefix ["|"]
  PatternList -> AnyTokens
  ConstructorPattern -> Prefix []
  TuplePattern -> Delimited "{" "}"
  NamedPattern -> Delimited "{" "}"
  PatternField -> Prefix []
  LiteralPattern -> LiteralToken
  VariablePattern -> IdentifierToken
  HandleExpression -> Prefix ["handle"]
  InstallationTelescope -> Delimited "{" "}"
  Installation -> Prefix []
  UnpackExpression -> Prefix ["unpack"]
  ActionExpression -> Prefix ["action"]
  ActionBlock -> Delimited "{" "}"
  ActionBind -> Prefix []
  ActionLet -> Prefix []
  ActionStatement -> AnyTokens
  LawExpression -> AnyTokens
  EqualityProposition -> AnyTokens
  ErrorSyntax -> AnyTokens

-- Empty kind lists in individual slots mean the grammatical family of the
-- role, never an arbitrary declaration masquerading as an expression/type.
roleAcceptsKind :: ChildRole -> SyntaxKind -> Bool
roleAcceptsKind role kind = case role of
  KeywordRole -> False
  NameRole -> kind `elem` [NameReference,OperatorReference,ModuleName]
  OperatorRole -> kind==OperatorReference
  DelimiterRole -> False
  TriviaRole -> False
  LiteralRole -> False
  DeclarationRole -> declaration || kind `elem` [LocalBinding,BindingBlock]
  MemberRole -> declaration || kind `elem` [LawDeclaration,DeriveDeclaration,HandlerReturn,HandlerFinally,LocalBinding,MethodDeclaration,ExternDeclaration,InvariantDeclaration]
  ParameterRole -> kind `elem` [ParameterList,ImplicitParameterList,Parameter,BinderList,QuantifiedBinder]
  TypeRole -> typ || kind `elem` [ReturnClause,ArgumentList,EffectRow,RowTail]
  ValueRole -> expression || kind `elem` [EqualityProposition,InstallationTelescope]
  BodyRole -> expression || kind `elem` [DataBody,DeclarationBlock,ActionBlock,LawExpression]
  FieldRole -> kind `elem` [FieldDeclaration,SpreadField,RecordTypeField,NamedField,NamedTupleExpression,PatternField,Installation]
  ElementRole -> expression || kind `elem` [ArgumentList,ImportFilter,ConstructorDeclaration,MatchArm,ActionBind,ActionLet,ActionStatement]
  PatternRole -> kind `elem` [PatternList,ConstructorPattern,TuplePattern,NamedPattern,LiteralPattern,VariablePattern,ParenthesizedExpression,ListExpression,VectorExpression]
  ConditionRole -> expression
  ThenRole -> expression
  ElseRole -> expression
  ScrutineeRole -> expression
  HeaderRole -> kind `elem` [ModuleHeader,ImportDeclaration,OpenDeclaration,ExportDeclaration,DefaultTarget,RequiresClause,ExtendsClause,ImplementsClause,PlacementClause,DerivingClause,InstanceTag,TargetQualifier]
  ErrorRole -> kind==ErrorSyntax
  where
    declaration = kind `elem` [PrivateDeclaration,OpaqueDeclaration,TypeDeclaration,PrimitiveDeclaration,FunctionDeclaration,ActionDeclaration,ValueDeclaration,StructureDeclaration,InstanceDeclaration,ReprDeclaration,EffectDeclaration,HandlerDeclaration,ClassDeclaration,TargetDeclaration,FixityDeclaration]
    typ = kind `elem` [TypeApplication,UniverseType,ArrowType,ProductType,SumType,ForallType,ExistsType,DependentBinder,RecordType,EffectType,ProjectionExpression,ParenthesizedExpression,TupleExpression,LiteralExpression]
    expression = kind `elem` [NameReference,OperatorReference,LiteralExpression,ProjectionExpression,ParenthesizedExpression,ApplicationExpression,InfixChain,PrefixExpression,AnnotationExpression,ReprExpression,TupleExpression,NamedTupleExpression,ConstructionExpression,UpdateExpression,ListExpression,VectorExpression,LazyExpression,IfExpression,LetExpression,LambdaExpression,MatchExpression,HandleExpression,UnpackExpression,ActionExpression,RecordType]
