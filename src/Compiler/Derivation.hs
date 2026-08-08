{-# LANGUAGE DeriveGeneric #-}

-- | Compile-time execution of algebra-owned derive templates. The compiler
-- handles the phase-scoped derivation capability and the typed structural-plan
-- primitives declared by the standard library. Which operations a recipe uses
-- remains entirely owned by the Tulam algebra's derive block.
module Compiler.Derivation
  ( DerivationResult(..)
  , DerivationError(..)
  , DerivationTrace(..)
  , deriveFromTemplates
  ) where

import Data.Binary (Binary)
import qualified Data.HashMap.Strict as Map
import Data.HashMap.Strict (HashMap)
import qualified Data.List as List
import qualified Data.Set as Set
import GHC.Generics (Generic)

import Compiler.SemanticType
import Evidence (EvidenceResolution(..), resolveEvidence)
import State
import Surface

data DerivationError
  = DeriveUnknownType Name
  | DeriveUnsupportedCategory Name TypeCategory
  | DeriveOpaqueShape Name
  | DeriveOpenClass Name ClassModifier
  | DeriveNonLeafClass Name [Name]
  | DeriveMalformedDescriptor Name TypeCodeError
  | DeriveUnresolvedClosedEvidence Name Expr
  | DeriveEscapingEvidence Name Expr
  | DeriveRejected Name Expr
  | DeriveMalformedEffect Name
  | DeriveRequiresContract [Expr] [Expr]
  | DeriveResidualReflection Name
  deriving (Show, Eq, Generic)

instance Binary DerivationError

data DerivationTrace = DerivationTrace
  { derivationTraceMethod :: Name
  , derivationTracePrimitive :: Name
  , derivationTraceConstructors :: !Int
  , derivationTraceFields :: !Int
  } deriving (Show, Eq, Generic)

instance Binary DerivationTrace

data DerivationResult = DerivationResult
  { derivationMembers :: [Expr]
  , derivationRequirements :: [Expr]
  , derivationTraces :: [DerivationTrace]
  } deriving (Show, Eq, Generic)

instance Binary DerivationResult

data StructuralPlan
  = EqualityPlan
  | OrderingPlan
  | ShowPlan
  | HashPlan
  deriving (Show, Eq)

data Expansion = Expansion
  { expansionExpr :: Expr
  , expansionRequirements :: [Expr]
  , expansionTraces :: [DerivationTrace]
  }

deriveFromTemplates :: Environment -> Expr -> [Expr] -> [Expr]
                    -> Either DerivationError DerivationResult
deriveFromTemplates env instanceType templates declaredRequirements = do
  (typeName, typeArguments) <- maybe (Left (DeriveUnknownType
      (semanticTypeKey instanceType))) Right (typeApplication instanceType)
  descriptor <- maybe (Left (DeriveUnknownType typeName)) Right
    (Map.lookup typeName (semanticTypes env))
  case semanticTypeCategory descriptor of
    DataType -> pure ()
    ClassType ClassSealed -> case directSubclasses env typeName of
      [] -> pure ()
      subclasses -> Left (DeriveNonLeafClass typeName subclasses)
    ClassType modifier -> Left (DeriveOpenClass typeName modifier)
    OpaqueType -> Left (DeriveOpaqueShape typeName)
    category -> Left (DeriveUnsupportedCategory typeName category)
  if null (semanticTypeConstructors descriptor)
    then Left (DeriveOpaqueShape typeName)
    else pure ()
  let parameterNames =
        [ name | SemanticField (Just name) _ _ _ <- semanticTypeParameters descriptor ]
      substitutions = Map.fromList (zip parameterNames typeArguments)
      instantiated = instantiateDescriptorFields descriptor substitutions
  fieldsByConstructor <- either
    (Left . DeriveMalformedDescriptor typeName) Right instantiated
  expansions <- traverse
    (expandMember env descriptor instanceType fieldsByConstructor)
    templates
  let inferred = stableNub (concatMap expansionRequirements expansions)
      missingContract
        | null declaredRequirements = []
        | otherwise = filter (not . entailedBy declaredRequirements) inferred
      finalRequirements
        | null declaredRequirements = inferred
        | otherwise = declaredRequirements
  if null missingContract
    then pure DerivationResult
      { derivationMembers = map expansionExpr expansions
      , derivationRequirements = finalRequirements
      , derivationTraces = concatMap expansionTraces expansions
      }
    else Left (DeriveRequiresContract declaredRequirements inferred)
  where
    entailedBy declared inferred = any (sameRequirement inferred) declared

directSubclasses :: Environment -> Name -> [Name]
directSubclasses env parentName = List.sort
  [ childName
  | (childName, metadata) <- Map.toList (classDecls env)
  , cmParent metadata == Just parentName
  ]

expandMember :: Environment -> SemanticTypeDescriptor -> Expr
             -> [(SemanticConstructor, [(Bool, Expr)])]
             -> Expr -> Either DerivationError Expansion
expandMember env descriptor instanceType constructors expression =
  case expression of
    Function template -> do
      let specialized = substituteLambda
            (templateCarrierSubstitution instanceType template) template
      (expandedBody, requirements, traces) <- expandExpr env descriptor
        instanceType constructors (lamName template) (body specialized)
      if containsReflectionPrimitive expandedBody
        then Left (DeriveResidualReflection (lamName template))
        else pure Expansion
          { expansionExpr = Function specialized
              { body = expandedBody
              , lamRequires = stableNub (lamRequires specialized ++ requirements)
              }
          , expansionRequirements = requirements
          , expansionTraces = traces
          }
    _ -> Left (DeriveResidualReflection "<non-function derive member>")

templateCarrierSubstitution :: Expr -> Lambda -> HashMap Name Expr
templateCarrierSubstitution instanceType template = Map.fromList
  [ (carrierName, instanceType)
  | variable <- params template
  , Just carrierName <- [carrierVariable (typ variable)]
  ]
  where
    carrierVariable expression = case expression of
      Id name | isTypeVariable name -> Just name
      Typed _ annotation -> carrierVariable annotation
      _ -> Nothing
    isTypeVariable (first : _) = first >= 'a' && first <= 'z'
    isTypeVariable [] = False

expandExpr :: Environment -> SemanticTypeDescriptor -> Expr
           -> [(SemanticConstructor, [(Bool, Expr)])] -> Name -> Expr
           -> Either DerivationError (Expr, [Expr], [DerivationTrace])
expandExpr env descriptor instanceType constructors methodName = go
  where
    go expression = case expression of
      App (Id "requireEvidence") [goal] -> do
        requirements <- requestEvidence env instanceType goal
        let trace = DerivationTrace methodName "requireEvidence" 0 0
        -- The evidence handle belongs to the compile-time recipe. Runtime
        -- calls generated by the recipe use the inferred lexical requirement.
        pure (Id "Unit", requirements, [trace])
      App (Id "rejectDerivation") [derivationError] ->
        Left (DeriveRejected methodName derivationError)
      App (Id "requireEvidence") _ ->
        Left (DeriveMalformedEffect "requireEvidence")
      App (Id "rejectDerivation") _ ->
        Left (DeriveMalformedEffect "rejectDerivation")
      _ -> case structuralCall expression of
        Just (plan, primitiveName, arguments) -> do
          generated <- buildPlan plan descriptor instanceType constructors arguments
          requirements <- inferRequirements env instanceType plan constructors
          let trace = DerivationTrace methodName primitiveName
                (length constructors) (sum (map (length . snd) constructors))
          pure (generated, requirements, [trace])
        Nothing -> descend expression

    descend expression = case expression of
      App function arguments -> do
        (function', functionReqs, functionTraces) <- go function
        argumentResults <- traverse go arguments
        pure ( App function' [result | (result, _, _) <- argumentResults]
             , stableNub (functionReqs ++ concat [reqs | (_, reqs, _) <- argumentResults])
             , functionTraces ++ concat [traces | (_, _, traces) <- argumentResults]
             )
      Function lambda -> do
        (body', requirements, traces) <- go (body lambda)
        pure (Function lambda { body = body' }, requirements, traces)
      PatternMatches cases -> combine PatternMatches cases
      CaseOf patterns bodyExpression source -> do
        (body', requirements, traces) <- go bodyExpression
        pure (CaseOf patterns body' source, requirements, traces)
      ExpandedCase checks bodyExpression source -> do
        (body', requirements, traces) <- go bodyExpression
        pure (ExpandedCase checks body' source, requirements, traces)
      IfThenElse condition trueBranch falseBranch -> do
        results <- traverse go [condition, trueBranch, falseBranch]
        case results of
          [(condition', cr, ct), (true', tr, tt), (false', fr, ft)] ->
            pure (IfThenElse condition' true' false', stableNub (cr ++ tr ++ fr),
              ct ++ tt ++ ft)
          _ -> pure (expression, [], [])
      LetIn bindings bodyExpression -> do
        bindingResults <- traverse (\(variable, value) -> do
          (value', requirements, traces) <- go value
          pure ((variable, value'), requirements, traces)) bindings
        (body', bodyRequirements, bodyTraces) <- go bodyExpression
        pure (LetIn [binding | (binding, _, _) <- bindingResults] body',
          stableNub (concat [reqs | (_, reqs, _) <- bindingResults] ++ bodyRequirements),
          concat [traces | (_, _, traces) <- bindingResults] ++ bodyTraces)
      Typed inner annotation -> do
        (inner', requirements, traces) <- go inner
        pure (Typed inner' annotation, requirements, traces)
      NTuple fields -> do
        results <- traverse (\(fieldName, value) -> do
          (value', requirements, traces) <- go value
          pure ((fieldName, value'), requirements, traces)) fields
        pure (NTuple [field | (field, _, _) <- results],
          stableNub (concat [reqs | (_, reqs, _) <- results]),
          concat [traces | (_, _, traces) <- results])
      ConTuple tag values -> do
        results <- traverse go values
        pure (ConTuple tag [value | (value, _, _) <- results],
          stableNub (concat [reqs | (_, reqs, _) <- results]),
          concat [traces | (_, _, traces) <- results])
      UnaryOp operator inner -> do
        (inner', requirements, traces) <- go inner
        pure (UnaryOp operator inner', requirements, traces)
      BinaryOp operator left right -> do
        (left', lr, lt) <- go left
        (right', rr, rt) <- go right
        pure (BinaryOp operator left' right', stableNub (lr ++ rr), lt ++ rt)
      other -> pure (other, [], [])

    combine constructor expressions = do
      results <- traverse go expressions
      pure (constructor [result | (result, _, _) <- results],
        stableNub (concat [reqs | (_, reqs, _) <- results]),
        concat [traces | (_, _, traces) <- results])

structuralCall :: Expr -> Maybe (StructuralPlan, Name, [Expr])
structuralCall expression = case expression of
  App (Id "structuralEq") arguments ->
    Just (EqualityPlan, "structuralEq", arguments)
  App (Id "structuralCompare") arguments ->
    Just (OrderingPlan, "structuralCompare", arguments)
  App (Id "structuralShow") arguments ->
    Just (ShowPlan, "structuralShow", arguments)
  App (Id "structuralHash") arguments ->
    Just (HashPlan, "structuralHash", arguments)
  _ -> Nothing

containsReflectionPrimitive :: Expr -> Bool
containsReflectionPrimitive expression = case expression of
  App (Id "requireEvidence") _ -> True
  App (Id "rejectDerivation") _ -> True
  _ -> case structuralCall expression of
    Just _ -> True
    Nothing -> any containsReflectionPrimitive (children expression)
  where
    children value = case value of
      App function arguments -> function : arguments
      Function lambda -> [body lambda]
      PatternMatches cases -> cases
      CaseOf _ result _ -> [result]
      ExpandedCase checks result _ -> checks ++ [result]
      IfThenElse condition yes no -> [condition, yes, no]
      LetIn bindings result -> map snd bindings ++ [result]
      Typed inner _ -> [inner]
      NTuple fields -> map snd fields
      ConTuple _ values -> values
      UnaryOp _ inner -> [inner]
      BinaryOp _ left right -> [left, right]
      _ -> []

buildPlan :: StructuralPlan -> SemanticTypeDescriptor -> Expr
          -> [(SemanticConstructor, [(Bool, Expr)])] -> [Expr]
          -> Either DerivationError Expr
buildPlan plan descriptor instanceType constructors arguments = case (plan, arguments) of
  (EqualityPlan, [left, right]) -> equalityExpression
    <$> scrutineeName left <*> scrutineeName right
  (EqualityPlan, [_rep, left, right]) -> equalityExpression
    <$> scrutineeName left <*> scrutineeName right
  (OrderingPlan, [left, right]) -> orderingExpression
    <$> scrutineeName left <*> scrutineeName right
  (OrderingPlan, [_rep, left, right]) -> orderingExpression
    <$> scrutineeName left <*> scrutineeName right
  (ShowPlan, [value]) -> showExpression <$> scrutineeName value
  (ShowPlan, [_rep, value]) -> showExpression <$> scrutineeName value
  (HashPlan, [value]) -> hashExpression <$> scrutineeName value
  (HashPlan, [_rep, value]) -> hashExpression <$> scrutineeName value
  _ -> Left (DeriveResidualReflection (semanticTypeName descriptor))
  where
    source = semanticTypeSource descriptor
    runtimeFields = map (filterRuntimeFields . snd) constructors

    equalityExpression leftName rightName = PatternMatches
      (zipWith (sameEqualityCase leftName rightName) constructors runtimeFields
        ++ [CaseOf [] (Id "False") source])

    sameEqualityCase leftName rightName (constructor, _) fields =
      let leftNames = generatedNames "eq_left" constructor fields
          rightNames = generatedNames "eq_right" constructor fields
          comparisons = zipWith (\l r ->
              Typed (App (Id "==") [Id l, Id r]) (Id "Bool"))
            leftNames rightNames
      in CaseOf
          [ Var leftName instanceType
              (constructorPattern constructor (zip leftNames fields))
          , Var rightName instanceType
              (constructorPattern constructor (zip rightNames fields))
          ]
          (allTrue comparisons) source

    orderingExpression leftName rightName = PatternMatches
      [ CaseOf
          [ Var leftName instanceType
              (constructorPattern leftConstructor (zip leftNames leftFields))
          , Var rightName instanceType
              (constructorPattern rightConstructor (zip rightNames rightFields))
          ]
          (case compare leftIndex rightIndex of
            LT -> Id "LessThan"
            GT -> Id "GreaterThan"
            EQ -> lexicographic (zip leftNames rightNames)) source
      | (leftIndex, ((leftConstructor, _), leftFields)) <- zip [0 :: Int ..]
          (zip constructors runtimeFields)
      , (rightIndex, ((rightConstructor, _), rightFields)) <- zip [0 :: Int ..]
          (zip constructors runtimeFields)
      , let leftNames = generatedNames "ord_left" leftConstructor leftFields
      , let rightNames = generatedNames "ord_right" rightConstructor rightFields
      ]

    showExpression valueName = PatternMatches
      [ let fieldNames = generatedNames "show" constructor fields
            rendered = case fieldNames of
              [] -> Lit (LString (semanticConstructorName constructor))
              _ -> concatStrings
                ([Lit (LString (semanticConstructorName constructor ++ "("))]
                  ++ intersperseString ", " (map (\fieldName ->
                    Typed (App (Id "show") [Id fieldName]) (Id "String"))
                    fieldNames)
                  ++ [Lit (LString ")")])
        in CaseOf [Var valueName instanceType
              (constructorPattern constructor (zip fieldNames fields))] rendered source
      | ((constructor, _), fields) <- zip constructors runtimeFields
      ]

    hashExpression valueName = PatternMatches
      [ let fieldNames = generatedNames "hash" constructor fields
            initialHash = Lit (LInt (semanticConstructorTag constructor * 31))
            hashed = foldl (\acc fieldName ->
                BinaryOp "+" (BinaryOp "*" acc (Lit (LInt 31)))
                  (Typed (App (Id "hash") [Id fieldName]) (Id "Int")))
                initialHash fieldNames
        in CaseOf [Var valueName instanceType
              (constructorPattern constructor (zip fieldNames fields))] hashed source
      | ((constructor, _), fields) <- zip constructors runtimeFields
      ]

    filterRuntimeFields = map snd . filter fst
    constructorPattern constructor namedFields = case namedFields of
      [] -> Id (semanticConstructorName constructor)
      _ -> App (Id (semanticConstructorName constructor))
        [Typed (Id fieldName) fieldType | (fieldName, fieldType) <- namedFields]
    generatedNames prefix constructor fields =
      [ "#$derive_" ++ prefix ++ "_" ++ show (semanticConstructorTag constructor)
          ++ "_" ++ show index
      | (index, _) <- zip [0 :: Int ..] fields
      ]
    allTrue [] = Id "True"
    allTrue (comparison : rest) = IfThenElse comparison (allTrue rest) (Id "False")
    lexicographic [] = Id "Equal"
    lexicographic ((leftName, rightName) : rest) =
      let resultName = "#$derive_compare_result_" ++ show (length rest)
      in App (Function (mkLambda "" [Var resultName (Id "Ordering") UNDEFINED]
          (PatternMatches
            [ CaseOf [Var resultName (Id "Ordering") (Id "Equal")]
                (lexicographic rest) source
            , CaseOf [] (Id resultName) source
            ]) (Id "Ordering")))
          [Typed (App (Id "compare") [Id leftName, Id rightName])
            (Id "Ordering")]
    concatStrings [] = Lit (LString "")
    concatStrings [single] = single
    concatStrings (first : rest) = BinaryOp "<>" first (concatStrings rest)
    intersperseString _ [] = []
    intersperseString _ [single] = [single]
    intersperseString separator (first : rest) =
      first : Lit (LString separator) : intersperseString separator rest

    scrutineeName expression = case expression of
      Id name -> pure name
      Typed inner _ -> scrutineeName inner
      _ -> Left (DeriveResidualReflection (semanticTypeName descriptor))

inferRequirements :: Environment -> Expr -> StructuralPlan
                  -> [(SemanticConstructor, [(Bool, Expr)])]
                  -> Either DerivationError [Expr]
inferRequirements env instanceType plan constructors =
  stableNub <$> traverseRequirement candidates
  where
    structureName = case plan of
      EqualityPlan -> "Eq"
      OrderingPlan -> "Ord"
      ShowPlan -> "Show"
      HashPlan -> "Hashable"
    fields = concatMap (filterRuntimeFields . snd) constructors
    candidates = [App (Id structureName) [fieldType] | fieldType <- fields]
    freeHeadVariables = Set.fromList (freeTypeNames instanceType)

    traverseRequirement [] = pure []
    traverseRequirement (requirement@(App _ [fieldType]) : rest)
      | sameType fieldType instanceType = traverseRequirement rest
      | otherwise = case resolveEvidence structureName [fieldType] Nothing env of
          EvidenceResolved _ -> traverseRequirement rest
          EvidenceAmbiguous _ -> Left (DeriveUnresolvedClosedEvidence
            structureName fieldType)
          EvidenceMissing -> do
            let fieldVariables = Set.fromList (freeTypeNames fieldType)
            if Set.null fieldVariables
              then Left (DeriveUnresolvedClosedEvidence structureName fieldType)
              else if fieldVariables `Set.isSubsetOf` freeHeadVariables
                then (requirement :) <$> traverseRequirement rest
                else Left (DeriveEscapingEvidence structureName fieldType)
    traverseRequirement (_ : rest) = traverseRequirement rest

    filterRuntimeFields = map snd . filter fst

requestEvidence :: Environment -> Expr -> Expr
                -> Either DerivationError [Expr]
requestEvidence env instanceType goal =
  case evidenceRequirement goal of
    Nothing -> Left (DeriveMalformedEffect "requireEvidence")
    Just (structureName, typeArguments, normalizedGoal) ->
      case resolveEvidence structureName typeArguments Nothing env of
        EvidenceResolved _ -> pure []
        EvidenceAmbiguous _ -> Left
          (DeriveUnresolvedClosedEvidence structureName normalizedGoal)
        EvidenceMissing ->
          let goalVariables = Set.fromList (freeTypeNames normalizedGoal)
              headVariables = Set.fromList (freeTypeNames instanceType)
          in if Set.null goalVariables
              then Left (DeriveUnresolvedClosedEvidence
                structureName normalizedGoal)
              else if goalVariables `Set.isSubsetOf` headVariables
                then pure [normalizedGoal]
                else Left (DeriveEscapingEvidence structureName normalizedGoal)

evidenceRequirement :: Expr -> Maybe (Name, [Expr], Expr)
evidenceRequirement expression = case expression of
  Id structureName -> Just (structureName, [], expression)
  App (Id structureName) typeArguments ->
    Just (structureName, typeArguments, expression)
  NamedRef inner _ -> evidenceRequirement inner
  Typed inner _ -> evidenceRequirement inner
  LevelConstrained _ inner -> evidenceRequirement inner
  _ -> Nothing

instantiateDescriptorFields
  :: SemanticTypeDescriptor
  -> HashMap Name Expr
  -> Either TypeCodeError [(SemanticConstructor, [(Bool, Expr)])]
instantiateDescriptorFields descriptor substitutions =
  traverse instantiateConstructor (semanticTypeConstructors descriptor)
  where
    parameterNames =
      [ name | SemanticField (Just name) _ _ _ <- semanticTypeParameters descriptor ]
    parameterContext = reverse parameterNames
    instantiateConstructor constructor = do
      fields <- go parameterContext (semanticConstructorFields constructor)
      pure (constructor, fields)
    go _ [] = pure []
    go context (field : rest) = do
      expression <- typeCodeToExpr context (semanticFieldType field)
      remaining <- go (maybe context (: context) (semanticFieldName field)) rest
      pure ((semanticFieldRuntimeRelevant field,
        substituteType substitutions expression) : remaining)

substituteLambda :: HashMap Name Expr -> Lambda -> Lambda
substituteLambda substitutions lambda = lambda
  { params = map (\variable -> variable
      { typ = substituteType substitutions (typ variable) }) (params lambda)
  , body = substituteExpression substitutions (body lambda)
  , lamType = substituteType substitutions (lamType lambda)
  , lamRequires = map (substituteType substitutions) (lamRequires lambda)
  }

substituteExpression :: HashMap Name Expr -> Expr -> Expr
substituteExpression substitutions expression = case expression of
  Id name -> Map.findWithDefault expression name substitutions
  App function arguments -> App (substituteExpression substitutions function)
    (map (substituteExpression substitutions) arguments)
  Function lambda -> Function (substituteLambda substitutions lambda)
  PatternMatches cases -> PatternMatches (map (substituteExpression substitutions) cases)
  CaseOf patterns result source -> CaseOf
    [variable
      { typ = substituteType substitutions (typ variable)
      , val = substituteExpression substitutions (val variable)
      } | variable <- patterns]
    (substituteExpression substitutions result) source
  ExpandedCase checks result source -> ExpandedCase
    (map (substituteExpression substitutions) checks)
    (substituteExpression substitutions result) source
  IfThenElse condition yes no -> IfThenElse
    (substituteExpression substitutions condition)
    (substituteExpression substitutions yes)
    (substituteExpression substitutions no)
  LetIn bindings result -> LetIn
    [(variable { typ = substituteType substitutions (typ variable) },
      substituteExpression substitutions value) | (variable, value) <- bindings]
    (substituteExpression substitutions result)
  Typed inner annotation -> Typed (substituteExpression substitutions inner)
    (substituteType substitutions annotation)
  NTuple fields -> NTuple
    [(fieldName, substituteExpression substitutions value)
    | (fieldName, value) <- fields]
  ConTuple tag values -> ConTuple tag (map (substituteExpression substitutions) values)
  UnaryOp operator inner -> UnaryOp operator (substituteExpression substitutions inner)
  BinaryOp operator left right -> BinaryOp operator
    (substituteExpression substitutions left)
    (substituteExpression substitutions right)
  other -> other

substituteType :: HashMap Name Expr -> Expr -> Expr
substituteType substitutions expression = case expression of
  Id name -> Map.findWithDefault expression name substitutions
  App function arguments -> App (substituteType substitutions function)
    (map (substituteType substitutions) arguments)
  Pi binder domain codomain -> Pi binder
    (substituteType substitutions domain)
    (substituteType (maybe substitutions (`Map.delete` substitutions) binder) codomain)
  Sigma binder domain codomain -> Sigma binder
    (substituteType substitutions domain)
    (substituteType (maybe substitutions (`Map.delete` substitutions) binder) codomain)
  Telescope fields -> Telescope (goTelescope substitutions fields)
  RecordType fields isOpen -> RecordType
    [(fieldName, substituteType substitutions fieldType)
    | (fieldName, fieldType) <- fields] isOpen
  EffType row result -> EffType (substituteType substitutions row)
    (substituteType substitutions result)
  RowExtend label fieldType tailRow -> RowExtend label
    (substituteType substitutions fieldType)
    (substituteType substitutions tailRow)
  Implicit inner -> Implicit (substituteType substitutions inner)
  Typed inner annotation -> Typed (substituteType substitutions inner)
    (substituteType substitutions annotation)
  other -> other
  where
    goTelescope _ [] = []
    goTelescope scope ((binder, fieldType) : rest) =
      (binder, substituteType scope fieldType) :
        goTelescope (maybe scope (`Map.delete` scope) binder) rest

typeApplication :: Expr -> Maybe (Name, [Expr])
typeApplication expression = case expression of
  Id name -> Just (name, [])
  App (Id name) arguments -> Just (name, arguments)
  Typed _ annotation -> typeApplication annotation
  LevelConstrained _ inner -> typeApplication inner
  _ -> Nothing

freeTypeNames :: Expr -> [Name]
freeTypeNames expression = Set.toList (go Set.empty expression)
  where
    go bound value = case value of
      Id name
        | Set.member name bound -> Set.empty
        | startsLower name -> Set.singleton name
        | otherwise -> Set.empty
      App function arguments -> Set.unions (map (go bound) (function : arguments))
      Pi binder domain codomain -> go bound domain `Set.union`
        go (maybe bound (`Set.insert` bound) binder) codomain
      Sigma binder domain codomain -> go bound domain `Set.union`
        go (maybe bound (`Set.insert` bound) binder) codomain
      Telescope fields -> telescopeNames bound fields
      RecordType fields _ -> Set.unions [go bound fieldType | (_, fieldType) <- fields]
      EffType row result -> go bound row `Set.union` go bound result
      RowExtend _ fieldType tailRow -> go bound fieldType `Set.union` go bound tailRow
      Implicit inner -> go bound inner
      Typed inner annotation -> go bound inner `Set.union` go bound annotation
      _ -> Set.empty
    telescopeNames _ [] = Set.empty
    telescopeNames bound ((binder, fieldType) : rest) =
      go bound fieldType `Set.union`
        telescopeNames (maybe bound (`Set.insert` bound) binder) rest
    startsLower (first : _) = first >= 'a' && first <= 'z'
    startsLower [] = False

sameType :: Expr -> Expr -> Bool
sameType left right = semanticTypeKey left == semanticTypeKey right

sameRequirement :: Expr -> Expr -> Bool
sameRequirement left right = semanticTypeKey left == semanticTypeKey right

stableNub :: [Expr] -> [Expr]
stableNub = List.nubBy sameRequirement
