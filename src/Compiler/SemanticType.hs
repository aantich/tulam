{-# LANGUAGE DeriveGeneric #-}

-- | Target-neutral, checked type metadata shared by derivation, reflection,
-- interfaces, and runtime-metadata planning. This is intentionally not the
-- Surface AST and contains no storage layout or backend instruction facts.
module Compiler.SemanticType
  ( TypeVisibility(..)
  , TypeCategory(..)
  , TypeView(..)
  , DataShape(..)
  , TypeCode(..)
  , DataCode(..)
  , SemanticField(..)
  , SemanticConstructor(..)
  , SemanticMethod(..)
  , SemanticTypeDescriptor(..)
  , TypeCodeError(..)
  , typeCodeFromExpr
  , typeCodeToExpr
  , validateTypeCode
  , dataCodeFromDescriptor
  , typeViewFromDescriptor
  , descriptorForData
  , descriptorForPrimitive
  , descriptorForOpaque
  , descriptorForClass
  , publicTypeDescriptor
  , descriptorDependencies
  ) where

import Data.Binary (Binary)
import Data.Foldable (traverse_)
import qualified Data.List as List
import GHC.Generics (Generic)

import qualified ElabMetadata as EM
import Logs (SourceInfo)
import Surface

-- | Reflection authority is represented by which descriptor is present in an
-- environment. Private descriptors never enter an exported interface; opaque
-- descriptors enter it only after their local representation is removed.
data TypeVisibility
  = TypePublicTransparent
  | TypePublicOpaque
  | TypePrivate
  deriving (Show, Eq, Ord, Generic)

instance Binary TypeVisibility

data TypeCategory
  = DataType
  | PrimitiveType
  | OpaqueType
  | ClassType ClassModifier
  deriving (Show, Eq, Generic)

instance Binary TypeCategory

-- | Target-neutral public view of a checked nominal type. A view exposes
-- semantic structure only: it deliberately contains no size, alignment,
-- offset, calling-convention, or instruction-selection facts.
data TypeView
  = DataTypeView EM.SemanticId Name DataShape
  | PrimitiveTypeView EM.SemanticId Name [SemanticField]
  | OpaqueTypeView EM.SemanticId Name [SemanticField]
  | ClassTypeView EM.SemanticId Name ClassModifier [SemanticField]
      [SemanticMethod]
  deriving (Show, Eq, Generic)

instance Binary TypeView

-- | The transparent constructor shape available to compile-time reflection
-- and procedural derivation. Parameters and fields remain flat telescopes;
-- this layer must never encode them as nested pairs.
data DataShape = DataShape
  { dataShapeParameters :: [SemanticField]
  , dataShapeConstructors :: [SemanticConstructor]
  } deriving (Show, Eq, Generic)

instance Binary DataShape

-- | Predicative, scope-indexed semantic type code. 'TCBound 0' denotes the
-- innermost binder; callers validate codes with the number of binders in
-- scope. Names are retained only for free nominal references and diagnostics.
data TypeCode
  = TCUniverse Level
  | TCBound !Int
  | TCFree Name
  | TCNominal (Maybe EM.SemanticId) Name [TypeCode]
  | TCPi (Maybe Name) TypeCode TypeCode
  | TCTelescope [(Maybe Name, TypeCode)]
  | TCEffect TypeCode TypeCode
  | TCRowEmpty
  | TCRowExtend Name TypeCode TypeCode
  deriving (Show, Eq, Generic)

instance Binary TypeCode

-- | Constructor-level semantic data description. Unlike
-- 'SemanticTypeDescriptor', this is a pure, transformable compile-time value:
-- it contains no target layout and no methods or visibility authority.
data DataCode = DataCode
  { dataCodeName :: Name
  , dataCodeParameters :: [SemanticField]
  , dataCodeConstructors :: [SemanticConstructor]
  , dataCodeLevel :: Level
  } deriving (Show, Eq, Generic)

instance Binary DataCode

data SemanticField = SemanticField
  { semanticFieldName :: Maybe Name
  , semanticFieldType :: TypeCode
  , semanticFieldIndex :: !Int
  , semanticFieldRuntimeRelevant :: Bool
  } deriving (Show, Eq, Generic)

instance Binary SemanticField

data SemanticConstructor = SemanticConstructor
  { semanticConstructorId :: EM.SemanticId
  , semanticConstructorName :: Name
  , semanticConstructorTag :: !Int
  , semanticConstructorFields :: [SemanticField]
  , semanticConstructorResult :: TypeCode
  } deriving (Show, Eq, Generic)

instance Binary SemanticConstructor

data SemanticMethod = SemanticMethod
  { semanticMethodId :: EM.SemanticId
  , semanticMethodName :: Name
  , semanticMethodParameters :: [SemanticField]
  , semanticMethodResult :: TypeCode
  , semanticMethodModifier :: MethodModifier
  } deriving (Show, Eq, Generic)

instance Binary SemanticMethod

data SemanticTypeDescriptor = SemanticTypeDescriptor
  { semanticTypeId :: EM.SemanticId
  , semanticTypeName :: Name
  , semanticTypeLevel :: Level
  , semanticTypeParameters :: [SemanticField]
  , semanticTypeCategory :: TypeCategory
  , semanticTypeVisibility :: TypeVisibility
  , semanticTypeConstructors :: [SemanticConstructor]
  , semanticTypeMethods :: [SemanticMethod]
  -- | Present only while compiling inside the defining module. Exporting an
  -- opaque descriptor removes this code while preserving nominal identity.
  , semanticTypeLocalRepresentation :: Maybe TypeCode
  , semanticTypeSource :: SourceInfo
  } deriving (Show, Eq, Generic)

instance Binary SemanticTypeDescriptor

data TypeCodeError
  = UnsupportedTypeCode Expr
  | EscapingTypeBinder !Int !Int
  | NegativeTypeBinder !Int
  | UnboundTypeCodeName Name
  deriving (Show, Eq, Generic)

instance Binary TypeCodeError

-- | Convert a checked type expression to semantic code. The context is listed
-- innermost-first. Applications with a named head become one nominal node so
-- later consumers never recover semantic identity by parsing strings.
typeCodeFromExpr :: [Name] -> Expr -> Either TypeCodeError TypeCode
typeCodeFromExpr context expression = case strip expression of
  U level -> pure (TCUniverse level)
  Id name -> case List.elemIndex name context of
    Just index -> pure (TCBound index)
    Nothing -> pure (TCNominal Nothing name [])
  App (Id name) arguments ->
    TCNominal Nothing name <$> traverse (typeCodeFromExpr context) arguments
  App function arguments -> do
    functionCode <- typeCodeFromExpr context function
    argumentCodes <- traverse (typeCodeFromExpr context) arguments
    pure (foldl (\headCode argument -> TCNominal Nothing "#$apply" [headCode, argument])
      functionCode argumentCodes)
  Pi binder domain codomain -> do
    domainCode <- typeCodeFromExpr context domain
    codomainCode <- typeCodeFromExpr (maybe context (: context) binder) codomain
    pure (TCPi binder domainCode codomainCode)
  Sigma binder domain codomain ->
    typeCodeFromExpr context (Telescope [(binder, domain), (Nothing, codomain)])
  Telescope fields -> TCTelescope <$> telescopeCodes context fields
  NTuple fields -> TCTelescope <$> telescopeCodes context fields
  RecordType fields False -> TCTelescope <$> telescopeCodes context
    [(Just fieldName, fieldType) | (fieldName, fieldType) <- fields]
  EffType row result -> TCEffect
    <$> typeCodeFromExpr context row
    <*> typeCodeFromExpr context result
  RowEmpty -> pure TCRowEmpty
  RowExtend label fieldType tailRow -> TCRowExtend label
    <$> typeCodeFromExpr context fieldType
    <*> typeCodeFromExpr context tailRow
  other -> Left (UnsupportedTypeCode other)
  where
    strip (Typed inner _) = strip inner
    strip (Implicit inner) = strip inner
    strip (LevelConstrained _ inner) = strip inner
    strip inner = inner

    telescopeCodes _ [] = pure []
    telescopeCodes scope ((binder, fieldType) : rest) = do
      fieldCode <- typeCodeFromExpr scope fieldType
      restCodes <- telescopeCodes (maybe scope (: scope) binder) rest
      pure ((binder, fieldCode) : restCodes)

-- | Reconstruct a checked type expression. Generated binder names are stable
-- and hygienic; source names are diagnostic metadata rather than identity.
typeCodeToExpr :: [Name] -> TypeCode -> Either TypeCodeError Expr
typeCodeToExpr context code = case code of
  TCUniverse level -> pure (U level)
  TCBound index
    | index < 0 -> Left (NegativeTypeBinder index)
    | otherwise -> maybe (Left (EscapingTypeBinder index (length context)))
        (pure . Id) (atMay context index)
  TCFree name -> pure (Id name)
  TCNominal _ "#$apply" [functionCode, argumentCode] -> App
    <$> typeCodeToExpr context functionCode
    <*> (pure <$> typeCodeToExpr context argumentCode)
  TCNominal _ name [] -> pure (Id name)
  TCNominal _ name arguments -> App (Id name)
    <$> traverse (typeCodeToExpr context) arguments
  TCPi binder domain codomain -> do
    domainExpr <- typeCodeToExpr context domain
    let binderName = maybe (freshBinder context) id binder
    codomainExpr <- typeCodeToExpr
      (maybe context (const (binderName : context)) binder) codomain
    pure (Pi binder domainExpr codomainExpr)
  TCTelescope fields -> Telescope <$> telescopeExprs context fields
  TCEffect row result -> EffType
    <$> typeCodeToExpr context row
    <*> typeCodeToExpr context result
  TCRowEmpty -> pure RowEmpty
  TCRowExtend label fieldType tailRow -> RowExtend label
    <$> typeCodeToExpr context fieldType
    <*> typeCodeToExpr context tailRow
  where
    telescopeExprs _ [] = pure []
    telescopeExprs scope ((binder, fieldCode) : rest) = do
      fieldExpr <- typeCodeToExpr scope fieldCode
      let binderName = maybe (freshBinder scope) id binder
      restExprs <- telescopeExprs
        (maybe scope (const (binderName : scope)) binder) rest
      pure ((binder, fieldExpr) : restExprs)

    atMay xs index = case drop index xs of
      value : _ -> Just value
      [] -> Nothing
    freshBinder scope = "#$type_code_" ++ show (length scope)

validateTypeCode :: Int -> TypeCode -> Either TypeCodeError ()
validateTypeCode scopeDepth = go scopeDepth
  where
    go depth code = case code of
      TCUniverse _ -> pure ()
      TCBound index
        | index < 0 -> Left (NegativeTypeBinder index)
        | index >= depth -> Left (EscapingTypeBinder index depth)
        | otherwise -> pure ()
      TCFree _ -> pure ()
      TCNominal _ _ arguments -> traverse_ (go depth) arguments
      TCPi binder domain codomain ->
        go depth domain
          >> go (if binder == Nothing then depth else depth + 1) codomain
      TCTelescope fields -> validateFields depth fields
      TCEffect row result -> go depth row >> go depth result
      TCRowEmpty -> pure ()
      TCRowExtend _ fieldType tailRow -> go depth fieldType >> go depth tailRow
    validateFields _ [] = pure ()
    validateFields depth ((binder, fieldCode) : fields) =
      go depth fieldCode
        >> validateFields (if binder == Nothing then depth else depth + 1) fields

dataCodeFromDescriptor :: SemanticTypeDescriptor -> Maybe DataCode
dataCodeFromDescriptor descriptor = case semanticTypeCategory descriptor of
  DataType | not (null (semanticTypeConstructors descriptor)) -> Just DataCode
    { dataCodeName = semanticTypeName descriptor
    , dataCodeParameters = semanticTypeParameters descriptor
    , dataCodeConstructors = semanticTypeConstructors descriptor
    , dataCodeLevel = semanticTypeLevel descriptor
    }
  _ -> Nothing

typeViewFromDescriptor :: SemanticTypeDescriptor -> TypeView
typeViewFromDescriptor descriptor = case semanticTypeCategory descriptor of
  DataType -> DataTypeView typeId typeName DataShape
    { dataShapeParameters = semanticTypeParameters descriptor
    , dataShapeConstructors = semanticTypeConstructors descriptor
    }
  PrimitiveType -> PrimitiveTypeView typeId typeName parameters
  OpaqueType -> OpaqueTypeView typeId typeName parameters
  ClassType modifier -> ClassTypeView typeId typeName modifier parameters
    (semanticTypeMethods descriptor)
  where
    typeId = semanticTypeId descriptor
    typeName = semanticTypeName descriptor
    parameters = semanticTypeParameters descriptor

descriptorForData :: TypeVisibility -> Expr
                  -> Either TypeCodeError SemanticTypeDescriptor
descriptorForData visibility (SumType typeLambda) = do
  parameterFields <- fieldsFromVars [] (params typeLambda)
  constructors <- case body typeLambda of
    Constructors constructorLambdas -> traverse (uncurry constructor)
      (zip [0 ..] constructorLambdas)
    Exists _ payload -> do
      payloadCode <- typeCodeFromExpr parameterContext payload
      pure [SemanticConstructor
        (constructorId (lamName typeLambda) (lamSrcInfo typeLambda) 0)
        (lamName typeLambda) 0
        [SemanticField (Just "value") payloadCode 0 True]
        resultCode]
    other -> Left (UnsupportedTypeCode other)
  pure SemanticTypeDescriptor
    { semanticTypeId = typeId
    , semanticTypeName = lamName typeLambda
    , semanticTypeLevel = LConst 0
    , semanticTypeParameters = parameterFields
    , semanticTypeCategory = DataType
    , semanticTypeVisibility = visibility
    , semanticTypeConstructors = constructors
    , semanticTypeMethods = []
    , semanticTypeLocalRepresentation = Nothing
    , semanticTypeSource = lamSrcInfo typeLambda
    }
  where
    typeId = EM.mkSemanticId EM.DeclarationIdentity Nothing
      (lamSrcInfo typeLambda) (lamName typeLambda) 0
    parameterContext = reverse (map name (params typeLambda))
    resultExpr = if null (params typeLambda)
      then Id (lamName typeLambda)
      else App (Id (lamName typeLambda)) (map (Id . name) (params typeLambda))
    resultCode = either (const (TCNominal (Just typeId) (lamName typeLambda) [])) id
      (typeCodeFromExpr parameterContext resultExpr)
    constructor ordinal constructorLambda = do
      fieldCodes <- fieldsFromVars parameterContext (params constructorLambda)
      constructorResult <- typeCodeFromExpr
        (reverse (map name (params constructorLambda)) ++ parameterContext)
        (if lamType constructorLambda == UNDEFINED then resultExpr else lamType constructorLambda)
      pure SemanticConstructor
        { semanticConstructorId = constructorId (lamName constructorLambda)
            (lamSrcInfo constructorLambda) ordinal
        , semanticConstructorName = lamName constructorLambda
        , semanticConstructorTag = ordinal
        , semanticConstructorFields = fieldCodes
        , semanticConstructorResult = constructorResult
        }

descriptorForData _ expression = Left (UnsupportedTypeCode expression)

descriptorForPrimitive :: TypeVisibility -> Lambda -> SemanticTypeDescriptor
descriptorForPrimitive visibility typeLambda = SemanticTypeDescriptor
  { semanticTypeId = typeId
  , semanticTypeName = lamName typeLambda
  , semanticTypeLevel = LConst 0
  , semanticTypeParameters = either (const []) id
      (fieldsFromVars [] (params typeLambda))
  , semanticTypeCategory = PrimitiveType
  , semanticTypeVisibility = visibility
  , semanticTypeConstructors = []
  , semanticTypeMethods = []
  , semanticTypeLocalRepresentation = Nothing
  , semanticTypeSource = lamSrcInfo typeLambda
  }
  where
    typeId = EM.mkSemanticId EM.DeclarationIdentity Nothing
      (lamSrcInfo typeLambda) (lamName typeLambda) 0

descriptorForOpaque :: TypeVisibility -> Lambda -> Expr
                    -> Either TypeCodeError SemanticTypeDescriptor
descriptorForOpaque visibility typeLambda representation = do
  representationCode <- typeCodeFromExpr
    (reverse (map name (params typeLambda))) representation
  pure (descriptorForPrimitive visibility typeLambda)
    { semanticTypeCategory = OpaqueType
    , semanticTypeLocalRepresentation = Just representationCode
    }

descriptorForClass :: TypeVisibility -> Lambda -> ClassInfo -> [Var] -> [Lambda]
                   -> Either TypeCodeError SemanticTypeDescriptor
descriptorForClass visibility classLambda classInfo fields methods = do
  parameterFields <- fieldsFromVars [] (params classLambda)
  constructorFields <- fieldsFromVars parameterContext fields
  methodDescriptors <- traverse method methods
  pure SemanticTypeDescriptor
    { semanticTypeId = typeId
    , semanticTypeName = lamName classLambda
    , semanticTypeLevel = LConst 0
    , semanticTypeParameters = parameterFields
    , semanticTypeCategory = ClassType (classModifier classInfo)
    , semanticTypeVisibility = visibility
    , semanticTypeConstructors = [SemanticConstructor
        (constructorId (lamName classLambda) (lamSrcInfo classLambda) 0)
        (lamName classLambda) 0 constructorFields
        (TCNominal (Just typeId) (lamName classLambda) [])]
    , semanticTypeMethods = methodDescriptors
    , semanticTypeLocalRepresentation = Nothing
    , semanticTypeSource = lamSrcInfo classLambda
    }
  where
    typeId = EM.mkSemanticId EM.ClassIdentity Nothing
      (lamSrcInfo classLambda) (lamName classLambda) 0
    parameterContext = reverse (map name (params classLambda))
    method methodLambda = do
      parameterCodes <- fieldsFromVars parameterContext (params methodLambda)
      resultCode <- typeCodeFromExpr
        (reverse (map name (params methodLambda)) ++ parameterContext)
        (lamType methodLambda)
      pure SemanticMethod
        { semanticMethodId = EM.mkSemanticId EM.MethodIdentity (Just typeId)
            (lamSrcInfo methodLambda) (lamName methodLambda) 0
        , semanticMethodName = lamName methodLambda
        , semanticMethodParameters = parameterCodes
        , semanticMethodResult = resultCode
        , semanticMethodModifier = maybe MNone id
            (lookup (lamName methodLambda) (classMethodMods classInfo))
        }

publicTypeDescriptor :: SemanticTypeDescriptor -> Maybe SemanticTypeDescriptor
publicTypeDescriptor descriptor = case semanticTypeVisibility descriptor of
  TypePrivate -> Nothing
  TypePublicTransparent -> Just descriptor
  TypePublicOpaque -> Just descriptor
    { semanticTypeConstructors = []
    , semanticTypeMethods = []
    , semanticTypeLocalRepresentation = Nothing
    }

descriptorDependencies :: SemanticTypeDescriptor -> [Name]
descriptorDependencies descriptor = List.nub
  (concatMap codeDependencies allCodes)
  where
    allCodes = map semanticFieldType (semanticTypeParameters descriptor)
      ++ concatMap (map semanticFieldType . semanticConstructorFields)
          (semanticTypeConstructors descriptor)
      ++ map semanticConstructorResult (semanticTypeConstructors descriptor)
      ++ concatMap (map semanticFieldType . semanticMethodParameters)
          (semanticTypeMethods descriptor)
      ++ map semanticMethodResult (semanticTypeMethods descriptor)
      ++ maybe [] pure (semanticTypeLocalRepresentation descriptor)
    codeDependencies code = case code of
      TCUniverse _ -> []
      TCBound _ -> []
      TCFree name -> [name]
      TCNominal _ name arguments -> name : concatMap codeDependencies arguments
      TCPi _ domain codomain -> codeDependencies domain ++ codeDependencies codomain
      TCTelescope fields -> concatMap (codeDependencies . snd) fields
      TCEffect row result -> codeDependencies row ++ codeDependencies result
      TCRowEmpty -> []
      TCRowExtend _ fieldType tailRow ->
        codeDependencies fieldType ++ codeDependencies tailRow

fieldsFromVars :: [Name] -> [Var] -> Either TypeCodeError [SemanticField]
fieldsFromVars initialContext = go initialContext 0
  where
    go _ _ [] = pure []
    go context index (variable : rest) = do
      fieldCode <- typeCodeFromExpr context (typ variable)
      remaining <- go (name variable : context) (index + 1) rest
      pure (SemanticField
        { semanticFieldName = Just (name variable)
        , semanticFieldType = fieldCode
        , semanticFieldIndex = index
        , semanticFieldRuntimeRelevant = isRuntimeVar variable
        } : remaining)

constructorId :: Name -> SourceInfo -> Int -> EM.SemanticId
constructorId constructorName source ordinal =
  EM.mkSemanticId EM.DeclarationIdentity Nothing source constructorName ordinal
