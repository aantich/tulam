{-# LANGUAGE DeriveGeneric #-}

-- | Total, target-neutral evaluation of the small reflection kernel used by
-- computed data declarations. User functions remain ordinary Tulam functions;
-- this evaluator supplies only the trusted TypeRep/TypeCode/DataCode
-- primitives and never executes target code or effects.
module Compiler.TypeComputation
  ( TypeComputationError(..)
  , materializeComputedData
  ) where

import qualified Data.HashMap.Strict as Map
import Data.HashMap.Strict (HashMap)
import qualified Data.List as List
import GHC.Generics (Generic)

import Compiler.SemanticType
import qualified ElabMetadata as EM
import Logs (SourceInfo(..))
import State
import Surface

data TypeComputationError
  = UnknownReflectedType Name
  | ReflectionShapeUnavailable Name
  | ExpectedCompileTimeValue Name
  | UnknownTypeComputation Name
  | InvalidTypeComputationArity Name Int Int
  | InvalidDataCodeResult Name Name
  | InvalidDataCodeParameterCount Name Int Int
  | InvalidDataCodeConstructor Name
  | InvalidDataCodeField Name Name
  | TypeComputationFuelExhausted
  | TypeComputationCodeError TypeCodeError
  deriving (Show, Eq, Generic)

data CompileValue
  = ReflectedType SemanticTypeDescriptor TypeCode
  | ReflectedCode TypeCode
  | ReflectedView TypeView
  | ReflectedShape DataShape
  | ReflectedData DataCode
  | ReflectedString String

materializeComputedData :: Environment -> Lambda -> Expr
                        -> Either TypeComputationError Lambda
materializeComputedData env declaration expression = do
  let typeContext = reverse (map name (params declaration))
  value <- evaluate env typeContext 256 Map.empty expression
  code <- case value of
    ReflectedData result -> pure result
    _ -> Left (ExpectedCompileTimeValue "DataCode")
  let declaredName = lamName declaration
      actualName = dataCodeName code
      expectedParameters = length (params declaration)
      actualParameters = length (dataCodeParameters code)
  if actualName /= declaredName
    then Left (InvalidDataCodeResult declaredName actualName)
    else pure ()
  if expectedParameters /= actualParameters
    then Left (InvalidDataCodeParameterCount declaredName expectedParameters
      actualParameters)
    else pure ()
  constructors' <- traverse (materializeConstructor declaration)
    (dataCodeConstructors code)
  pure declaration { body = Constructors constructors' }

evaluate :: Environment -> [Name] -> Int -> HashMap Name CompileValue -> Expr
         -> Either TypeComputationError CompileValue
evaluate _ _ fuel _ _ | fuel <= 0 = Left TypeComputationFuelExhausted
evaluate env context fuel locals expression = case strip expression of
  Id name -> maybe (Left (UnknownTypeComputation name)) pure (Map.lookup name locals)
  Lit (LString value) -> pure (ReflectedString value)
  App (Id "reflect") [typeExpression] -> do
    descriptor <- reflectedDescriptor env typeExpression
    code <- either (Left . TypeComputationCodeError) pure
      (typeCodeFromExpr context typeExpression)
    pure (ReflectedType descriptor (attachIdentity descriptor code))
  App (Id "typeCode") [argument] -> do
    (_, code) <- expectType =<< evaluate env context (fuel - 1) locals argument
    pure (ReflectedCode code)
  App (Id "typeView") [argument] -> do
    (descriptor, _) <- expectType =<< evaluate env context (fuel - 1) locals argument
    pure (ReflectedView (typeViewFromDescriptor descriptor))
  App (Id "dataShape") [argument] -> do
    (descriptor, _) <- expectType =<< evaluate env context (fuel - 1) locals argument
    code <- maybe
      (Left (ReflectionShapeUnavailable (semanticTypeName descriptor)))
      pure (dataCodeFromDescriptor descriptor)
    pure (ReflectedShape DataShape
      { dataShapeParameters = dataCodeParameters code
      , dataShapeConstructors = dataCodeConstructors code
      })
  App (Id "dataCode") [argument] -> do
    (descriptor, _) <- expectType =<< evaluate env context (fuel - 1) locals argument
    maybe (Left (ReflectionShapeUnavailable (semanticTypeName descriptor)))
      (pure . ReflectedData) (dataCodeFromDescriptor descriptor)
  App (Id "renameDataType") arguments -> withArguments env context fuel locals
    "renameDataType" 2 arguments $ \values -> case values of
      [ReflectedData code, ReflectedString newName] ->
        pure (ReflectedData code { dataCodeName = newName })
      _ -> Left (ExpectedCompileTimeValue "DataCode, String")
  App (Id "renameConstructor") arguments -> withArguments env context fuel locals
    "renameConstructor" 3 arguments $ \values -> case values of
      [ReflectedData code, ReflectedString oldName, ReflectedString newName] ->
        if any ((== oldName) . semanticConstructorName)
            (dataCodeConstructors code)
          then pure (ReflectedData code
            { dataCodeConstructors = map (rename oldName newName)
                (dataCodeConstructors code) })
          else Left (InvalidDataCodeConstructor oldName)
      _ -> Left (ExpectedCompileTimeValue "DataCode, String, String")
  App (Id "dropConstructor") arguments -> withArguments env context fuel locals
    "dropConstructor" 2 arguments $ \values -> case values of
      [ReflectedData code, ReflectedString constructorName] ->
        if any ((== constructorName) . semanticConstructorName)
            (dataCodeConstructors code)
          then pure (ReflectedData code { dataCodeConstructors = retag
            (filter ((/= constructorName) . semanticConstructorName)
              (dataCodeConstructors code)) })
          else Left (InvalidDataCodeConstructor constructorName)
      _ -> Left (ExpectedCompileTimeValue "DataCode, String")
  App (Id "addNullaryConstructor") arguments -> withArguments env context fuel locals
    "addNullaryConstructor" 2 arguments $ \values -> case values of
      [ReflectedData code, ReflectedString constructorName]
        | validConstructorName constructorName
        , not (any ((== constructorName) . semanticConstructorName)
            (dataCodeConstructors code)) ->
            pure (ReflectedData code { dataCodeConstructors = retag
              (dataCodeConstructors code ++ [emptyConstructor code constructorName]) })
        | otherwise -> Left (InvalidDataCodeConstructor constructorName)
      _ -> Left (ExpectedCompileTimeValue "DataCode, String")
  App (Id "replaceFieldType") arguments -> withArguments env context fuel locals
    "replaceFieldType" 4 arguments $ \values -> case values of
      [ReflectedData code, ReflectedString constructorName,
       ReflectedString fieldName, ReflectedCode replacement] ->
        ReflectedData <$> replaceField code constructorName fieldName replacement
      _ -> Left (ExpectedCompileTimeValue
        "DataCode, String, String, TypeCode")
  App (Id functionName) arguments -> do
    function <- maybe (Left (UnknownTypeComputation functionName)) pure
      (lookupLambda functionName env)
    let parameters = params function
    if length arguments /= length parameters
      then Left (InvalidTypeComputationArity functionName
        (length parameters) (length arguments))
      else do
        values <- traverse (evaluate env context (fuel - 1) locals) arguments
        let localBindings = Map.fromList (zip (map name parameters) values)
        evaluate env context (fuel - 1) (Map.union localBindings locals)
          (body function)
  other -> Left (UnknownTypeComputation (show other))
  where
    strip (Typed inner _) = strip inner
    strip (LevelConstrained _ inner) = strip inner
    strip inner = inner

withArguments :: Environment -> [Name] -> Int -> HashMap Name CompileValue
              -> Name -> Int
              -> [Expr] -> ([CompileValue] -> Either TypeComputationError CompileValue)
              -> Either TypeComputationError CompileValue
withArguments env context fuel locals functionName expected arguments continuation
  | length arguments /= expected = Left (InvalidTypeComputationArity functionName
      expected (length arguments))
  | otherwise = traverse (evaluate env context (fuel - 1) locals) arguments
      >>= continuation

reflectedDescriptor :: Environment -> Expr
                    -> Either TypeComputationError SemanticTypeDescriptor
reflectedDescriptor env expression = do
  typeName <- maybe (Left (UnknownReflectedType (show expression))) pure
    (typeHead expression)
  maybe (Left (UnknownReflectedType typeName)) pure
    (Map.lookup typeName (semanticTypes env))
  where
    typeHead (Id name) = Just name
    typeHead (App (Id name) _) = Just name
    typeHead (Typed _ annotation) = typeHead annotation
    typeHead (LevelConstrained _ inner) = typeHead inner
    typeHead _ = Nothing

expectType :: CompileValue
           -> Either TypeComputationError (SemanticTypeDescriptor, TypeCode)
expectType (ReflectedType descriptor code) = pure (descriptor, code)
expectType _ = Left (ExpectedCompileTimeValue "TypeRep")

rename :: Name -> Name -> SemanticConstructor -> SemanticConstructor
rename oldName newName constructor
  | semanticConstructorName constructor == oldName = constructor
      { semanticConstructorName = newName }
  | otherwise = constructor

retag :: [SemanticConstructor] -> [SemanticConstructor]
retag constructors' =
  [ constructor { semanticConstructorTag = index }
  | (index, constructor) <- zip [0 ..] constructors'
  ]

emptyConstructor :: DataCode -> Name -> SemanticConstructor
emptyConstructor code constructorName = SemanticConstructor
  { semanticConstructorId = EM.mkSemanticId EM.DeclarationIdentity Nothing
      SourceInteractive constructorName (length (dataCodeConstructors code))
  , semanticConstructorName = constructorName
  , semanticConstructorTag = length (dataCodeConstructors code)
  , semanticConstructorFields = []
  , semanticConstructorResult = TCNominal Nothing (dataCodeName code) []
  }

replaceField :: DataCode -> Name -> Name -> TypeCode
             -> Either TypeComputationError DataCode
replaceField code constructorName fieldName replacement = do
  constructor <- maybe (Left (InvalidDataCodeConstructor constructorName)) pure
    (List.find ((== constructorName) . semanticConstructorName)
      (dataCodeConstructors code))
  if any ((== Just fieldName) . semanticFieldName)
      (semanticConstructorFields constructor)
    then pure code { dataCodeConstructors = map updateConstructor
      (dataCodeConstructors code) }
    else Left (InvalidDataCodeField constructorName fieldName)
  where
    updateConstructor constructor
      | semanticConstructorName constructor == constructorName = constructor
          { semanticConstructorFields = map updateField
              (semanticConstructorFields constructor) }
      | otherwise = constructor
    updateField field
      | semanticFieldName field == Just fieldName = field
          { semanticFieldType = replacement }
      | otherwise = field

materializeConstructor :: Lambda -> SemanticConstructor
                       -> Either TypeComputationError Lambda
materializeConstructor declaration constructor = do
  let parameterContext = reverse (map name (params declaration))
  fields <- materializeFields parameterContext (semanticConstructorFields constructor)
  let declarationResult = if null (params declaration)
        then Id (lamName declaration)
        else App (Id (lamName declaration)) (map (Id . name) (params declaration))
  pure (mkLambda (semanticConstructorName constructor) fields UNDEFINED
    declarationResult) { lamSrcInfo = lamSrcInfo declaration }

materializeFields :: [Name] -> [SemanticField]
                  -> Either TypeComputationError [Var]
materializeFields _ [] = pure []
materializeFields context (field : rest) = do
  fieldType <- either (Left . TypeComputationCodeError) pure
    (typeCodeToExpr context (semanticFieldType field))
  let fieldName = maybe ("field" ++ show (semanticFieldIndex field)) id
        (semanticFieldName field)
      variableType = if semanticFieldRuntimeRelevant field
        then fieldType else Implicit fieldType
      variable = Var fieldName variableType UNDEFINED
      nextContext = fieldName : context
  remaining <- materializeFields nextContext rest
  pure (variable : remaining)

validConstructorName :: Name -> Bool
validConstructorName (first : _) = first >= 'A' && first <= 'Z'
validConstructorName [] = False

attachIdentity :: SemanticTypeDescriptor -> TypeCode -> TypeCode
attachIdentity descriptor code = case code of
  TCNominal Nothing typeName arguments
    | typeName == semanticTypeName descriptor ->
        TCNominal (Just (semanticTypeId descriptor)) typeName arguments
  _ -> code
