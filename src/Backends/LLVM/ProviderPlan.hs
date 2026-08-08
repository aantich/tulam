-- | Checked declarative configuration for the LLVM native provider.
--
-- The provider schema is expressed in Backend.LLVM.Native using the ordinary
-- LLVMRepresentation algebra.  This module validates and freezes those target
-- instances into the generic immutable provider contract.
module Backends.LLVM.ProviderPlan
  ( LLVMProviderPlan
  , LLVMProviderProblem(..)
  , buildLLVMProviderPlan
  , llvmValueType
  , llvmReturnType
  , llvmExternMap
  , llvmCLMValueTypes
  , restrictLLVMProviderPlan
  ) where

import Backends.LLVM.CLMToLIR
  ( ExternInfo
  , ExternMap
  , buildExternMapWith
  )
import Backends.LLVM.LIR (LType(..))
import Compiler.TargetProvider
import Surface

import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as Map
import qualified Data.HashSet as Set
import Data.List (isPrefixOf, nub, sort)

type LLVMProviderPlan = TargetProviderPlan LType ExternInfo

data LLVMProviderProblem = LLVMProviderProblem
  { llvmProviderProblemSummary :: String
  , llvmProviderProblemDetail :: String
  } deriving (Show, Eq)

buildLLVMProviderPlan
  :: Name
  -- The environment adapter supplies canonical requirements and the already
  -- selected target overlay.  The provider itself never inspects Environment.
  -> HashMap Name Lambda
  -> HashMap Name Lambda
  -> HashMap Name ([Var], Expr, Maybe (Name, String))
  -> Either [LLVMProviderProblem] LLVMProviderPlan
buildLLVMProviderPlan targetName canonicalRequirements targetImplementations
    externDeclarations = do
  representations <- buildRepresentationMap targetName canonicalRequirements
    targetImplementations
  let partialPlan = TargetProviderPlan
        { providerTargetProfile = TargetProfileId targetName
        , providerTypeRepresentations = representations
        -- Canonical aggregates use the native tagged heap-object ABI unless a
        -- checked target representation overrides it.
        , providerDefaultRepresentation = LayoutRep LTPtr LTPtr
        , providerOperations = Map.empty
        }
      valueResolver = Right . llvmValueType partialPlan
      returnResolver = Right . llvmReturnType partialPlan
  externs <- case buildExternMapWith valueResolver returnResolver
      externDeclarations of
    Left problems -> Left
      [ LLVMProviderProblem "invalid LLVM extern mapping" problem
      | problem <- problems
      ]
    Right result -> Right result
  pure partialPlan
    { providerOperations = Map.fromList
        [ (ProviderOperationId name, info)
        | (name, info) <- Map.toList externs
        ]
    }

llvmValueType :: LLVMProviderPlan -> Expr -> LType
llvmValueType plan expression = providerValueStorage
  (lookupLayoutRep (semanticTypeId (stripType expression)) plan)

llvmReturnType :: LLVMProviderPlan -> Expr -> LType
llvmReturnType plan expression = case stripType expression of
  -- A Pi in result position is a first-class function value, represented by
  -- the uniform closure object. Its codomain describes invocation, not the
  -- ABI of the function returning that closure.
  Pi _ _ _ -> LTPtr
  EffType _ resultType -> llvmReturnType plan resultType
  resultType -> providerReturnStorage
    (lookupLayoutRep (semanticTypeId resultType) plan)

llvmExternMap :: LLVMProviderPlan -> ExternMap
llvmExternMap = Map.fromList . map unwrap . Map.toList . providerOperations
  where
    unwrap (ProviderOperationId name, info) = (name, info)

-- | Validate a target as one coherent declarative schema, then freeze only the
-- operations reachable from a closed artifact. Supporting declarations such
-- as the contiguous-container length schema participate in validation without
-- becoming executable dependencies when the artifact does not reference them.
restrictLLVMProviderPlan :: Set.HashSet Name -> LLVMProviderPlan -> LLVMProviderPlan
restrictLLVMProviderPlan reachable plan = plan
  { providerOperations = Map.filterWithKey
      (\(ProviderOperationId name) _ -> Set.member name reachable)
      (providerOperations plan)
  }

-- | Atomic checked representation choices for nested RuntimeCore binders and
-- type annotations. Parameterized/aggregate types retain the provider default;
-- only exact atomic identities belong in this lookup table.
llvmCLMValueTypes :: LLVMProviderPlan -> HashMap Name LType
llvmCLMValueTypes plan = Map.fromList
  [ (typeName, providerValueStorage representation)
  | (SemanticTypeId typeName, representation) <-
      Map.toList (providerTypeRepresentations plan)
  , all (`notElem` ['(', ')', ',']) typeName
  ]

buildRepresentationMap
  :: Name
  -> HashMap Name Lambda
  -> HashMap Name Lambda
  -> Either [LLVMProviderProblem]
       (HashMap SemanticTypeId (LayoutRep LType))
buildRepresentationMap targetName canonicalRequirements targetMap
  | Map.null targetMap = Left [LLVMProviderProblem "missing target provider"
      ("Target '" ++ targetName ++ "' has no checked implementation overlay.")]
  | otherwise =
      let requiredTypes = memberTypes valueMember canonicalRequirements
            ++ memberTypes returnMember canonicalRequirements
          implementedTypes = memberTypes valueMember targetMap
            ++ memberTypes returnMember targetMap
          declaredTypes = sort (nub (requiredTypes ++ implementedTypes))
          results = map (representationFor targetName targetMap) declaredTypes
          problems = concat [issues | Left issues <- results]
          entries = [entry | Right entry <- results]
      in if null declaredTypes
          then Left [LLVMProviderProblem "missing LLVM representation schema"
            "Backend.LLVM.Native must declare LLVMRepresentation instances."]
          else if null problems
            then Right (Map.fromList entries)
            else Left problems

memberTypes :: Name -> HashMap Name Lambda -> [Name]
memberTypes member implementations =
  [ drop (length prefix) key
  | key <- Map.keys implementations
  , prefix `isPrefixOf` key
  , '\0' `notElem` drop (length prefix) key
  ]
  where
    prefix = member ++ "\0"

representationFor
  :: Name
  -> HashMap Name Lambda
  -> Name
  -> Either [LLVMProviderProblem]
       (SemanticTypeId, LayoutRep LType)
representationFor targetName targetMap typeName = case (valueResult, returnResult) of
  (Right valueStorage, Right returnStorage) -> Right
    (SemanticTypeId typeName, LayoutRep valueStorage returnStorage)
  _ -> Left (leftProblems valueResult ++ leftProblems returnResult)
  where
    valueResult = memberStorage valueMember
    returnResult = memberStorage returnMember
    memberStorage member = case Map.lookup
        (providerMemberKey member typeName) targetMap of
      Nothing -> Left [LLVMProviderProblem "incomplete LLVM representation"
        ("LLVMRepresentation(" ++ typeName ++ ") does not define "
          ++ member ++ " for target '" ++ targetName ++ "'.")]
      Just implementation -> case storageFromExpr (body implementation) of
        Nothing -> Left [LLVMProviderProblem "invalid LLVM storage descriptor"
          (member ++ " for LLVMRepresentation(" ++ typeName
            ++ ") must reduce to an LLVMStorage constructor.")]
        Just descriptor -> case storageType descriptor of
          Nothing -> Left [LLVMProviderProblem "unknown LLVM storage descriptor"
            ("LLVMRepresentation(" ++ typeName ++ ") uses " ++ descriptor ++ ".")]
          Just storage -> Right storage
    leftProblems (Left problems) = problems
    leftProblems (Right _) = []

valueMember, returnMember :: Name
valueMember = "llvmValueStorage"
returnMember = "llvmReturnStorage"

providerMemberKey :: Name -> Name -> Name
providerMemberKey member typeName = member ++ "\0" ++ typeName

storageFromExpr :: Expr -> Maybe Name
storageFromExpr expression = case expression of
  Id name -> Just name
  App (Id name) [] -> Just name
  Typed value _ -> storageFromExpr value
  LevelConstrained _ value -> storageFromExpr value
  PatternMatches [CaseOf [] (Function implementation) _] ->
    storageFromExpr (body implementation)
  Function implementation -> storageFromExpr (body implementation)
  _ -> Nothing

storageType :: Name -> Maybe LType
storageType descriptor = lookup descriptor
  [ ("LLVMVoid", LTVoid)
  , ("LLVMPtr", LTPtr)
  , ("LLVMBool", LTBool)
  , ("LLVMChar", LTChar)
  , ("LLVMI8", LTInt8)
  , ("LLVMI16", LTInt16)
  , ("LLVMI32", LTInt32)
  , ("LLVMI64", LTInt64)
  , ("LLVMU8", LTWord8)
  , ("LLVMU16", LTWord16)
  , ("LLVMU32", LTWord32)
  , ("LLVMU64", LTWord64)
  , ("LLVMF32", LTFloat32)
  , ("LLVMF64", LTFloat64)
  ]

stripType :: Expr -> Expr
stripType expression = case expression of
  Typed value _ -> stripType value
  LevelConstrained _ value -> stripType value
  other -> other
