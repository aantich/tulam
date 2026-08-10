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
  , llvmLifetimeRep
  , llvmExternMap
  , llvmCLMValueTypes
  , restrictLLVMProviderPlan
  ) where

import Backends.LLVM.CLMToLIR
  ( ExternInfo
  , ExternMap
  , buildExternMapWithOwnership
  )
import Backends.LLVM.LIR (LType(..))
import Compiler.TargetProvider
import Surface

import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as Map
import qualified Data.HashSet as Set
import Data.List (isPrefixOf, nub, sort)
import Data.Maybe (mapMaybe)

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
        , providerDefaultRepresentation = LayoutRep LTPtr LTPtr countedLifetime
        , providerOperations = Map.empty
        }
      valueResolver = Right . llvmValueType partialPlan
      returnResolver = Right . llvmReturnType partialPlan
      checkedResolver = Right . lifetimeNeedsCheck
        . llvmLifetimeRep partialPlan
  externs <- case buildExternMapWithOwnership valueResolver returnResolver
      checkedResolver checkedResolver externDeclarations of
    Left problems -> Left
      [ LLVMProviderProblem "invalid LLVM extern mapping" problem
      | problem <- problems
      ]
    Right result -> Right result
  pure partialPlan
    { providerOperations = Map.union
        (Map.fromList
          [ (ProviderOperationId name, info)
          | (name, info) <- Map.toList externs
          ])
        (literalEqualityAssociations targetImplementations externs)
    }

-- Literal matching is a semantic compiler operation, not an LLVM spelling.
-- Reuse the checked target Eq implementation to associate each supported
-- literal type with an inline instruction or runtime call. This keeps pattern
-- lowering declarative and gives future providers the same role identity.
literalEqualityAssociations
  :: HashMap Name Lambda
  -> HashMap Name ExternInfo
  -> HashMap ProviderOperationId ExternInfo
literalEqualityAssociations targetMap externs = Map.fromList (mapMaybe one
  (Map.toList targetMap))
  where
    one (key, implementation) = do
      typeName <- equalityInstanceType key
      operationName <- operationHead (body implementation)
      operation <- Map.lookup operationName externs
      pure (literalEqualityOperationId (SemanticTypeId typeName), operation)

    equalityInstanceType key = case stripPrefix "==\0" key of
      Just typeName
        | not (null typeName)
        , '\0' `notElem` typeName -> Just typeName
      _ -> Nothing

    stripPrefix prefix value
      | prefix `isPrefixOf` value = Just (drop (length prefix) value)
      | otherwise = Nothing

    operationHead expression = case expression of
      Id name -> Just name
      App headExpr _ -> operationHead headExpr
      Function lambda -> operationHead (body lambda)
      Action lambda -> operationHead (body lambda)
      PatternMatches alternatives -> firstJust (map operationHead alternatives)
      CaseOf _ result _ -> operationHead result
      ExpandedCase _ result _ -> operationHead result
      Typed value _ -> operationHead value
      LevelConstrained _ value -> operationHead value
      _ -> Nothing

    firstJust [] = Nothing
    firstJust (candidate:rest) = case candidate of
      Just value -> Just value
      Nothing -> firstJust rest

lifetimeNeedsCheck :: LifetimeRep -> Bool
lifetimeNeedsCheck lifetime = providerLifetimeClass lifetime `elem`
  [Dynamic, HostManaged, Foreign]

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

llvmLifetimeRep :: LLVMProviderPlan -> Expr -> LifetimeRep
llvmLifetimeRep plan expression = providerLifetime
  (lookupLayoutRep (semanticTypeId (stripType expression)) plan)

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
            ++ memberTypes lifetimeMember canonicalRequirements
          implementedTypes = memberTypes valueMember targetMap
            ++ memberTypes returnMember targetMap
            ++ memberTypes lifetimeMember targetMap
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
representationFor targetName targetMap typeName =
  case (valueResult, returnResult, lifetimeResult) of
    (Right valueStorage, Right returnStorage, Right lifetime) -> Right
      (SemanticTypeId typeName, LayoutRep valueStorage returnStorage lifetime)
    _ -> Left (leftProblems valueResult ++ leftProblems returnResult
      ++ leftProblems lifetimeResult)
  where
    valueResult = memberStorage valueMember
    returnResult = memberStorage returnMember
    lifetimeResult = memberLifetime lifetimeMember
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
    memberLifetime member = case Map.lookup
        (providerMemberKey member typeName) targetMap of
      Nothing -> Left [LLVMProviderProblem "incomplete LLVM representation"
        ("LLVMRepresentation(" ++ typeName ++ ") does not define "
          ++ member ++ " for target '" ++ targetName ++ "'.")]
      Just implementation -> case storageFromExpr (body implementation) >>= lifetimeType of
        Nothing -> Left [LLVMProviderProblem "unknown LLVM lifetime descriptor"
          ("LLVMRepresentation(" ++ typeName ++ ") has an invalid "
            ++ member ++ " value.")]
        Just lifetime -> Right lifetime
    leftProblems (Left problems) = problems
    leftProblems (Right _) = []

valueMember, returnMember, lifetimeMember :: Name
valueMember = "llvmValueStorage"
returnMember = "llvmReturnStorage"
lifetimeMember = "llvmLifetime"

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

lifetimeType :: Name -> Maybe LifetimeRep
lifetimeType descriptor = lookup descriptor
  [ ("LLVMImmediateLifetime", immediateLifetime)
  , ("LLVMImmortalLifetime", immortalLifetime)
  , ("LLVMCountedLifetime", countedLifetime)
  , ("LLVMDynamicLifetime", dynamicLifetime)
  , ("LLVMRegionLifetime", immediateLifetime { providerLifetimeClass = Region })
  , ("LLVMHostManagedLifetime", countedLifetime
      { providerLifetimeClass = HostManaged })
  , ("LLVMForeignLifetime", countedLifetime
      { providerLifetimeClass = Foreign
      , providerCyclePolicy = ExternalCyclePolicy
      , providerReuseClass = Nothing
      })
  ]

stripType :: Expr -> Expr
stripType expression = case expression of
  Typed value _ -> stripType value
  LevelConstrained _ value -> stripType value
  other -> other
