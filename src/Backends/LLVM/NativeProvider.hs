-- | LLVM/native target provider boundary.
--
-- This module is intentionally ignorant of parsing, module state, Surface
-- declarations, reachability, evidence selection, and effect lowering.  It
-- accepts one verified 'RuntimeCoreProgram' and lowers that exact artifact to
-- native LIR.
module Backends.LLVM.NativeProvider
  ( NativeLoweringContext(..)
  , NativeLoweredProgram(..)
  , nativeFunctionTypeMap
  , nativeMutableStorageMap
  , nativeCheckedPointerABI
  , lowerNativeCoreToLIR
  ) where

import Backends.LLVM.CLMToLIR
  ( ExternInfo(..)
  , LowerError(..)
  , ElementCycleCapability(..)
  , ElementOwnership(..)
  , MutableFunctionStorage
  , MutableStorage(..)
  , ObjectLayoutIds(..)
  , emptyObjectLayoutIds
  , lowerFunctionWithOwnershipLayouts
  , sanitizeName
  )
import Backends.LLVM.LIR
import Backends.LLVM.LIROwnership
  ( CheckedPointerABI
  , discoverLayoutPlansWithChecked
  , lowerTagSwitches
  , lowerTagTests
  , rewriteLayoutIdsWithChecked
  )
import Backends.LLVM.NativeCore
import Backends.LLVM.ProviderPlan
import Compiler.RuntimeCore
import Compiler.TargetProvider
import Surface (Expr(..), Name)

import qualified Data.HashMap.Strict as Map
import Data.HashMap.Strict (HashMap)
import Data.HashSet (HashSet)
import qualified Data.HashSet as HSet
import qualified Data.Map.Strict as OrderedMap
import qualified Data.Set as Set

data NativeLoweringContext = NativeLoweringContext
  { nativeProviderPlan :: LLVMProviderPlan
  , nativeAcyclicNames :: HashSet Name
  , nativeNullaryConstructors :: HashSet Name
  , nativeClassLayouts :: HashMap Name (Int, Int)
  }

data NativeLoweredProgram = NativeLoweredProgram
  { nativeFunctions :: [LFunction]
  , nativeGlobals :: [LGlobal]
  , nativeFunctionTypes :: HashMap Name (Name, [LType], LType)
  , nativeLayoutDescriptors :: [NativeLayoutDescriptor]
  }

nativeFunctionTypeMap :: LLVMProviderPlan
                      -> RuntimeCoreProgram
                      -> HashMap Name (Name, [LType], LType)
nativeFunctionTypeMap providerPlan program = Map.mapWithKey lowerSignature
  (runtimeSignatures program)
  where
    lowerSignature name signature =
      ( "tulam_" ++ sanitizeName name
      , map (llvmValueType providerPlan) (runtimeParamTypes signature)
      , llvmReturnType providerPlan (runtimeResultType signature)
      )

nativeCheckedPointerABI
  :: LLVMProviderPlan
  -> HashMap Name (Name, [LType], LType)
  -> NativeCoreProgram
  -> CheckedPointerABI
nativeCheckedPointerABI providerPlan functionTypes nativeProgram =
  OrderedMap.unions [functionABI, externABI, runtimeABI]
  where
    functionABI = OrderedMap.fromList
      [ (llvmName,
      ( map ((== Dynamic) . providerLifetimeClass . nativeValueLifetime
          . nativeParameterRep) (nativeFunctionParameters function)
      , providerLifetimeClass
          (nativeValueLifetime (nativeFunctionResult function)) == Dynamic
      ))
      | (sourceName, function) <- Map.toList
          (nativeCoreFunctions nativeProgram)
      , Just (llvmName, _, _) <- [Map.lookup sourceName functionTypes]
      ]
    externABI = OrderedMap.fromList
      [ (name, (eiParamChecked info, eiRetChecked info))
      | (name, info) <- Map.toList (llvmExternMap providerPlan)
      ]
    runtimeABI = OrderedMap.singleton "tlm_array_get_owned"
      ([False, False], True)

nativeElementOwnership :: NativeValueRep -> ElementOwnership
nativeElementOwnership representation
  | nativeValueStorage representation /= LTPtr = ImmediateElement
  | otherwise = case providerLifetimeClass
      (nativeValueLifetime representation) of
      Immediate -> ImmediateElement
      Immortal -> ImmediateElement
      Region -> ImmediateElement
      Counted -> StrongElement
      Dynamic -> CheckedElement
      HostManaged -> CheckedElement
      Foreign -> CheckedElement

-- | Lift the frozen atomic representation choice through the standard mutable
-- containers found in checked runtime signatures. Native arrays are
-- homogeneous and contiguous, so no second per-element mapping table is
-- needed: their element storage is exactly the provider-selected value
-- storage for @a@.
nativeMutableStorageMap :: LLVMProviderPlan
                        -> RuntimeCoreProgram
                        -> MutableFunctionStorage
nativeMutableStorageMap providerPlan =
  nativeMutableStorageMapWithAcyclic providerPlan HSet.empty

nativeMutableStorageMapWithAcyclic
  :: LLVMProviderPlan
  -> HashSet Name
  -> RuntimeCoreProgram
  -> MutableFunctionStorage
nativeMutableStorageMapWithAcyclic providerPlan acyclicNames =
  Map.map lowerSignature . runtimeSignatures
  where
    lowerSignature signature =
      ( map mutableStorage (runtimeParamTypes signature)
      , mutableStorage (runtimeResultType signature)
      )

    mutableStorage expression = case stripComputationType expression of
      App (Id "Ref") [elementType] ->
        Just (storage RefStorage elementType)
      App (Id "MutArray") [elementType] ->
        Just (storage ArrayStorage elementType)
      App (Id "Array") [elementType] ->
        Just (storage ArrayStorage elementType)
      _ -> Nothing

    storage family elementType =
      let representation = nativeValueRep providerPlan elementType
      in family (nativeValueStorage representation)
          (nativeElementOwnership representation)
          (if nativeValueStorage representation /= LTPtr
              || acyclicType elementType
            then AcyclicElement else CycleCapableElement)

    acyclicType expression = case expression of
      Id typeName -> HSet.member typeName acyclicNames
      Typed value _ -> acyclicType value
      LevelConstrained _ value -> acyclicType value
      App (Id typeName) arguments -> HSet.member typeName acyclicNames
        && all acyclicType arguments
      _ -> False

    stripComputationType expression = case expression of
      Typed value _ -> stripComputationType value
      LevelConstrained _ value -> stripComputationType value
      Pi _ _ result -> stripComputationType result
      EffType _ result -> stripComputationType result
      other -> other

lowerNativeCoreToLIR
  :: NativeLoweringContext
  -> NativeCoreProgram
  -> IO (Either (Name, LowerError) NativeLoweredProgram)
lowerNativeCoreToLIR context nativeProgram = do
  let providerPlan = nativeProviderPlan context
      program = nativeRuntimeCore nativeProgram
      typeMap = nativeFunctionTypeMap providerPlan program
      mutableStorage = nativeMutableStorageMapWithAcyclic providerPlan
        (nativeAcyclicNames context) program
      nestedTypeStorage = nativeCoreTypeStorage nativeProgram
      externs = llvmExternMap providerPlan
      nonEscapingParams = nativeCoreBorrows nativeProgram
      objectLayouts = nativeObjectLayoutIds (nativeCoreLayouts nativeProgram)
      checkedABI = nativeCheckedPointerABI providerPlan typeMap nativeProgram
  lowered <- mapM
    (lowerOne nestedTypeStorage nonEscapingParams mutableStorage objectLayouts
      externs typeMap)
    (Map.toList (runtimeFunctions program))
  pure $ case sequence lowered of
    Left problem -> Left problem
    Right functionGroups ->
      let (functions, globals) = unzip functionGroups
          rawFunctions = concat functions
          referenceIds = Set.fromList
            [ fromIntegral (unNativeLayoutId (nativeLayoutId descriptor))
            | descriptor <- nativeCoreLayouts nativeProgram
            , nativeLayoutKind descriptor == ReferenceLayout
            ]
          plans = OrderedMap.withoutKeys
            (discoverLayoutPlansWithChecked checkedABI rawFunctions)
            referenceIds
      in case specializeNativeLayouts (nativeCoreLayouts nativeProgram) plans of
          Left problem -> Left ("<layouts>", LowerError problem)
          Right (descriptors, remapping) -> Right NativeLoweredProgram
            { nativeFunctions =
                let layoutTags =
                      [ ( fromIntegral
                            (unNativeLayoutId (nativeLayoutId descriptor))
                        , nativeLayoutSemanticTag descriptor
                        )
                      | descriptor <- descriptors
                      ]
                    rewritten = rewriteLayoutIdsWithChecked checkedABI remapping
                      rawFunctions
                in lowerTagTests layoutTags
                    (lowerTagSwitches layoutTags rewritten)
            , nativeGlobals = concat globals
            , nativeFunctionTypes = typeMap
            , nativeLayoutDescriptors = descriptors
            }
  where
    lowerOne nestedTypeStorage nonEscapingParams mutableStorage objectLayouts
        externs typeMap
        (name, coreLambda) = do
      let nestedTypeOwnership = Map.mapWithKey
            (\typeName _ -> nativeElementOwnership
              (nativeValueRep (nativeProviderPlan context) (Id typeName)))
            nestedTypeStorage
      result <- lowerFunctionWithOwnershipLayouts nestedTypeStorage
        nestedTypeOwnership (nativeAcyclicNames context)
        nonEscapingParams mutableStorage objectLayouts
        name coreLambda typeMap
        externs
        (nativeNullaryConstructors context)
        (nativeClassLayouts context)
      pure $ case result of
        Left problem -> Left (name, problem)
        Right lowered -> Right lowered

nativeObjectLayoutIds :: [NativeLayoutDescriptor] -> ObjectLayoutIds
nativeObjectLayoutIds = foldl add emptyObjectLayoutIds
  where
    add layouts descriptor = case nativeLayoutKind descriptor of
      ConstructorLayout name fields -> layouts
        { constructorLayoutIds = Map.insert (name, fields) layoutNumber
            (constructorLayoutIds layouts) }
      TupleLayout fields -> layouts
        { tupleLayoutIds = Map.insert fields layoutNumber (tupleLayoutIds layouts) }
      ClassLayout name fields -> layouts
        { classLayoutIds = Map.insert (name, fields) layoutNumber
            (classLayoutIds layouts) }
      ClosureLayout fields -> layouts
        { closureLayoutIds = Map.insert fields layoutNumber (closureLayoutIds layouts) }
      ReferenceLayout -> layouts
        { referenceLayoutIds = Map.insert
            ( layoutElementOwnership (nativeLayoutIdentity descriptor)
            , layoutElementCycle descriptor
            )
            layoutNumber (referenceLayoutIds layouts) }
      MutableArrayLayout -> layouts
        { mutableArrayLayoutIds = Map.insert
            ( layoutElementOwnership (nativeLayoutIdentity descriptor)
            , layoutElementCycle descriptor
            )
            layoutNumber (mutableArrayLayoutIds layouts) }
      ImmutableArrayLayout -> layouts
        { immutableArrayLayoutIds = Map.insert
            (layoutElementOwnership (nativeLayoutIdentity descriptor))
            layoutNumber (immutableArrayLayoutIds layouts) }
      _ -> layouts
      where
        layoutNumber = fromIntegral
          (unNativeLayoutId (nativeLayoutId descriptor))

    layoutElementOwnership identity
      | ":checked" `contains` identity = CheckedElement
      | ":strong" `contains` identity = StrongElement
      | otherwise = ImmediateElement
    layoutElementCycle descriptor = case providerCyclePolicy
        (nativeLayoutLifetime descriptor) of
      Acyclic -> AcyclicElement
      _ -> CycleCapableElement
    contains needle value = any (needle `prefixOf`) (tails value)
    prefixOf prefix value = take (length prefix) value == prefix
    tails [] = [[]]
    tails value@(_:rest) = value : tails rest

specializeNativeLayouts
  :: [NativeLayoutDescriptor]
  -> OrderedMap.Map Int (Set.Set String)
  -> Either String
       ([NativeLayoutDescriptor], OrderedMap.Map (Int, String) Int)
specializeNativeLayouts descriptors observed =
  if null collisions
    then Right (unobserved ++ specialized, remapping)
    else Left $ "native layout ID collision after field specialization: "
      ++ unwords collisions
  where
    descriptorById = OrderedMap.fromList
      [ (fromIntegral (unNativeLayoutId (nativeLayoutId descriptor)), descriptor)
      | descriptor <- descriptors
      ]
    requests =
      [ (provisional, plan, descriptor)
      | (provisional, plans) <- OrderedMap.toList observed
      , plan <- Set.toList plans
      , Just descriptor <- [OrderedMap.lookup provisional descriptorById]
      ]
    missing =
      [ provisional
      | provisional <- OrderedMap.keys observed
      , OrderedMap.notMember provisional descriptorById
      ]
    specialized
      | null missing = map specialize requests
      | otherwise = []
    usedProvisional = Set.fromList (OrderedMap.keys observed)
    unobserved =
      [ descriptor
      | descriptor <- descriptors
      , Set.notMember
          (fromIntegral (unNativeLayoutId (nativeLayoutId descriptor)))
          usedProvisional
      ]
    remapping = OrderedMap.fromList
      [ ((provisional, plan), fromIntegral
          (unNativeLayoutId (nativeLayoutId descriptor)))
      | ((provisional, plan, _), descriptor) <- zip requests specialized
      ]
    identitiesById = OrderedMap.fromListWith (++)
      [ (unNativeLayoutId (nativeLayoutId descriptor),
          [nativeLayoutIdentity descriptor])
      | descriptor <- unobserved ++ specialized
      ]
    collisions =
      [ show layoutId ++ "=" ++ show identities
      | (layoutId, identities) <- OrderedMap.toList identitiesById
      , length (Set.fromList identities) > 1
      ] ++
      [ "missing provisional descriptor " ++ show ident
          ++ " for field plans "
          ++ show (Set.toList (OrderedMap.findWithDefault Set.empty ident observed))
      | ident <- missing
      ]

    specialize (_, plan, descriptor) =
      let identity = nativeLayoutIdentity descriptor ++ ":fields=" ++ plan
          fieldOwnership = map fieldFromCode plan
          oldLifetime = nativeLayoutLifetime descriptor
          oldReuse = providerReuseClass oldLifetime
          specializedReuse = fmap
            (\reuse -> reuse { reuseAllocationFamily = identity }) oldReuse
      in descriptor
          { nativeLayoutId = NativeLayoutId (stableNativeLayoutId identity)
          , nativeLayoutIdentity = identity
          , nativeLayoutLifetime = oldLifetime
              { providerFieldOwnership = fieldOwnership
              , providerReuseClass = specializedReuse
              }
          }

    fieldFromCode 'S' = StrongField
    fieldFromCode 'C' = CheckedField
    fieldFromCode _ = IgnoreField
