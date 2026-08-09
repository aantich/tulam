{-# LANGUAGE DeriveGeneric #-}

-- | Typed provider-owned IR between verified RuntimeCore and storage-level LIR.
-- RuntimeCore bodies remain immutable; this layer freezes native value layouts,
-- ownership summaries, and exact runtime object descriptors beside them.
module Backends.LLVM.NativeCore
  ( NativeLayoutId(..)
  , NativeLayoutKind(..)
  , NativeLayoutDescriptor(..)
  , NativeValueRep(..)
  , NativeParameterMode(..)
  , NativeParameter(..)
  , NativeFunction(..)
  , MemoryProfile(..)
  , NativeMemoryProfile
  , NativePlacement(..)
  , NativeCorePhase(..)
  , OwnershipActionKind(..)
  , OwnershipAction(..)
  , NativeCoreProgram(..)
  , NativeCoreProblem(..)
  , defaultNativeMemoryProfile
  , parseNativeMemoryProfile
  , nativeMemoryProfileName
  , lowerRuntimeCoreToNativeCore
  , analyzeNativeEscape
  , inferNativeBorrows
  , insertNativeOwnership
  , planNativeReuse
  , verifyNativeCore
  , nativeRuntimeCore
  , nativeValueRep
  , stableNativeLayoutId
  ) where

import Backends.LLVM.CLMToLIR
  ( NonEscapingParams
  , analyzeNonEscapingParameters
  )
import Backends.LLVM.LIR (LType(..), typeSize)
import Backends.LLVM.ProviderPlan
import CLM
import CLMOptimize (freeVarsCLM)
import Compiler.RuntimeCore
import Compiler.TargetProvider
import Surface (ConsTag(..), Expr(..), Name)

import Data.Bits (xor)
import qualified Data.HashMap.Strict as Map
import Data.HashMap.Strict (HashMap)
import qualified Data.HashSet as Set
import Data.HashSet (HashSet)
import qualified Data.Set as OrderedSet
import qualified Data.Map.Strict as OrderedMap
import Data.List (foldl', isPrefixOf, sortOn)
import Data.Char (isLower)
import Data.Word (Word32)
import GHC.Generics (Generic)

newtype NativeLayoutId = NativeLayoutId { unNativeLayoutId :: Word32 }
  deriving (Show, Eq, Ord, Generic)

data NativeLayoutKind
  = ConstructorLayout Name Int
  | TupleLayout Int
  | ClassLayout Name Int
  | ClosureLayout Int
  | ReferenceLayout
  | MutableArrayLayout
  | ImmutableArrayLayout
  | StringLayout
  deriving (Show, Eq, Ord, Generic)

data NativeLayoutDescriptor = NativeLayoutDescriptor
  { nativeLayoutId :: NativeLayoutId
  , nativeLayoutIdentity :: String
  , nativeLayoutKind :: NativeLayoutKind
  , nativeLayoutSemanticTag :: Int
  , nativeLayoutFieldCount :: Maybe Int
  , nativeLayoutSizeBytes :: Maybe Int
  , nativeLayoutAlignmentBytes :: Int
  , nativeLayoutLifetime :: LifetimeRep
  } deriving (Show, Eq, Generic)

data NativeValueRep = NativeValueRep
  { nativeValueStorage :: LType
  , nativeValueLifetime :: LifetimeRep
  } deriving (Show, Eq, Generic)

data NativeParameterMode = NativeBorrowed | NativeOwned
  deriving (Show, Eq, Ord, Generic)

data NativeParameter = NativeParameter
  { nativeParameterName :: Name
  , nativeParameterType :: Expr
  , nativeParameterRep :: NativeValueRep
  , nativeParameterMode :: NativeParameterMode
  } deriving (Show, Eq, Generic)

data NativeFunction = NativeFunction
  { nativeFunctionName :: Name
  , nativeFunctionBody :: CLMLam
  , nativeFunctionParameters :: [NativeParameter]
  , nativeFunctionResult :: NativeValueRep
  } deriving (Show, Eq, Generic)

type NativeMemoryProfile = MemoryProfile

defaultNativeMemoryProfile :: NativeMemoryProfile
defaultNativeMemoryProfile = defaultMemoryProfile

parseNativeMemoryProfile :: String -> Maybe NativeMemoryProfile
parseNativeMemoryProfile = parseMemoryProfile

nativeMemoryProfileName :: NativeMemoryProfile -> String
nativeMemoryProfileName = memoryProfileName

data NativePlacement = NativeStack | NativeRegion | NativeHeap
  deriving (Show, Eq, Ord, Generic)

data NativeCorePhase
  = NativeCoreLowered
  | NativeCoreEscaped
  | NativeCoreBorrowed
  | NativeCoreOwned
  | NativeCoreReused
  deriving (Show, Eq, Ord, Generic)

data OwnershipActionKind
  = OwnershipDuplicate
  | OwnershipDrop
  | OwnershipOpenOwned
  | OwnershipRetainField
  | OwnershipReplaceBarrier
  | OwnershipPublish
  | OwnershipReuseCandidate
  deriving (Show, Eq, Ord, Generic)

data OwnershipAction = OwnershipAction
  { ownershipFunction :: Name
  , ownershipNode :: Int
  , ownershipActionKind :: OwnershipActionKind
  , ownershipValue :: Maybe Name
  } deriving (Show, Eq, Ord, Generic)

data NativeCoreProgram = NativeCoreProgram
  { nativeCorePhase :: NativeCorePhase
  , nativeCoreEntries :: [Name]
  , nativeCoreFunctions :: HashMap Name NativeFunction
  , nativeCoreOrigins :: RuntimeCoreProgram
  , nativeCoreLayouts :: [NativeLayoutDescriptor]
  , nativeCoreLayoutKeys :: HashMap String NativeLayoutId
  , nativeCoreTypeStorage :: HashMap Name LType
  , nativeCoreBorrows :: NonEscapingParams
  , nativeCorePlacements :: HashMap Name NativePlacement
  , nativeCoreOwnership :: [OwnershipAction]
  , nativeCoreMemoryProfile :: NativeMemoryProfile
  } deriving (Show, Eq, Generic)

data NativeCoreProblem = NativeCoreProblem
  { nativeCoreProblemOwner :: Name
  , nativeCoreProblemSummary :: String
  , nativeCoreProblemDetail :: String
  } deriving (Show, Eq, Generic)

nativeRuntimeCore :: NativeCoreProgram -> RuntimeCoreProgram
nativeRuntimeCore = nativeCoreOrigins

lowerRuntimeCoreToNativeCore
  :: LLVMProviderPlan
  -> HashMap Name LType
  -> HashSet Name
  -> HashMap Name (Int, Int)
  -> NativeMemoryProfile
  -> RuntimeCoreProgram
  -> Either [NativeCoreProblem] NativeCoreProgram
lowerRuntimeCoreToNativeCore providerPlan typeStorage nullaryAsNull classLayouts profile core =
  let functions = Map.mapWithKey lowerFunction (runtimeFunctions core)
      knownCallables = Set.union
        (Set.fromList (Map.keys (runtimeFunctions core)))
        (Set.fromList (Map.keys (llvmExternMap providerPlan)))
      layoutSeeds = concatMap (uncurry (collectLambdaLayouts knownCallables))
        (Map.toList (runtimeFunctions core))
        ++ runtimeLayoutSeeds
      descriptors = buildDescriptors providerPlan nullaryAsNull classLayouts layoutSeeds
      keys = Map.fromList
        [ (nativeLayoutIdentity descriptor, nativeLayoutId descriptor)
        | descriptor <- descriptors
        ]
      program = NativeCoreProgram
        { nativeCorePhase = NativeCoreLowered
        , nativeCoreEntries = runtimeEntryPoints core
        , nativeCoreFunctions = functions
        , nativeCoreOrigins = core
        , nativeCoreLayouts = descriptors
        , nativeCoreLayoutKeys = keys
        , nativeCoreTypeStorage = typeStorage
        , nativeCoreBorrows = Map.empty
        , nativeCorePlacements = Map.empty
        , nativeCoreOwnership = []
        , nativeCoreMemoryProfile = profile
        }
      problems = verifyNativeCore program
  in if null problems then Right program else Left problems
  where
    lowerFunction name body =
      let signature = Map.lookup name (runtimeSignatures core)
          variables = lambdaParameters body
          parameterTypes = maybe [] runtimeParamTypes signature
          parameters = zipWith (lowerParameter providerPlan) variables parameterTypes
          resultType = maybe (Id "Unit") runtimeResultType signature
      in NativeFunction
          { nativeFunctionName = name
          , nativeFunctionBody = body
          , nativeFunctionParameters = parameters
          , nativeFunctionResult = nativeValueRep providerPlan resultType
          }

analyzeNativeEscape :: NativeCoreProgram -> NativeCoreProgram
analyzeNativeEscape program = program
  { nativeCorePhase = NativeCoreEscaped
  , nativeCorePlacements = Map.fromList
      [ (name, placement function)
      | (name, function) <- Map.toList (nativeCoreFunctions program)
      ]
  }
  where
    placement function
      | functionAllocates (nativeFunctionBody function) = NativeHeap
      | otherwise = NativeStack

inferNativeBorrows :: NativeCoreProgram -> NativeCoreProgram
inferNativeBorrows program = program
  { nativeCorePhase = NativeCoreBorrowed
  , nativeCoreBorrows = summaries
  , nativeCoreFunctions = Map.mapWithKey applySummary (nativeCoreFunctions program)
  }
  where
    bodies = Map.map nativeFunctionBody (nativeCoreFunctions program)
    summaries = analyzeNonEscapingParameters bodies
    applySummary _ function = function
      { nativeFunctionParameters =
          [ parameter
              { nativeParameterMode = parameterMode parameter }
          | parameter <- nativeFunctionParameters function
          ]
      }
      where
        -- Escape summaries still govern stack/region placement, but escape is
        -- not consumption. Immutable lowering retains every durable edge and
        -- every borrowed alias returned to the caller. A parameter becomes
        -- NativeOwned only when a later verified reuse pass actually consumes
        -- it destructively.
        parameterMode parameter
          | providerLifetimeClass
              (nativeValueLifetime (nativeParameterRep parameter)) /= Counted =
              NativeBorrowed
          | otherwise = NativeBorrowed

insertNativeOwnership :: NativeCoreProgram -> NativeCoreProgram
insertNativeOwnership program = program
  { nativeCorePhase = NativeCoreOwned
  , nativeCoreOwnership = concatMap functionActions
      (Map.elems (nativeCoreFunctions program))
  }
  where
    functionActions function = parameterActions ++ expressionActions
      where
        owner = nativeFunctionName function
        parameterActions =
          [ OwnershipAction owner index OwnershipDrop
              (Just (nativeParameterName parameter))
          | (index, parameter) <- zip [0..] (nativeFunctionParameters function)
          , nativeParameterMode parameter == NativeOwned
          ]
        expressionActions = snd $ scanLambda owner
          (length (nativeFunctionParameters function))
          (nativeFunctionBody function)

planNativeReuse :: NativeCoreProgram -> NativeCoreProgram
planNativeReuse program = program
  { nativeCorePhase = NativeCoreReused
  , nativeCoreOwnership = nativeCoreOwnership program ++ reuseActions }
  where
    reuseActions =
      [ action { ownershipActionKind = OwnershipReuseCandidate }
      | action <- nativeCoreOwnership program
      , ownershipActionKind action == OwnershipOpenOwned
      ]

verifyNativeCore :: NativeCoreProgram -> [NativeCoreProblem]
verifyNativeCore program = entryProblems ++ functionProblems ++ layoutProblems
  ++ phaseProblems
  where
    functions = nativeCoreFunctions program
    entryProblems =
      [ problem entry "missing native entry" "Entry has no typed NativeCore function."
      | entry <- nativeCoreEntries program
      , not (Map.member entry functions)
      ]
    functionProblems = concat
      [ let expected = length (lambdaParameters (nativeFunctionBody function))
            actual = length (nativeFunctionParameters function)
        in [ problem name "native signature arity mismatch"
              ("body=" ++ show expected ++ ", typed parameters=" ++ show actual)
           | expected /= actual
           ]
      | (name, function) <- Map.toList functions
      ]
    layoutProblems = duplicateIds ++ invalidLayouts
    duplicateIds =
      [ problem "<layouts>" "duplicate native layout id"
          (show layoutId ++ " identifies both '" ++ first ++ "' and '" ++ second ++ "'.")
      | (layoutId, identities) <- Map.toList groupedIds
      , first:second:_ <- [identities]
      ]
    groupedIds = foldl' (\groups descriptor -> Map.insertWith (++)
      (show (nativeLayoutId descriptor)) [nativeLayoutIdentity descriptor] groups)
      Map.empty (nativeCoreLayouts program)
    invalidLayouts = concatMap validateLayout (nativeCoreLayouts program)
    validateLayout descriptor =
      [ problem "<layouts>" "invalid native layout"
          (nativeLayoutIdentity descriptor ++ ": " ++ detail)
      | detail <- sizeIssue ++ fieldIssue
      ]
      where
        sizeIssue = case (nativeLayoutFieldCount descriptor,
            nativeLayoutSizeBytes descriptor) of
          (Just fields, Just bytes)
            | fields < 0 || bytes < 8 + fields * 8 -> ["size does not cover its flat fields"]
          _ -> []
        fieldIssue = case nativeLayoutFieldCount descriptor of
          Just fields
            | length (providerFieldOwnership (nativeLayoutLifetime descriptor)) /= fields ->
                ["field ownership arity does not match flat layout arity"]
          _ -> []
    problem = NativeCoreProblem

    phaseProblems = placementProblems ++ borrowProblems ++ ownershipProblems
      ++ reuseProblems

    functionNames = Set.fromList (Map.keys functions)
    placementProblems
      | nativeCorePhase program < NativeCoreEscaped = []
      | Set.fromList (Map.keys (nativeCorePlacements program)) == functionNames = []
      | otherwise = [problem "<ownership>" "incomplete escape analysis"
          "Every closed NativeCore function must receive one placement decision."]
    borrowProblems
      | nativeCorePhase program < NativeCoreBorrowed = []
      | Set.fromList (Map.keys (nativeCoreBorrows program)) == functionNames = []
      | otherwise = [problem "<ownership>" "incomplete borrow analysis"
          "The interprocedural fixed point must summarize every closed function."]
    ownershipProblems
      | nativeCorePhase program < NativeCoreOwned = []
      | otherwise = unknownOwners ++ duplicateActions ++ missingParameterDrops
    actions = nativeCoreOwnership program
    unknownOwners =
      [ problem (ownershipFunction action) "ownership action has no function"
          "Ownership summaries may reference only closed NativeCore functions."
      | action <- actions
      , not (Set.member (ownershipFunction action) functionNames)
      ]
    duplicateActions =
      [ problem owner "duplicate ownership action"
          ("Node " ++ show node ++ " contains duplicate " ++ show kind ++ " actions.")
      | ((owner, node, kind, _value), count) <- OrderedMap.toList actionCounts
      , count > (1 :: Int)
      ]
    actionCounts = OrderedMap.fromListWith (+)
      [ ((ownershipFunction action, ownershipNode action,
          ownershipActionKind action, ownershipValue action), 1 :: Int)
      | action <- actions
      ]
    missingParameterDrops = concat
      [ let drops = length
              [ ()
              | action <- actions
              , ownershipFunction action == name
              , ownershipActionKind action == OwnershipDrop
              , ownershipValue action == Just (nativeParameterName parameter)
              ]
        in [ problem name "owned parameter is not consumed exactly once"
              ("Parameter '" ++ nativeParameterName parameter ++ "' has "
                ++ show drops ++ " ownership-drop summaries.")
           | nativeParameterMode parameter == NativeOwned
           , drops /= 1
           ]
      | (name, function) <- Map.toList functions
      , parameter <- nativeFunctionParameters function
      ]
    reuseProblems
      | nativeCorePhase program < NativeCoreReused = []
      | otherwise =
          [ problem owner "owned open lacks one reuse decision"
              ("Node " ++ show node ++ " has " ++ show reuseCount
                ++ " reuse candidates.")
          | ((owner, node), openCount) <- OrderedMap.toList openCounts
          , let reuseCount = OrderedMap.findWithDefault 0 (owner, node) reuseCounts
          , openCount /= 1 || reuseCount /= 1
          ] ++
          [ problem owner "reuse candidate has no owned open"
              ("Node " ++ show node ++ " cannot produce a linear reuse token.")
          | ((owner, node), _) <- OrderedMap.toList reuseCounts
          , OrderedMap.notMember (owner, node) openCounts
          ]
    openCounts = actionKindCounts OwnershipOpenOwned
    reuseCounts = actionKindCounts OwnershipReuseCandidate
    actionKindCounts wanted = OrderedMap.fromListWith (+)
      [ ((ownershipFunction action, ownershipNode action), 1 :: Int)
      | action <- actions
      , ownershipActionKind action == wanted
      ]

lowerParameter :: LLVMProviderPlan -> CLMVar -> Expr -> NativeParameter
lowerParameter providerPlan (name, _) parameterType = NativeParameter
  { nativeParameterName = name
  , nativeParameterType = parameterType
  , nativeParameterRep = nativeValueRep providerPlan parameterType
  , nativeParameterMode = NativeOwned
  }

nativeValueRep :: LLVMProviderPlan -> Expr -> NativeValueRep
nativeValueRep providerPlan valueType = NativeValueRep
  { nativeValueStorage = llvmValueType providerPlan valueType
  , nativeValueLifetime = if isRepresentationDynamic valueType
      then dynamicLifetime else llvmLifetimeRep providerPlan valueType
  }

-- Representation variables survive only at genuinely existential or
-- polymorphic boundaries.  Their native transport is one uniform word, but
-- its physical lifetime cannot be selected until the runtime value is known.
isRepresentationDynamic :: Expr -> Bool
isRepresentationDynamic expression = case expression of
  Typed value _ -> isRepresentationDynamic value
  LevelConstrained _ value -> isRepresentationDynamic value
  Implicit value -> isRepresentationDynamic value
  EffType _ result -> isRepresentationDynamic result
  Id name -> case name of
    first:_ -> isLower first || take 2 name == "#$"
    [] -> True
  Meta{} -> True
  UNDEFINED -> True
  _ -> False

data LayoutSeed = LayoutSeed NativeLayoutKind String Int (Maybe Int) LifetimeRep

runtimeLayoutSeeds :: [LayoutSeed]
runtimeLayoutSeeds =
  [ fixed (ClosureLayout 1) "closure:top-level:1" 65535 1 countedLifetime
  , fixedWithFields ReferenceLayout "runtime:ref:immediate" 0
      [IgnoreField] countedLifetime
  , fixedWithFields ReferenceLayout "runtime:ref:strong-acyclic" 0
      [StrongField] countedLifetime
  , fixedWithFields ReferenceLayout "runtime:ref:strong-cycle" 0
      [StrongField] cycleLifetime
  , fixedWithFields ReferenceLayout "runtime:ref:checked" 0
      [CheckedField] cycleLifetime
  , variable MutableArrayLayout "runtime:mut-array:immediate" 0
      Acyclic False
  , variable MutableArrayLayout "runtime:mut-array:strong-acyclic" 0
      Acyclic True
  , variable MutableArrayLayout "runtime:mut-array:strong-cycle" 0
      CycleCandidate True
  , variableChecked MutableArrayLayout "runtime:mut-array:checked" 0
      CycleCandidate
  , variable ImmutableArrayLayout "runtime:array:immediate" 0 Acyclic False
  , variable ImmutableArrayLayout "runtime:array:strong" 0 Acyclic True
  , variableChecked ImmutableArrayLayout "runtime:array:checked" 0 Acyclic
  , variable StringLayout "runtime:string" 0 Acyclic False
  ]
  where
    cycleLifetime = countedLifetime { providerCyclePolicy = CycleCandidate }
    variable kind identity tag cycle strong = LayoutSeed kind identity tag Nothing
      (countedLifetime
        { providerCyclePolicy = cycle
        , providerFieldOwnership = if strong then [StrongField] else []
        , providerReuseClass = Just ReuseClass
            { reuseAllocationFamily = identity
            , reuseSizeBytes = Nothing
            , reuseAlignmentBytes = 8
            , reuseEligible = True
            }
        })
    variableChecked kind identity tag cycle = LayoutSeed kind identity tag Nothing
      (countedLifetime
        { providerCyclePolicy = cycle
        , providerFieldOwnership = [CheckedField]
        , providerReuseClass = Just ReuseClass
            { reuseAllocationFamily = identity
            , reuseSizeBytes = Nothing
            , reuseAlignmentBytes = 8
            , reuseEligible = True
            }
        })

collectLambdaLayouts :: HashSet Name -> Name -> CLMLam -> [LayoutSeed]
collectLambdaLayouts knownCallables owner lambda = case lambda of
  CLMLam _ body -> collectExprLayouts knownCallables owner body
  CLMLamCases _ bodies ->
    concatMap (collectExprLayouts knownCallables owner) bodies

collectExprLayouts :: HashSet Name -> Name -> CLMExpr -> [LayoutSeed]
collectExprLayouts knownCallables owner expression = local ++ children
  where
    local = case expression of
      CLMCON (ConsTag name tag) fields
        | name `elem` ["True", "False"] -> []
        | otherwise -> [fixed (ConstructorLayout name (length fields))
            ("constructor:" ++ name ++ ":" ++ show (length fields)) tag
            (length fields) countedLifetime]
      CLMTUPLE fields -> [fixed (TupleLayout (length fields))
          ("tuple:" ++ show (length fields)) 65534 (length fields) countedLifetime]
      CLMNEW name fields -> [fixed (ClassLayout name (length fields))
          ("class:" ++ name ++ ":" ++ show (length fields)) 0
          (length fields) countedLifetime]
      CLMLAM nested ->
        let captures = Set.size (Set.filter isRuntimeCapture
              (freeVarsLambda nested))
            fields = 1 + captures
        in [fixed (ClosureLayout fields)
              ("closure:" ++ owner ++ ":" ++ show fields) 65533 fields
              countedLifetime]
      _ -> []
    children = case expression of
      CLMLAM nested -> collectNested nested
      CLMBIND _ value -> collectExprLayouts knownCallables owner value
      CLMAPP callee arguments -> descend (callee:arguments)
      CLMPAP callee arguments -> descend (callee:arguments)
      CLMIAP callee arguments -> descend (callee:arguments)
      CLMCON _ fields -> descend fields
      CLMTUPLE fields -> descend (map snd fields)
      CLMFieldAccess _ value -> collectExprLayouts knownCallables owner value
      CLMCASE checks body -> concatMap collectCheck checks
        ++ collectExprLayouts knownCallables owner body
      CLMPROG values -> descend values
      CLMTYPED value _ -> collectExprLayouts knownCallables owner value
      CLMARRAY values -> descend values
      CLMVECTOR values -> descend values
      CLMMCALL receiver _ arguments -> descend (receiver:arguments)
      CLMSCALL receiver _ arguments -> descend (receiver:arguments)
      CLMNEW _ arguments -> descend arguments
      CLMEFFECT _ arguments -> descend arguments
      CLMREQUEST _ arguments continuation -> descend arguments ++ collectNested continuation
      CLMRESUME value -> collectExprLayouts knownCallables owner value
      CLMHANDLE body handler -> collectExprLayouts knownCallables owner body
        ++ descend (map snd (clmHandlerLets handler))
        ++ descend (map snd (clmHandlerOperations handler))
        ++ maybe [] (collectExprLayouts knownCallables owner . snd)
            (clmHandlerReturn handler)
        ++ maybe [] (collectExprLayouts knownCallables owner)
            (clmHandlerFinally handler)
      CLMENSURE body finalizer -> descend [body, finalizer]
      _ -> []
    descend = concatMap (collectExprLayouts knownCallables owner)
    collectCheck check = case check of
      CLMCheckTag _ value -> collectExprLayouts knownCallables owner value
      CLMCheckLit _ value -> collectExprLayouts knownCallables owner value
    collectNested nested = case nested of
      CLMLam _ body -> collectExprLayouts knownCallables owner body
      CLMLamCases _ bodies -> descend bodies
    isRuntimeCapture name = not (Set.member name knownCallables)
      && not ("__" `isPrefixOf` name)

fixed :: NativeLayoutKind -> String -> Int -> Int -> LifetimeRep -> LayoutSeed
fixed kind identity tag fields lifetime = LayoutSeed kind identity tag (Just fields)
  lifetime
    { providerFieldOwnership = replicate fields StrongField
    , providerReuseClass = Just ReuseClass
        { reuseAllocationFamily = identity
        , reuseSizeBytes = Just (8 + fields * 8)
        , reuseAlignmentBytes = 8
        , reuseEligible = True
        }
    }

fixedWithFields
  :: NativeLayoutKind
  -> String
  -> Int
  -> [FieldOwnership]
  -> LifetimeRep
  -> LayoutSeed
fixedWithFields kind identity tag ownership lifetime =
  let fields = length ownership
  in LayoutSeed kind identity tag (Just fields) lifetime
      { providerFieldOwnership = ownership
      , providerReuseClass = Just ReuseClass
          { reuseAllocationFamily = identity
          , reuseSizeBytes = Just (8 + fields * 8)
          , reuseAlignmentBytes = 8
          , reuseEligible = True
          }
      }

buildDescriptors
  :: LLVMProviderPlan
  -> HashSet Name
  -> HashMap Name (Int, Int)
  -> [LayoutSeed]
  -> [NativeLayoutDescriptor]
buildDescriptors _providerPlan nullaryAsNull classLayouts seeds =
  map toDescriptor unique
  where
    eligible (LayoutSeed (ConstructorLayout name _) _ _ _ _) =
      not (Set.member name nullaryAsNull)
    eligible _ = True
    normalized = map applyClassLayout (filter eligible seeds)
    applyClassLayout seed@(LayoutSeed (ClassLayout name _) identity _ _ lifetime) =
      case Map.lookup name classLayouts of
        Just (tag, fields) -> fixed (ClassLayout name fields) identity tag fields lifetime
        Nothing -> seed
    applyClassLayout seed = seed
    unique = Map.elems $ Map.fromList
      [ (identity, seed)
      | seed@(LayoutSeed _ identity _ _ _) <- normalized
      ]
    toDescriptor (LayoutSeed kind identity tag fields lifetime) =
      NativeLayoutDescriptor
        { nativeLayoutId = NativeLayoutId (stableNativeLayoutId identity)
        , nativeLayoutIdentity = identity
        , nativeLayoutKind = kind
        , nativeLayoutSemanticTag = tag
        , nativeLayoutFieldCount = fields
        , nativeLayoutSizeBytes = (\count -> 8 + count * 8) <$> fields
        , nativeLayoutAlignmentBytes = 8
        , nativeLayoutLifetime = lifetime
        }

stableNativeLayoutId :: String -> Word32
stableNativeLayoutId identity = let hashed = foldl' step 2166136261 identity
  in if hashed == 0 then 1 else hashed
  where
    step hash character = (hash `xor` fromIntegral (fromEnum character)) * 16777619

lambdaParameters :: CLMLam -> [CLMVar]
lambdaParameters (CLMLam parameters _) = parameters
lambdaParameters (CLMLamCases parameters _) = parameters

freeVarsLambda :: CLMLam -> HashSet Name
freeVarsLambda (CLMLam parameters body) = Set.difference
  (Set.fromList (OrderedSet.toList (freeVarsCLM body)))
  (Set.fromList (map fst parameters))
freeVarsLambda (CLMLamCases parameters bodies) = Set.difference
  (Set.fromList (OrderedSet.toList (OrderedSet.unions (map freeVarsCLM bodies))))
  (Set.fromList (map fst parameters))

functionAllocates :: CLMLam -> Bool
functionAllocates = not . null . collectLambdaLayouts Set.empty "<placement>"

scanLambda :: Name -> Int -> CLMLam -> (Int, [OwnershipAction])
scanLambda owner node lambda = case lambda of
  CLMLam _ body -> scanExpr owner node body
  CLMLamCases _ bodies -> scanMany owner node bodies

scanMany :: Name -> Int -> [CLMExpr] -> (Int, [OwnershipAction])
scanMany _ node [] = (node, [])
scanMany owner node (value:rest) =
  let (next, actions) = scanExpr owner node value
      (final, remaining) = scanMany owner next rest
  in (final, actions ++ remaining)

scanExpr :: Name -> Int -> CLMExpr -> (Int, [OwnershipAction])
scanExpr owner node expression =
  let current = node
      local = case expression of
        CLMCON _ _ -> [action OwnershipRetainField]
        CLMTUPLE _ -> [action OwnershipRetainField]
        CLMNEW _ _ -> [action OwnershipRetainField]
        CLMFieldAccess _ _ -> [action OwnershipOpenOwned]
        CLMAPP (CLMID name) _
          | name `elem` ["writeRef", "__writeref", "mutWrite", "__mutwrite"] ->
              [action OwnershipReplaceBarrier]
        _ -> []
      (next, children) = scanMany owner (node + 1) (childExpressions expression)
  in (next, local ++ children)
  where
    action kind = OwnershipAction owner node kind Nothing

childExpressions :: CLMExpr -> [CLMExpr]
childExpressions expression = case expression of
  CLMLAM lambda -> case lambda of
    CLMLam _ body -> [body]
    CLMLamCases _ bodies -> bodies
  CLMBIND _ value -> [value]
  CLMAPP callee arguments -> callee:arguments
  CLMPAP callee arguments -> callee:arguments
  CLMIAP callee arguments -> callee:arguments
  CLMCON _ fields -> fields
  CLMTUPLE fields -> map snd fields
  CLMFieldAccess _ value -> [value]
  CLMCASE checks body -> map checkValue checks ++ [body]
  CLMPROG values -> values
  CLMTYPED value _ -> [value]
  CLMARRAY values -> values
  CLMVECTOR values -> values
  CLMMCALL receiver _ arguments -> receiver:arguments
  CLMSCALL receiver _ arguments -> receiver:arguments
  CLMNEW _ arguments -> arguments
  CLMEFFECT _ arguments -> arguments
  CLMREQUEST _ arguments continuation -> arguments ++ lambdaBodies continuation
  CLMRESUME value -> [value]
  CLMHANDLE body handler -> body
    : map snd (clmHandlerLets handler)
    ++ map snd (clmHandlerOperations handler)
    ++ maybe [] (pure . snd) (clmHandlerReturn handler)
    ++ maybe [] pure (clmHandlerFinally handler)
  CLMENSURE body finalizer -> [body, finalizer]
  _ -> []
  where
    checkValue check = case check of
      CLMCheckTag _ value -> value
      CLMCheckLit _ value -> value
    lambdaBodies lambda = case lambda of
      CLMLam _ body -> [body]
      CLMLamCases _ bodies -> bodies
