-- | Physical ownership materialization for native LIR.
--
-- NativeCore has already selected semantic ownership. This pass realizes that
-- contract after word-level closure and field transport is visible: pointer
-- stores retain their owning edge, owned call arguments receive a token, and
-- owned temporaries with a path-local last use are released. Values whose
-- lifetime crosses unresolved CFG joins are kept conservatively.
module Backends.LLVM.LIROwnership
  ( OwnershipABI
  , CheckedPointerABI
  , LIROwnershipProblem(..)
  , discoverLayoutPlans
  , discoverLayoutPlansWithChecked
  , rewriteLayoutIds
  , rewriteLayoutIdsWithChecked
  , lowerTagSwitches
  , lowerTagTests
  , optimizeLIROwnership
  , materializeOwnership
  , materializeOwnershipWithChecked
  , materializePlannedOwnershipWithChecked
  , verifyMaterializedOwnership
  ) where

import Backends.LLVM.LIR
import Surface (Name)

import Data.List (foldl', nub, sort)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import qualified Data.Set as Set
import Data.Set (Set)

-- | True means that the callee receives an owned token. False is a borrow.
type OwnershipABI = Map Name [Bool]

-- | Per-function erased-pointer safety. Parameter flags align with the LIR
-- ABI; the result flag identifies a pointer-shaped result whose physical
-- value may be immediate, immortal, or managed.
type CheckedPointerABI = Map Name ([Bool], Bool)

-- | A pointer result may borrow from these pointer-parameter positions. An
-- absent entry denotes an independently owned result; an empty set denotes a
-- null or immortal result with no owner dependency.
type BorrowedResultABI = Map Name (Set Int)

analyzeBorrowedResults :: [LFunction] -> BorrowedResultABI
analyzeBorrowedResults functions = converge initial
  where
    internal = Map.fromList [(lfuncName function, function) | function <- functions]
    initial = Map.fromList
      [ (name, Set.fromList
          [ index
          | (index, (_, parameterType)) <- zip [0..] (lfuncParams function)
          , parameterType == LTPtr
          ])
      | (name, function) <- Map.toList internal
      , lfuncRetType function == LTPtr
      , not (lfuncExtern function)
      ]
    converge summaries =
      let next = Map.mapMaybe (borrowedResult summaries) internal
      in if next == summaries then next else converge next

borrowedResult :: BorrowedResultABI -> LFunction -> Maybe (Set Int)
borrowedResult summaries function
  | lfuncExtern function || lfuncRetType function /= LTPtr = Nothing
  | null returnOrigins = Nothing
  | otherwise = Set.unions <$> sequence returnOrigins
  where
    returnOrigins = concatMap resultOrigin (lfuncBlocks function)
    resultOrigin block = case lblockTerm block of
      LRet operand -> [origin Set.empty operand]
      LTailCall target arguments LTPtr ->
        [callOrigin Set.empty target arguments]
      _ -> []
    parameters = Map.fromList
      [ (name, index)
      | (index, (name, parameterType)) <- zip [0..] (lfuncParams function)
      , parameterType == LTPtr
      ]
    definitions = Map.fromList
      [ (name, instruction)
      | block <- lfuncBlocks function
      , (name, instruction) <- lblockInstrs block
      ]
    origin _ LLitNull = Just Set.empty
    origin _ LLitString{} = Just Set.empty
    origin _ LLitCString{} = Just Set.empty
    origin visited (LVar name _)
      | Just index <- Map.lookup name parameters = Just (Set.singleton index)
      | Set.member name visited = Nothing
      | otherwise = case Map.lookup name definitions of
          Nothing -> Nothing
          Just instruction -> instructionOrigin (Set.insert name visited) instruction
    origin _ _ = Nothing
    instructionOrigin visited instruction = case instruction of
      LCopy operand -> origin visited operand
      LBitcast operand _ -> origin visited operand
      LIntToPtr operand -> origin visited operand
      LPtrToInt operand _ -> origin visited operand
      LLoad object _ _ -> origin visited object
      LLoadOwned object _ -> origin visited object
      LLoadUnmanaged object _ _ -> origin visited object
      LPhi incoming _ -> Set.unions <$> mapM (origin visited . fst) incoming
      LCall target arguments LTPtr -> do
        callOrigin visited target arguments
      _ -> Nothing
    callOrigin visited target arguments = do
      dependencies <- Map.lookup target summaries
      Set.unions <$> mapM
        (\index -> maybe Nothing (origin visited) (atMay arguments index))
        (Set.toList dependencies)

-- | Exact immediate/strong/checked field plans observed at allocation sites,
-- keyed by the provisional NativeCore layout ID. Closures and same-arity
-- tuples can therefore specialize without fixed-width pointer masks.
discoverLayoutPlans :: [LFunction] -> Map Int (Set String)
discoverLayoutPlans = discoverLayoutPlansWithChecked Map.empty

discoverLayoutPlansWithChecked
  :: CheckedPointerABI
  -> [LFunction]
  -> Map Int (Set String)
discoverLayoutPlansWithChecked checkedABI =
  foldl' discoverFunction Map.empty
  where
    discoverFunction plans function = foldl' (discoverAllocation definitions stores)
      plans allocations
      where
        definitions = Map.fromList
          [ (name, instruction)
          | block <- lfuncBlocks function
          , (name, instruction) <- lblockInstrs block
          ]
        stores =
          [ (objectName, index, value, fieldCode value)
          | block <- lfuncBlocks function
          , (_, instruction) <- lblockInstrs block
          , (objectName, index, value) <- managedFieldWrite instruction
          ]
        checked = checkedPointerNames checkedABI function definitions
        fieldCode value = case pointerOperand definitions value of
          Nothing -> 'I'
          Just pointer -> case operandVariable pointer of
            Just name | Set.member name checked -> 'C'
            _ -> 'S'
        allocations =
          [ (name, layoutId, fields)
          | block <- lfuncBlocks function
          , (name, instruction) <- lblockInstrs block
          , (layoutId, fields) <- case instruction of
              LAlloc ident count -> [(ident, count)]
              LAllocInline ident count -> [(ident, count)]
              _ -> []
          ]
    discoverAllocation definitions stores plans (name, layoutId, fields) =
      let fieldMap = Map.fromList
            [ (index, code)
            | (objectName, index, _value, code) <- stores
            , objectName == name
            ]
          plan = [Map.findWithDefault 'I' index fieldMap
            | index <- [0 .. fields - 1]]
      in Map.insertWith Set.union layoutId (Set.singleton plan) plans

managedFieldWrite :: LInstr -> [(Name, Int, LOperand)]
managedFieldWrite instruction = case instruction of
  LStore value (LVar objectName _) index -> [(objectName, index, value)]
  LReplaceField value (LVar objectName _) index ->
    [(objectName, index, value)]
  _ -> []

checkedPointerNames
  :: CheckedPointerABI
  -> LFunction
  -> Map Name LInstr
  -> Set Name
checkedPointerNames checkedABI function definitions = Set.unions
  [ Set.fromList (concatMap (reachable aliases) seeds)
  , Set.fromList seeds
  ]
  where
    aliases = aliasGraph definitions
    (parameterChecks, _) = Map.findWithDefault ([], False)
      (lfuncName function) checkedABI
    checkedParameters =
      [ name
      | ((name, parameterType), needsCheck) <- zip (lfuncParams function)
          (parameterChecks ++ repeat False)
      , needsCheck
      , parameterType == LTPtr
      ]
    checkedResults =
      [ name
      | (name, instruction) <- Map.toList definitions
      , target <- case instruction of
          LCall called _ LTPtr -> [called]
          _ -> []
      , snd (Map.findWithDefault ([], False) target checkedABI)
      ]
    erasedWordCasts =
      [ name
      | (name, LIntToPtr{}) <- Map.toList definitions
      ]
    explicitlyOpaqueLoads =
      [ name
      | (name, LLoadOwned{}) <- Map.toList definitions
      ]
    seeds = checkedParameters ++ checkedResults ++ erasedWordCasts
      ++ explicitlyOpaqueLoads

rewriteLayoutIds :: Map (Int, String) Int -> [LFunction] -> [LFunction]
rewriteLayoutIds = rewriteLayoutIdsWithChecked Map.empty

rewriteLayoutIdsWithChecked
  :: CheckedPointerABI
  -> Map (Int, String) Int
  -> [LFunction]
  -> [LFunction]
rewriteLayoutIdsWithChecked checkedABI remapping = map rewriteFunction
  where
    plans = discoverLayoutPlansForFunction checkedABI
    rewriteFunction function = function
      { lfuncBlocks = map (rewriteBlock (plans function)) (lfuncBlocks function) }
    rewriteBlock allocationPlans block = block
      { lblockInstrs =
          [ (name, rewriteInstruction allocationPlans name instruction)
          | (name, instruction) <- lblockInstrs block
          ]
      }
    rewriteInstruction allocationPlans name instruction = case instruction of
      LAlloc layoutId fields -> LAlloc
        (mapped allocationPlans name layoutId) fields
      LAllocInline layoutId fields -> LAllocInline
        (mapped allocationPlans name layoutId) fields
      other -> other
    mapped allocationPlans name layoutId = case Map.lookup name allocationPlans of
      Nothing -> layoutId
      Just plan -> Map.findWithDefault layoutId (layoutId, plan) remapping

-- | Replace semantic-tag descriptor lookups that feed a switch with a direct
-- switch over the immutable provider layout ID in the object header.  A
-- semantic constructor tag can name several specialized physical layouts, so
-- every matching layout ID is routed to the same case block.  Standalone tag
-- values keep 'LGetTag' and its runtime fallback.
lowerTagSwitches :: [(Int, Int)] -> [LFunction] -> [LFunction]
lowerTagSwitches layouts = map lowerFunction
  where
    bySemanticTag = Map.fromListWith (++)
      [ (semanticTag, [toInteger layoutId])
      | (layoutId, semanticTag) <- layouts
      ]

    lowerFunction function = function
      { lfuncBlocks = map lowerBlock (lfuncBlocks function) }

    lowerBlock block = case lblockTerm block of
      LSwitch (LVar tagName _) fallback cases
        | Just object <- lookupTagSource tagName (lblockInstrs block)
        , all (hasLayouts . fst) cases ->
            block
              { lblockInstrs = map (lowerTagRead tagName object)
                  (lblockInstrs block)
              , lblockTerm = LSwitch (LVar tagName LTWord32) fallback
                  [ (layoutId, label)
                  | (semanticTag, label) <- cases
                  , layoutId <- Map.findWithDefault []
                      (fromInteger semanticTag) bySemanticTag
                  ]
              }
      _ -> block

    hasLayouts semanticTag = Map.member (fromInteger semanticTag) bySemanticTag

    lookupTagSource tagName instructions = case
      [ object
      | (name, LGetTag object) <- instructions
      , name == tagName
      ] of
        [object] -> Just object
        _ -> Nothing

    lowerTagRead tagName object (name, LGetTag _)
      | name == tagName = (name, LLoadRaw object LTWord32)
    lowerTagRead _ _ instruction = instruction

-- | Resolve semantic constructor-tag predicates to direct comparisons against
-- every provider layout carrying that tag. The target provider invokes this
-- only after field-plan specialization has assigned final physical IDs.
lowerTagTests :: [(Int, Int)] -> [LFunction] -> [LFunction]
lowerTagTests layouts = map lowerFunction
  where
    bySemanticTag = Map.fromListWith (++)
      [ (semanticTag, [layoutId])
      | (layoutId, semanticTag) <- layouts
      ]
    lowerFunction function = function
      { lfuncBlocks = map lowerBlock (lfuncBlocks function) }
    lowerBlock block = block
      { lblockInstrs =
          [ (name, case instruction of
              LTagEquals semanticTag object -> case
                Map.lookup semanticTag bySemanticTag of
                  Just layoutIds -> LLayoutEquals layoutIds object
                  Nothing -> instruction
              other -> other)
          | (name, instruction) <- lblockInstrs block
          ]
      }

discoverLayoutPlansForFunction
  :: CheckedPointerABI
  -> LFunction
  -> Map Name String
discoverLayoutPlansForFunction checkedABI function = Map.fromList
  [ (name, planFor name fields)
  | block <- lfuncBlocks function
  , (name, instruction) <- lblockInstrs block
  , fields <- case instruction of
      LAlloc _ count -> [count]
      LAllocInline _ count -> [count]
      _ -> []
  ]
  where
    definitions = Map.fromList
      [ (name, instruction)
      | block <- lfuncBlocks function
      , (name, instruction) <- lblockInstrs block
      ]
    checked = checkedPointerNames checkedABI function definitions
    stores =
      [ (objectName, index, value)
      | block <- lfuncBlocks function
      , (_, instruction) <- lblockInstrs block
      , (objectName, index, value) <- managedFieldWrite instruction
      ]
    planFor objectName fields =
      let fieldMap = Map.fromList
            [ (index, case pointerOperand definitions value of
                Just pointer -> case operandVariable pointer of
                  Just name | Set.member name checked -> 'C'
                  _ -> 'S'
                Nothing -> 'I')
            | (storedObject, index, value) <- stores
            , storedObject == objectName
            ]
      in [Map.findWithDefault 'I' index fieldMap | index <- [0 .. fields - 1]]

data LIROwnershipProblem = LIROwnershipProblem
  { lirOwnershipFunction :: Name
  , lirOwnershipSummary :: String
  , lirOwnershipDetail :: String
  } deriving (Show, Eq)

materializeOwnership
  :: OwnershipABI
  -> [LFunction]
  -> Either [LIROwnershipProblem] [LFunction]
materializeOwnership abi = materializeOwnershipWithChecked abi Map.empty

materializeOwnershipWithChecked
  :: OwnershipABI
  -> CheckedPointerABI
  -> [LFunction]
  -> Either [LIROwnershipProblem] [LFunction]
materializeOwnershipWithChecked abi checkedABI =
  materializePlannedOwnershipWithChecked abi checkedABI
    . optimizeLIROwnership abi

-- | Run the LIR ownership optimization rules before physical retain/release
-- insertion. Production invokes this through the registered
-- @ownership.optimize-lir@ pass; the composite entry point above remains for
-- focused pure tests.
optimizeLIROwnership :: OwnershipABI -> [LFunction] -> [LFunction]
optimizeLIROwnership abi functions =
  let runtimeABI = ownershipRuntimeABI abi
      joinScalarized = map scalarReplaceJoinedImmediateAggregates functions
      scalarized = map scalarReplaceLocalAggregates joinScalarized
      fieldPlanned = map planOwnedFieldTransfers scalarized
      arrayFieldPlanned = map planArrayFieldTransfers fieldPlanned
      tailExposed = map exposeArrayTailReplacements arrayFieldPlanned
      reuseBorrows = analyzeBorrowedResults tailExposed
      reusePlanned = map (planFunctionReuse runtimeABI reuseBorrows) tailExposed
      slotPlanned = map planArraySlotTransfers reusePlanned
      preMoveBorrows = analyzeBorrowedResults slotPlanned
      movePlanned = map (planFunctionMoves preMoveBorrows) slotPlanned
  in map planArrayRebindingTransfers movePlanned

materializePlannedOwnershipWithChecked
  :: OwnershipABI
  -> CheckedPointerABI
  -> [LFunction]
  -> Either [LIROwnershipProblem] [LFunction]
materializePlannedOwnershipWithChecked abi checkedABI functions =
  let runtimeABI = ownershipRuntimeABI abi
      borrowedResults = analyzeBorrowedResults functions
      lowered = map
        (specializeCheckedOwnership checkedABI
          . materializeFunction runtimeABI borrowedResults)
        functions
      problems = concatMap
        (verifyMaterializedOwnershipWithResults runtimeABI borrowedResults) lowered
  in if null problems then Right lowered else Left problems

ownershipRuntimeABI :: OwnershipABI -> OwnershipABI
ownershipRuntimeABI abi =
  Map.insert "tlm_array_replace_take_rebind_acyclic_known"
        [False, False, True, False] $
        Map.insert "tlm_array_replace_take_rebind_known"
          [False, False, True, False] $
        Map.insert "tlm_array_replace_take_acyclic_known"
          [False, False, True] $ Map.insert "tlm_array_replace_take_known"
          [False, False, True] abi

data JoinedScalarPlan = JoinedScalarPlan
  { joinedScalarPhi :: Name
  , joinedScalarFields :: [(Name, LInstr)]
  , joinedScalarRemoved :: Set Name
  , joinedScalarReplacements :: Map Name LInstr
  }

-- | Scalar-replace an immediate aggregate selected by a pointer phi. Every
-- predecessor must construct and fully initialize one same-width aggregate,
-- and the merged value may only be projected or tested. Managed fields and
-- partial/null alternatives stay on the ordinary ownership path.
scalarReplaceJoinedImmediateAggregates :: LFunction -> LFunction
scalarReplaceJoinedImmediateAggregates function
  | lfuncExtern function = function
  | otherwise = function { lfuncBlocks = map rewriteBlock (lfuncBlocks function) }
  where
    namedInstructions =
      [ (lblockName block, index, name, instruction)
      | block <- lfuncBlocks function
      , (index, (name, instruction)) <- zip [0..] (lblockInstrs block)
      ]
    definitions = Map.fromList
      [(name, instruction) | (_, _, name, instruction) <- namedInstructions]
    definitionSites = Map.fromList
      [(name, (blockName, index))
      | (blockName, index, name, _) <- namedInstructions]
    blocks = Map.fromList
      [(lblockName block, block) | block <- lfuncBlocks function]
    predecessors = Map.fromListWith Set.union
      [ (successor, Set.singleton (lblockName block))
      | block <- lfuncBlocks function
      , successor <- blockSuccessors block
      ]
    usedNames = Set.fromList
      (map fst (lfuncParams function)
        ++ [name | (_, _, name, _) <- namedInstructions])
    (_, selectedPlans) = foldl' selectPlan (Set.empty, []) phiCandidates
    phiCandidates =
      [ (blockName, name, incoming)
      | (blockName, _, name, LPhi incoming LTPtr) <- namedInstructions
      ]
    selectPlan state@(claimed, plans) candidate = case analyzePlan candidate of
      Just plan
        | Set.null (Set.intersection claimed (planClaims plan)) ->
            (Set.union claimed (planClaims plan), plan : plans)
      _ -> state
    planClaims plan = Set.union (joinedScalarRemoved plan)
      (Map.keysSet (joinedScalarReplacements plan))

    analyzePlan (mergeBlock, phiName, incoming)
      | null incoming = Nothing
      | otherwise = do
          inputs <- mapM (analyzeInput mergeBlock phiName) incoming
          fieldCount <- case nub
              [count | (_, _, count, _, _, _) <- inputs] of
            [count] | count > 0 -> Just count
            _ -> Nothing
          generated <- mapM (fieldPhi phiName inputs) [0 .. fieldCount - 1]
          let generatedNames = Set.fromList (map fst generated)
              phiEscapes = any
                (elem (objectOperand phiName)
                  . terminatorOperands . lblockTerm)
                (lfuncBlocks function)
          if phiEscapes
              || not (Set.null (Set.intersection generatedNames usedNames))
            then Nothing else do
              replacements <- replacementsFor phiName inputs generated
              let removed = Set.fromList
                    (phiName : concat
                      [ allocationName : storeNames
                      | (allocationName, _, _, _, _, storeNames) <- inputs
                      ])
              pure JoinedScalarPlan
                { joinedScalarPhi = phiName
                , joinedScalarFields = generated
                , joinedScalarRemoved = removed
                , joinedScalarReplacements = replacements
                }

    analyzeInput mergeBlock phiName (LVar allocationName LTPtr, predecessor) = do
      (definitionBlock, allocationIndex) <- Map.lookup allocationName definitionSites
      if not (linearPath definitionBlock predecessor)
        then Nothing else do
          (layoutId, fieldCount) <- case Map.lookup allocationName definitions of
            Just (LAllocInline layout fields) -> Just (layout, fields)
            _ -> Nothing
          predecessorBlock <- Map.lookup predecessor blocks
          if mergeBlock `notElem` blockSuccessors predecessorBlock
            then Nothing else do
              let stores =
                    [ (name, index, field, value)
                    | (blockName, index, name,
                        LStore value (LVar objectName LTPtr) field) <-
                        namedInstructions
                    , blockName == definitionBlock
                    , objectName == allocationName
                    , index > allocationIndex
                    ]
                  fieldMap = Map.fromList
                    [(field, value) | (_, _, field, value) <- stores]
                  validFields = Map.keysSet fieldMap
                    == Set.fromList [0 .. fieldCount - 1]
                    && length stores == fieldCount
                    && all (\(_, _, _, value) ->
                        pointerOperand definitions value == Nothing) stores
                  allowedUse (_, _, useName, instruction) =
                    objectOperand allocationName `notElem` instructionOperands instruction
                      || useName == phiName
                      || case instruction of
                          LStore _ (LVar objectName LTPtr) field ->
                            objectName == allocationName
                              && field >= 0 && field < fieldCount
                          _ -> False
                  noTerminatorUse = all
                    (notElem (objectOperand allocationName)
                      . terminatorOperands . lblockTerm)
                    (lfuncBlocks function)
              if validFields && all allowedUse namedInstructions && noTerminatorUse
                then Just (allocationName, layoutId, fieldCount, predecessor,
                  fieldMap, [name | (name, _, _, _) <- stores])
                else Nothing
    analyzeInput _ _ _ = Nothing

    fieldPhi phiName inputs field = do
      incoming <- mapM inputField inputs
      resultType <- case nub (map (operandType . fst) incoming) of
        [fieldType] | fieldType /= LTPtr -> Just fieldType
        _ -> Nothing
      let fieldName = phiName ++ "_scalar_" ++ show field
      pure (fieldName, LPhi incoming resultType)
      where
        inputField (_, _, _, predecessor, fields, _) = do
          value <- Map.lookup field fields
          pure (value, predecessor)

    replacementsFor phiName inputs generated = do
      rewritten <- mapM replacement uses
      pure (Map.fromList rewritten)
      where
        fieldOperands = Map.fromList
          [ (field, LVar name (instrResultType instruction))
          | (field, (name, instruction)) <- zip [0..] generated
          ]
        layouts = [layoutId | (_, layoutId, _, _, _, _) <- inputs]
        uses =
          [ (name, instruction)
          | (_, _, name, instruction) <- namedInstructions
          , objectOperand phiName `elem` instructionOperands instruction
          ]
        replacement (name, instruction) = case instruction of
          LLoad (LVar objectName LTPtr) field resultType
            | objectName == phiName -> do
                value <- Map.lookup field fieldOperands
                if operandType value == resultType
                  then Just (name, LCopy value) else Nothing
          LLayoutEquals accepted (LVar objectName LTPtr)
            | objectName == phiName -> case nub
                [layoutId `elem` accepted | layoutId <- layouts] of
                  [answer] -> Just (name, LCopy (LLitBool answer))
                  _ -> Nothing
          LIsNotNull (LVar objectName LTPtr)
            | objectName == phiName -> Just (name, LCopy (LLitBool True))
          _ -> Nothing

    generatedByPhi = Map.fromList
      [(joinedScalarPhi plan, joinedScalarFields plan) | plan <- selectedPlans]
    removedNames = Set.unions (map joinedScalarRemoved selectedPlans)
    replacements = Map.unions (map joinedScalarReplacements selectedPlans)
    rewriteBlock block = block
      { lblockInstrs = concatMap rewriteInstruction (lblockInstrs block) }
    rewriteInstruction named@(name, _)
      | Just generated <- Map.lookup name generatedByPhi = generated
      | Set.member name removedNames = []
      | Just replacement <- Map.lookup name replacements = [(name, replacement)]
      | otherwise = [named]
    objectOperand name = LVar name LTPtr
    linearPath start target = go Set.empty start
      where
        go visited current
          | current == target = True
          | Set.member current visited = False
          | otherwise = case Map.lookup current blocks of
              Just block -> case lblockTerm block of
                LBr next
                  | Map.findWithDefault Set.empty next predecessors
                      == Set.singleton current ->
                      go (Set.insert current visited) next
                _ -> False
              Nothing -> False
    blockSuccessors block = case lblockTerm block of
      LBr target -> [target]
      LCondBr _ yes no -> [yes, no]
      LSwitch _ fallback cases -> fallback : map snd cases
      _ -> []

-- | Eliminate a same-block, nonescaping fixed aggregate when all of its fields
-- are immediate words. This is allocation-granular scalar replacement: every
-- load is rewritten to the dominating stored SSA value, and the allocation
-- plus its field stores disappear. Managed fields stay on the ownership path.
scalarReplaceLocalAggregates :: LFunction -> LFunction
scalarReplaceLocalAggregates function
  | lfuncExtern function = function
  | otherwise = function { lfuncBlocks = map rewriteBlock (lfuncBlocks function) }
  where
    definitions = Map.fromList
      [ (name, instruction)
      | block <- lfuncBlocks function
      , (name, instruction) <- lblockInstrs block
      ]
    rewriteBlock block = block { lblockInstrs = rewritten }
      where
        instructions = lblockInstrs block
        candidates =
          [ (index, name, fields)
          | (index, (name, instruction)) <- zip [0..] instructions
          , fields <- case instruction of
              LAllocInline _ count -> [count]
              LAllocTupleInline count -> [count]
              _ -> []
          ]
        (removed, replacements) = foldl' selectCandidate
          (Set.empty, Map.empty) candidates
        selectCandidate state@(alreadyRemoved, existingReplacements)
            (allocationIndex, objectName, fieldCount) =
          case analyzeCandidate allocationIndex objectName fieldCount of
            Nothing -> state
            Just (ownedInstructions, loadReplacements) ->
              ( Set.union alreadyRemoved ownedInstructions
              , Map.union existingReplacements loadReplacements
              )
        analyzeCandidate allocationIndex objectName fieldCount
          | objectEscapesBlock objectName = Nothing
          | null objectInstructions = Nothing
          | any (not . supportedUse . snd) objectInstructions = Nothing
          | otherwise = scan Map.empty Set.empty objectInstructions
          where
            objectInstructions =
              [ (index, instruction)
              | (index, (_, instruction)) <- zip [0..] instructions
              , index /= allocationIndex
              , objectOperand objectName `elem` instructionOperands instruction
              ]
            supportedUse instruction = case instruction of
              LStore value (LVar storedName LTPtr) index ->
                storedName == objectName
                  && index >= 0 && index < fieldCount
                  && pointerOperand definitions value == Nothing
              LLoad (LVar loadedName LTPtr) index resultType ->
                loadedName == objectName
                  && index >= 0 && index < fieldCount
                  && resultType /= LTPtr
              _ -> False
            scan fields removedHere [] = Just
              (Set.insert allocationIndex removedHere, Map.empty)
            scan fields removedHere ((index, instruction):rest) =
              case instruction of
                LStore value _ field ->
                  scan (Map.insert field value fields)
                    (Set.insert index removedHere) rest
                LLoad _ field resultType -> case Map.lookup field fields of
                  Just value | operandType value == resultType -> do
                    (removedAfter, replacementsAfter) <-
                      scan fields removedHere rest
                    return (removedAfter,
                      Map.insert index value replacementsAfter)
                  _ -> Nothing
                _ -> Nothing
        objectEscapesBlock objectName = or
          [ lblockName other /= lblockName block
              && any (usesObject objectName . snd) (lblockInstrs other)
                || terminatorUsesObject objectName (lblockTerm other)
          | other <- lfuncBlocks function
          ]
        usesObject objectName instruction =
          objectOperand objectName `elem` instructionOperands instruction
        rewritten =
          [ case Map.lookup index replacements of
              Just value -> (name, LCopy value)
              Nothing -> named
          | (index, named@(name, _)) <- zip [0..] instructions
          , Set.notMember index removed
          ]
    objectOperand name = LVar name LTPtr
    terminatorUsesObject name terminator =
      objectOperand name `elem` terminatorOperands terminator

-- | Realize NativeCore's OpenOwned intent for a local, nonescaping aggregate.
-- A statically strong field that is opened exactly once can move its edge into
-- the result token. The runtime checks uniqueness and falls back to retain on
-- an unexpected alias, so this remains correct across conservative lowering.
planOwnedFieldTransfers :: LFunction -> LFunction
planOwnedFieldTransfers function
  | lfuncExtern function = function
  | otherwise = function { lfuncBlocks = map rewriteBlock (lfuncBlocks function) }
  where
    definitions = Map.fromList
      [ (name, instruction)
      | block <- lfuncBlocks function
      , (name, instruction) <- lblockInstrs block
      ]
    allInstructions =
      [ (lblockName block, index, instruction)
      | block <- lfuncBlocks function
      , (index, (_, instruction)) <- zip [0..] (lblockInstrs block)
      ]
    terminators =
      [(lblockName block, lblockTerm block) | block <- lfuncBlocks function]
    transferable = Map.fromListWith Set.union
      [ (blockName, Set.fromList loadIndices)
      | block <- lfuncBlocks function
      , let blockName = lblockName block
      , (_, (objectName, allocation)) <- zip [0..] (lblockInstrs block)
      , allocationFields allocation /= Nothing
      , objectIsLocal blockName objectName
      , let loadIndices = transferableLoads block objectName
      , not (null loadIndices)
      ]
    allocationFields instruction = case instruction of
      LAllocInline _ fields -> Just fields
      LAllocTupleInline fields -> Just fields
      _ -> Nothing
    objectIsLocal ownerBlock objectName =
      all (allowedUse ownerBlock objectName) uses
        && all (not . terminatorUses objectName . snd) terminators
      where
        object = LVar objectName LTPtr
        uses =
          [ (blockName, instruction)
          | (blockName, _, instruction) <- allInstructions
          , object `elem` instructionOperands instruction
          ]
    allowedUse ownerBlock objectName (blockName, instruction)
      | blockName /= ownerBlock = False
      | otherwise = case instruction of
          LStore _ (LVar name LTPtr) _ -> name == objectName
          LLoadOwned (LVar name LTPtr) _ -> name == objectName
          LGetTag (LVar name LTPtr) -> name == objectName
          LTagEquals _ (LVar name LTPtr) -> name == objectName
          LLayoutEquals _ (LVar name LTPtr) -> name == objectName
          _ -> False
    transferableLoads block objectName =
      [ index
      | (index, (_, LLoadOwned (LVar name LTPtr) field)) <-
          zip [0..] (lblockInstrs block)
      , name == objectName
      , fieldOpenedOnce field
      , strongInitializationBefore index field
      ]
      where
        fieldOpenedOnce field = length
          [ ()
          | (_, LLoadOwned (LVar name LTPtr) loadedField) <-
              lblockInstrs block
          , name == objectName
          , loadedField == field
          ] == 1
        strongInitializationBefore loadIndex field = or
          [ pointerOperand definitions value /= Nothing
          | (index, (_, LStore value (LVar name LTPtr) storedField)) <-
              zip [0..] (lblockInstrs block)
          , index < loadIndex
          , name == objectName
          , storedField == field
          ]
    terminatorUses name terminator =
      LVar name LTPtr `elem` terminatorOperands terminator
    rewriteBlock block = block
      { lblockInstrs =
          [ if Set.member index selected
              then rewrite instructionName instruction
              else (instructionName, instruction)
          | (index, (instructionName, instruction)) <-
              zip [0..] (lblockInstrs block)
          ]
      }
      where
        selected = Map.findWithDefault Set.empty
          (lblockName block) transferable
        rewrite name (LLoadOwned object field) =
          (name, LCall "tlm_take_owned_field_known"
            [object, LLitInt (toInteger field) LTInt32] LTInt64)
        rewrite name instruction = (name, instruction)

-- | Fuse a proved owned read followed by clearing the same mutable slot.  The
-- replacement may move earlier only across instructions that cannot observe
-- the array; calls and direct array uses are barriers.  The runtime operation
-- returns the slot's existing ownership token without retain/drop traffic.
planArraySlotTransfers :: LFunction -> LFunction
planArraySlotTransfers function
  | lfuncExtern function = function
  | otherwise = function { lfuncBlocks = map rewriteBlock (lfuncBlocks function) }
  where
    rewriteBlock block = block { lblockInstrs = rewritten }
      where
        instructions = lblockInstrs block
        (_, transfers) = foldl' selectTransfer (Set.empty, Map.empty)
          [ (index, name, array, itemIndex)
          | (index, (name, LCall "tlm_array_get_owned_known"
              [array, itemIndex] LTPtr)) <- zip [0..] instructions
          ]
        selectTransfer state@(claimed, selected)
            (getIndex, getName, array, itemIndex) =
          case findClear array itemIndex (getIndex + 1) of
            Just clearIndex | Set.notMember clearIndex claimed ->
              (Set.insert clearIndex claimed,
                Map.insert getIndex (getName, array, itemIndex, clearIndex)
                  selected)
            _ -> state
        findClear array itemIndex = go
          where
            go index
              | index >= length instructions = Nothing
              | otherwise = case snd (instructions !! index) of
                  LCall target [writtenArray, writtenIndex, value] LTVoid
                    | target `elem`
                        [ "tlm_array_replace_known"
                        , "tlm_array_replace_acyclic_known"
                        ]
                    , writtenArray == array
                    , writtenIndex == itemIndex
                    , zeroWord value -> Just index
                  instruction
                    | observationBarrier array instruction -> Nothing
                    | otherwise -> go (index + 1)
        clearIndices = Set.fromList
          [ clearIndex
          | (_, _, _, clearIndex) <- Map.elems transfers
          ]
        rewritten =
          [ case Map.lookup index transfers of
              Just (name, array, itemIndex, _) ->
                (name, LCall "tlm_array_take_known"
                  [array, itemIndex] LTPtr)
              Nothing -> named
          | (index, named) <- zip [0..] instructions
          , Set.notMember index clearIndices
          ]
    zeroWord value = case value of
      LLitInt 0 _ -> True
      LLitNull -> True
      _ -> False
    observationBarrier array instruction = case instruction of
      LCall{} -> True
      LCallPtr{} -> True
      _ -> array `elem` instructionOperands instruction

-- | Select the consuming variant of a strong array replacement when its value
-- is a local owned token at its final use. The two barriers have identical
-- value semantics and differ only in their ownership ABI.
planFunctionMoves :: BorrowedResultABI -> LFunction -> LFunction
planFunctionMoves borrowedResults function = function
  { lfuncBlocks = map rewriteBlock (lfuncBlocks function) }
  where
    definitions = Map.fromList
      [ (name, instruction)
      | block <- lfuncBlocks function
      , (name, instruction) <- lblockInstrs block
      ]
    aliases = ownershipAliasGraph definitions
    rootOf name = case sort (reachable aliases name) of
      root:_ -> root
      [] -> name
    rootOfOperand operand = rootOf <$> operandVariable operand
    directUses = semanticUses rootOf (lfuncBlocks function)
    ownedLocalRoots = Set.fromList
      [ rootOf name
      | (name, instruction) <- Map.toList definitions
      , verifierOwnsResult definitions instruction
      ]
    definitionSites = Map.fromList
      [ (rootOf name, (lblockName block, index))
      | block <- lfuncBlocks function
      , (index, (name, instruction)) <- zip [0..] (lblockInstrs block)
      , verifierOwnsResult definitions instruction
      ]
    movable blockName index value = do
      pointer <- pointerOperand definitions value
      root <- rootOfOperand pointer
      (definitionBlock, definitionIndex) <- Map.lookup root definitionSites
      if Set.member root ownedLocalRoots
          && borrowedValueBases definitions aliases borrowedResults pointer
              == Nothing
          && definitionBlock == blockName
          && definitionIndex < index
          && singleBlockLastUse root directUses == Just (blockName, index)
        then Just root else Nothing
    rewriteBlock block = block
      { lblockInstrs =
          [ rewriteInstruction (lblockName block) index named
          | (index, named) <- zip [0..] (lblockInstrs block)
          ]
      }
    rewriteInstruction blockName index (name,
        LCall target [array, itemIndex, value] LTVoid)
      | Just consumingTarget <- consumingReplacement target
      , Just _ <- movable blockName index value =
          (name, LCall consumingTarget [array, itemIndex, value] LTVoid)
    rewriteInstruction _ _ named = named
    consumingReplacement "tlm_array_replace_known" =
      Just "tlm_array_replace_take_known"
    consumingReplacement "tlm_array_replace_acyclic_known" =
      Just "tlm_array_replace_take_acyclic_known"
    consumingReplacement _ = Nothing

-- | Expose a final mutable-array replacement as an ordinary instruction so
-- the linear move planner can select its consuming ABI. The old tail form
-- forced ownership materialization to retain the replacement and release the
-- same token immediately before returning.
exposeArrayTailReplacements :: LFunction -> LFunction
exposeArrayTailReplacements function
  | lfuncExtern function = function
  | otherwise = function { lfuncBlocks = map rewriteBlock (lfuncBlocks function) }
  where
    usedNames = Set.fromList
      [ name | block <- lfuncBlocks function, (name, _) <- lblockInstrs block ]
    rewriteBlock block = case lblockTerm block of
      LTailCallVoid target arguments
        | target `elem`
            ["tlm_array_replace_known", "tlm_array_replace_acyclic_known"] -> block
        { lblockInstrs = lblockInstrs block ++
            [(freshName base usedNames,
              LCall target arguments LTVoid)]
        , lblockTerm = LRetVoid
        }
        where
          base = "_array_tail_replace_" ++ sanitize (lblockName block)
      _ -> block
    freshName base names = head
      [ candidate
      | suffix <- [0 :: Int ..]
      , let candidate = base ++ "_" ++ show suffix
      , Set.notMember candidate names
      ]

-- | Fuse replacement by a field of the object currently held in that exact
-- strong slot. The runtime can move both edges when the array and object are
-- local and unique; its checked fallback preserves the ordinary retain/drop
-- semantics for aliases and future shared storage.
planArrayFieldTransfers :: LFunction -> LFunction
planArrayFieldTransfers function
  | lfuncExtern function = function
  | otherwise = function { lfuncBlocks = map rewriteBlock (lfuncBlocks function) }
  where
    definitions = Map.fromList
      [ (name, instruction)
      | block <- lfuncBlocks function
      , (name, instruction) <- lblockInstrs block
      ]
    rewriteBlock block = block
      { lblockInstrs = map rewriteInstruction (lblockInstrs block) }
    rewriteInstruction named@(name,
        LCall target [array, itemIndex, value] LTVoid)
      | Just fusedTarget <- fusedReplacement target =
          case replacementField value of
            Just (owner, field, readArray, readIndex)
              | array == readArray && itemIndex == readIndex ->
                  (name, LCall fusedTarget
                    [ array
                    , itemIndex
                    , owner
                    , LLitInt (toInteger field) LTInt32
                    ] LTVoid)
            _ -> named
    rewriteInstruction named = named

    fusedReplacement "tlm_array_replace_known" =
      Just "tlm_array_replace_owned_field_known"
    fusedReplacement "tlm_array_replace_acyclic_known" =
      Just "tlm_array_replace_owned_field_acyclic_known"
    fusedReplacement _ = Nothing

    replacementField value = do
      pointer <- pointerOperand definitions value
      (owner, field) <- projectedField Set.empty pointer
      (readArray, readIndex) <- ownedArrayRead Set.empty owner
      pure (owner, field, readArray, readIndex)

    projectedField visited (LVar name _)
      | Set.member name visited = Nothing
      | otherwise = case Map.lookup name definitions of
          Just (LIntToPtr word) -> projectedWord next word
          Just (LCopy operand) -> projectedField next operand
          Just (LBitcast operand _) -> projectedField next operand
          _ -> projectedWord next (LVar name LTInt64)
      where next = Set.insert name visited
    projectedField _ _ = Nothing

    projectedWord visited (LVar name _)
      | Set.member name visited = Nothing
      | otherwise = case Map.lookup name definitions of
          Just (LLoad owner field LTInt64) -> do
            pointer <- pointerOperand definitions owner
            pure (pointer, field)
          Just (LCopy operand) -> projectedWord next operand
          Just (LBitcast operand _) -> projectedWord next operand
          _ -> Nothing
      where next = Set.insert name visited
    projectedWord _ _ = Nothing

    ownedArrayRead visited owner@(LVar name _)
      | Set.member name visited = Nothing
      | otherwise = case Map.lookup name definitions of
          Just (LCall "tlm_array_get_owned_known"
              [array, itemIndex] LTPtr) -> Just (array, itemIndex)
          Just (LCopy operand) -> ownedArrayRead next operand
          Just (LBitcast operand _) -> ownedArrayRead next operand
          _ -> case pointerOperand definitions owner of
            Just pointer | pointer /= owner -> ownedArrayRead next pointer
            _ -> Nothing
      where next = Set.insert name visited
    ownedArrayRead _ _ = Nothing

-- | Complete the opposite mutable-slot transfer: a fresh aggregate captures
-- the old slot token in one of its strong fields and is then installed back
-- into that same slot. The runtime can rebind the old edge directly while the
-- ordinary consuming replacement remains the conservative fallback.
planArrayRebindingTransfers :: LFunction -> LFunction
planArrayRebindingTransfers function
  | lfuncExtern function = function
  | otherwise = function { lfuncBlocks = map rewriteBlock (lfuncBlocks function) }
  where
    definitions = Map.fromList
      [ (name, instruction)
      | block <- lfuncBlocks function
      , (name, instruction) <- lblockInstrs block
      ]
    definitionSites = Map.fromList
      [ (name, (lblockName block, index))
      | block <- lfuncBlocks function
      , (index, (name, _)) <- zip [0..] (lblockInstrs block)
      ]
    rewriteBlock block = block
      { lblockInstrs =
          [ rewriteInstruction (lblockName block) index named
          | (index, named) <- zip [0..] (lblockInstrs block)
          ]
      }
    rewriteInstruction blockName callIndex named@(name,
        LCall target [array, itemIndex, value] LTVoid)
      | Just fusedTarget <- rebindTarget target
      , Just replacement <- pointerOperand definitions value
      , Just replacementName <- operandVariable replacement
      , Just (definitionBlock, definitionIndex) <-
          Map.lookup replacementName definitionSites
      , definitionBlock == blockName
      , definitionIndex < callIndex
      , allocationResult replacementName
      , Just field <- capturedSlotField blockName callIndex replacement
          array itemIndex =
          (name, LCall fusedTarget
            [ array
            , itemIndex
            , replacement
            , LLitInt (toInteger field) LTInt32
            ] LTVoid)
      | otherwise = named
    rewriteInstruction _ _ named = named

    rebindTarget "tlm_array_replace_take_known" =
      Just "tlm_array_replace_take_rebind_known"
    rebindTarget "tlm_array_replace_take_acyclic_known" =
      Just "tlm_array_replace_take_rebind_acyclic_known"
    rebindTarget _ = Nothing

    allocationResult name = case Map.lookup name definitions of
      Just LAllocInline{} -> True
      Just LAllocTupleInline{} -> True
      Just LReuseOrAlloc{} -> True
      _ -> False

    capturedSlotField blockName callIndex replacement array itemIndex =
      firstJust
        [ Just oldField
        | block <- lfuncBlocks function
        , lblockName block == blockName
        , (storeIndex, (_, LStore stored object oldField)) <-
            zip [0..] (lblockInstrs block)
        , storeIndex < callIndex
        , object == replacement
        , Just storedPointer <- [pointerOperand definitions stored]
        , originatesFromSlot Set.empty storedPointer array itemIndex
        ]

    originatesFromSlot visited owner@(LVar ownerName _)
        array itemIndex
      | Set.member ownerName visited = False
      | otherwise = case Map.lookup ownerName definitions of
          Just (LCall "tlm_array_get_owned_known"
              [readArray, readIndex] LTPtr) ->
                readArray == array && readIndex == itemIndex
          Just (LCopy operand) -> originatesFromSlot next operand array itemIndex
          Just (LBitcast operand _) ->
            originatesFromSlot next operand array itemIndex
          _ -> case pointerOperand definitions owner of
            Just pointer | pointer /= owner ->
              originatesFromSlot next pointer array itemIndex
            _ -> False
      where next = Set.insert ownerName visited
    originatesFromSlot _ _ _ _ = False

-- | Turn a dead, independently owned managed value into the candidate of a
-- later allocation when that allocation post-dominates the candidate and all
-- normal uses occur before it. The runtime instruction still validates
-- uniqueness and exact size, so this analysis chooses a legal ownership
-- transfer rather than assuming physical reuse will succeed.
planFunctionReuse :: OwnershipABI -> BorrowedResultABI -> LFunction -> LFunction
planFunctionReuse _ _ function | lfuncExtern function = function
planFunctionReuse abi borrowedResults function = function
  { lfuncBlocks = map rewriteBlock (lfuncBlocks function) }
  where
    blocks = Map.fromList
      [(lblockName block, block) | block <- lfuncBlocks function]
    definitions = Map.fromList
      [ (name, instruction)
      | block <- lfuncBlocks function
      , (name, instruction) <- lblockInstrs block
      ]
    definitionSites = Map.fromList
      [ (name, (lblockName block, index))
      | block <- lfuncBlocks function
      , (index, (name, _)) <- zip [0..] (lblockInstrs block)
      ]
    aliases = ownershipAliasGraph definitions
    rootOf name = case sort (reachable aliases name) of
      root:_ -> root
      [] -> name
    rootOfOperand operand = rootOf <$> operandVariable operand
    uses = semanticUses rootOf (lfuncBlocks function)

    successors block = case lblockTerm block of
      LBr target -> [target]
      LCondBr _ yes no -> [yes, no]
      LSwitch _ fallback cases -> fallback : map snd cases
      _ -> []
    normalExit block = case lblockTerm block of
      LRet{} -> True
      LRetVoid -> True
      LTailCall{} -> True
      LTailCallVoid{} -> True
      _ -> False
    normalBlocks = closeNormal (Set.fromList
      [lblockName block | block <- lfuncBlocks function, normalExit block])
    closeNormal reachableNames =
      let expanded = Set.union reachableNames (Set.fromList
            [ lblockName block
            | block <- lfuncBlocks function
            , any (`Set.member` reachableNames) (successors block)
            ])
      in if expanded == reachableNames then expanded else closeNormal expanded
    normalSuccessors block = filter (`Set.member` normalBlocks)
      (successors block)
    allNormal = normalBlocks
    initialPostDominators = Map.fromList
      [ (name, if null (normalSuccessors block)
          then Set.singleton name else allNormal)
      | (name, block) <- Map.toList blocks
      , Set.member name normalBlocks
      ]
    postDominators = convergePostDominators initialPostDominators
    convergePostDominators current =
      let next = Map.mapWithKey (updatePostDominators current) current
      in if next == current then current else convergePostDominators next
    updatePostDominators current name existing = case Map.lookup name blocks of
      Nothing -> existing
      Just block -> case normalSuccessors block of
        [] -> Set.singleton name
        first:rest -> Set.insert name (foldl' Set.intersection
          (Map.findWithDefault Set.empty first current)
          [Map.findWithDefault Set.empty successor current | successor <- rest])
    postDominates wanted source = Set.member wanted
      (Map.findWithDefault Set.empty source postDominators)
    entryName = case lfuncBlocks function of
      block:_ -> Just (lblockName block)
      [] -> Nothing
    reachableFromEntry = case entryName of
      Nothing -> Set.empty
      Just entry -> visit Set.empty [entry]
      where
        visit visited [] = visited
        visit visited (name:pending)
          | Set.member name visited = visit visited pending
          | otherwise = case Map.lookup name blocks of
              Nothing -> visit (Set.insert name visited) pending
              Just block -> visit (Set.insert name visited)
                (successors block ++ pending)
    predecessors = Map.fromListWith Set.union
      [ (successor, Set.singleton (lblockName block))
      | block <- lfuncBlocks function
      , successor <- successors block
      , Set.member successor reachableFromEntry
      ]
    initialDominators = Map.fromList
      [ (name, if Just name == entryName
          then Set.singleton name else reachableFromEntry)
      | name <- Set.toList reachableFromEntry
      ]
    dominators = convergeDominators initialDominators
    convergeDominators current =
      let next = Map.mapWithKey (updateDominators current) current
      in if next == current then current else convergeDominators next
    updateDominators current name existing
      | Just name == entryName = Set.singleton name
      | otherwise = case Set.toList (Map.findWithDefault Set.empty name predecessors) of
          [] -> existing
          first:rest -> Set.insert name (foldl' Set.intersection
            (Map.findWithDefault Set.empty first current)
            [Map.findWithDefault Set.empty predecessor current
            | predecessor <- rest])
    dominates wanted target = Set.member wanted
      (Map.findWithDefault Set.empty target dominators)
    canReachNormal start wanted = go Set.empty [start]
      where
        go _ [] = False
        go visited (name:pending)
          | name == wanted = True
          | Set.member name visited = go visited pending
          | otherwise = case Map.lookup name blocks of
              Nothing -> go (Set.insert name visited) pending
              Just block -> go (Set.insert name visited)
                (normalSuccessors block ++ pending)

    allocations =
      [ (name, lblockName block, index, layoutId, fields)
      | block <- lfuncBlocks function
      , (index, (name, instruction)) <- zip [0..] (lblockInstrs block)
      , (layoutId, fields) <- case instruction of
          LAllocInline ident count -> [(ident, count)]
          _ -> []
      ]
    candidates =
      [ (name, rootOf name, blockName, index, ownedFieldCount instruction)
      | (name, instruction) <- Map.toList definitions
      , knownManagedOwnedResult name instruction
      , Just (blockName, index) <- [Map.lookup name definitionSites]
      ]
    knownManagedOwnedResult name instruction = case instruction of
      LAlloc{} -> True
      LAllocInline{} -> True
      LAllocTupleInline{} -> True
      LCall "tlm_array_get_owned_known" _ LTPtr -> True
      LPhi _ LTPtr ->
        isOwnershipPhi definitions instruction
          && borrowedValueBases definitions aliases borrowedResults
              (LVar name LTPtr) == Nothing
      _ -> False
    ownedFieldCount instruction = case instruction of
      LAlloc _ fields -> Just fields
      LAllocInline _ fields -> Just fields
      LAllocTupleInline fields -> Just fields
      _ -> Nothing

    (_, reuseByAllocation) = foldl' selectReuse (Set.empty, Map.empty)
      allocations
    selectReuse state@(used, selected)
        (allocationName, allocationBlock, allocationIndex, _, allocationFields) =
      case firstJust
          [ Just candidateName
          | (candidateName, root, definitionBlock, definitionIndex,
              candidateFields) <-
              reverse candidates
          , Set.notMember root used
          , maybe True (== allocationFields) candidateFields
          , definitionBefore definitionBlock definitionIndex
              allocationBlock allocationIndex
          , postDominates allocationBlock definitionBlock
          , all (useBefore allocationBlock allocationIndex)
              (normalUses root)
          , not (transfersBefore root allocationBlock allocationIndex)
          ] of
        Nothing -> state
        Just candidateName ->
          let root = rootOf candidateName
          in (Set.insert root used,
              Map.insert allocationName candidateName selected)
    definitionBefore definitionBlock definitionIndex allocationBlock allocationIndex
      | definitionBlock == allocationBlock = definitionIndex < allocationIndex
      | otherwise = dominates definitionBlock allocationBlock
    normalUses root =
      [ position
      | position@(blockName, _) <- Map.findWithDefault [] root uses
      , Set.member blockName normalBlocks
      ]
    useBefore allocationBlock allocationIndex (useBlock, useIndex)
      | useBlock == allocationBlock = useIndex < allocationIndex
      | otherwise = canReachNormal useBlock allocationBlock
          && not (canReachNormal allocationBlock useBlock)
    transfersBefore root allocationBlock allocationIndex = or
      [ instructionTransfers root instruction
      | block <- lfuncBlocks function
      , Set.member (lblockName block) normalBlocks
      , (index, (_, instruction)) <- zip [0..] (lblockInstrs block)
      , useBefore allocationBlock allocationIndex (lblockName block, index)
      ]
    instructionTransfers root instruction = case instruction of
      LStore{} -> stores
      LStoreRaw{} -> stores
      LGepStore{} -> stores
      LCall target arguments _ -> or
        [ isOwned && rootOfOperand argument == Just root
        | (argument, isOwned) <- zip arguments
            (Map.findWithDefault [] target abi ++ repeat False)
        ]
      _ -> False
      where
        stores = any ((== Just root) . rootOfOperand)
          (storedPointers definitions instruction)

    rewriteBlock block = block
      { lblockInstrs = map rewriteInstruction (lblockInstrs block) }
    rewriteInstruction named@(name, LAllocInline layoutId fields) =
      case Map.lookup name reuseByAllocation of
        Just candidate ->
          (name, LReuseOrAlloc (LVar candidate LTPtr) layoutId fields)
        Nothing -> named
    rewriteInstruction named = named

-- Typed pointers are known managed values (or null) and can use the fast RC
-- ABI. A word loaded through LLoadOwned is deliberately more permissive for
-- opaque effect payloads, so all aliases of that projection retain checked
-- operations until they return to typed storage.
specializeCheckedOwnership :: CheckedPointerABI -> LFunction -> LFunction
specializeCheckedOwnership checkedABI function = function
  { lfuncBlocks = map rewriteBlock (lfuncBlocks function) }
  where
    definitions = Map.fromList
      [ (name, instruction)
      | block <- lfuncBlocks function
      , (name, instruction) <- lblockInstrs block
      ]
    uncertain = Set.union (checkedPointerNames checkedABI function definitions)
      (Set.unions
      [ Set.fromList (reachable aliases name)
      | (name, instruction) <- Map.toList definitions
      , case instruction of LLoadOwned{} -> True; _ -> False
      ])
    aliases = aliasGraph definitions
    checked operand = case operandVariable operand of
      Just name -> Set.member name uncertain
      Nothing -> False
    rewriteBlock block = block
      { lblockInstrs = map rewriteInstruction (lblockInstrs block) }
    rewriteInstruction (name, LRetain operand)
      | checked operand = (name, LRetainChecked operand)
    rewriteInstruction (name, LRelease operand)
      | checked operand = (name, LReleaseChecked operand)
    rewriteInstruction named = named

materializeFunction :: OwnershipABI -> BorrowedResultABI -> LFunction -> LFunction
materializeFunction _ _ function | lfuncExtern function = function
materializeFunction abi borrowedResults function = function
  { lfuncBlocks = installEdgeCleanups (map lowerBlock (lfuncBlocks function)) }
  where
    definitions = Map.fromList
      [ (name, instruction)
      | block <- lfuncBlocks function
      , (name, instruction) <- lblockInstrs block
      ]
    variableTypes = Map.fromList
      (lfuncParams function ++
        [ (name, instrResultType instruction)
        | block <- lfuncBlocks function
        , (name, instruction) <- lblockInstrs block
        ])
    aliases = ownershipAliasGraph definitions
    classOf name = Set.fromList (reachable aliases name)
    rootOf name = case sort (Set.toList (classOf name)) of
      root:_ -> root
      [] -> name
    rootOfOperand operand = case operandVariable operand of
      Just name -> Just (rootOf name)
      Nothing -> Nothing
    pointerForRoot root = case
        [ name
        | name <- Set.toList (classOf root)
        , Map.lookup name variableTypes == Just LTPtr
        ] of
      name:_ -> Just (LVar name LTPtr)
      [] -> Nothing
    borrowedBases operand = borrowedValueBases definitions aliases
      borrowedResults operand
    borrowedName name = borrowedBases (LVar name
      (Map.findWithDefault LTPtr name variableTypes))
    isOwnedPhi name instruction =
      isOwnershipPhi definitions instruction && borrowedName name == Nothing
    ownedLocalRoots = Set.fromList
      [ rootOf name
      | (name, instruction) <- Map.toList definitions
      , borrowedName name == Nothing
      , verifierOwnsResult definitions instruction
      ]
    ownedParameterNames =
      [ name
      | ((name, parameterType), isOwned) <- zip (lfuncParams function)
          (Map.findWithDefault [] (lfuncName function) abi ++ repeat False)
      , parameterType == LTPtr
      , isOwned
      ]
    returnedRoots = Set.fromList
      [ root
      | block <- lfuncBlocks function
      , LRet operand <- [lblockTerm block]
      , Just root <- [rootOfOperand operand]
      ]
    directUses = semanticUses rootOf (lfuncBlocks function)
    uses = Map.unionsWith (++) [directUses, phiEdgeUses, borrowedLifetimeUses]
    borrowedLifetimeUses = Map.fromListWith (++)
      [ (sourceRoot, positions)
      | (name, instruction) <- Map.toList definitions
      , instrResultType instruction == LTPtr
      , Just sources <- [borrowedName name]
      , sourceRoot <- Set.toList sources
      , let positions = Map.findWithDefault [] (rootOf name) directUses
      , not (null positions)
      ]
    phiEdgeUses = Map.fromListWith (++)
      [ (root, [(predecessor, length (lblockInstrs predecessorBlock))])
      | block <- lfuncBlocks function
      , (name, instruction) <- lblockInstrs block
      , isOwnedPhi name instruction
      , LPhi incoming _ <- [instruction]
      , (operand, predecessor) <- incoming
      , Just root <- [rootOfOperand operand]
      , Just predecessorBlock <- [findBlock predecessor]
      ]
    findBlock blockName = firstJust
      [ if lblockName block == blockName then Just block else Nothing
      | block <- lfuncBlocks function
      ]
    movedStoreSites = Set.fromList
      [ (lblockName block, index, root)
      | block <- lfuncBlocks function
      , (index, (_, instruction)) <- zip [0..] (lblockInstrs block)
      , pointer <- storedPointers definitions instruction
      , Just root <- [rootOfOperand pointer]
      , Set.member root ownedLocalRoots
      , Just (definitionBlock, definitionIndex) <- [definitionSite root]
      , definitionBlock == lblockName block
      , definitionIndex < index
      , singleBlockLastUse root directUses == Just (lblockName block, index)
      ]
    movedStoreRoots = Set.fromList
      [ root | (_, _, root) <- Set.toList movedStoreSites ]
    movedCallArgs = Set.fromList
      [ (lblockName block, index, maximum offsets, root)
      | block <- lfuncBlocks function
      , (index, (_, LCall target arguments _)) <-
          zip [0..] (lblockInstrs block)
      , target `elem`
          [ "tlm_array_replace_take_known"
          , "tlm_array_replace_take_acyclic_known"
          , "tlm_array_replace_take_rebind_known"
          , "tlm_array_replace_take_rebind_acyclic_known"
          ]
      , let ownedArguments = zip3 [0..] arguments
              (Map.findWithDefault [] target abi ++ repeat False)
      , root <- Set.toList ownedLocalRoots
      , let offsets =
              [ offset
              | (offset, argument, True) <- ownedArguments
              , rootOfOperand argument == Just root
              ]
      , not (null offsets)
      , Just (definitionBlock, definitionIndex) <- [definitionSite root]
      , definitionBlock == lblockName block
      , definitionIndex < index
      , singleBlockLastUse root directUses == Just (lblockName block, index)
      ]
    movedCallRoots = Set.fromList
      [ root | (_, _, _, root) <- Set.toList movedCallArgs ]
    reusedRoots = Set.fromList
      [ root
      | block <- lfuncBlocks function
      , (_, LReuseOrAlloc candidate _ _) <- lblockInstrs block
      , Just root <- [rootOfOperand candidate]
      ]
    -- Returns transfer a token only on the path containing that return. Keep
    -- them in release planning so sibling paths still receive their drop.
    transferredRoots = Set.unions
      [movedStoreRoots, movedCallRoots, reusedRoots]
    releasePlans = map releasePlan
      (Set.toList (Set.difference ownedLocalRoots transferredRoots))
    allReleaseSites = Map.fromListWith Set.union
      [ (site, Set.singleton root)
      | (sites, _) <- releasePlans
      , (site, root) <- sites
      ]
    edgeReleaseSites = Map.fromListWith Set.union
      [ (edge, Set.singleton root)
      | (_, edges) <- releasePlans
      , (edge, root) <- edges
      ]
    scheduledRoots = Set.unions
      (Map.elems allReleaseSites ++ Map.elems edgeReleaseSites)
      `Set.union` Set.fromList
        [ root
        | block <- lfuncBlocks function
        , (root, _) <- phiInputsFrom block
        , Set.member root ownedLocalRoots
        ]
    entryBlockName = case lfuncBlocks function of
      block:_ -> Just (lblockName block)
      [] -> Nothing
    entryOwnedRoots = Set.fromList
      [ rootOf name
      | block <- lfuncBlocks function
      , Just (lblockName block) == entryBlockName
      , (name, instruction) <- lblockInstrs block
      , borrowedName name == Nothing
      , verifierOwnsResult definitions instruction
      ]
    entryFallbackRoots = Set.difference
      (Set.difference
        (Set.difference entryOwnedRoots transferredRoots) returnedRoots)
      scheduledRoots

    definitionSite root = firstJust
      [ if rootOf name == root then Just (lblockName block, index) else Nothing
      | block <- lfuncBlocks function
      , (index, (name, instruction)) <- zip [0..] (lblockInstrs block)
      , verifierOwnsResult definitions instruction
      ]

    releasePlan root = case definitionSite root of
      Nothing -> ([], [])
      Just definition@(definitionBlock, _) ->
        let positions = Map.findWithDefault [] root uses
            useBlocks = Set.fromList (map fst positions)
            reachableFromDefinition = Set.fromList
              (reachableBlocks definitionBlock)
            needs blockName = any (canReach blockName) (Set.toList useBlocks)
            active block = Set.member (lblockName block) reachableFromDefinition
              && (lblockName block == definitionBlock || needs (lblockName block))
            edgeSites =
              [ ((lblockName block, successor), root)
              | block <- lfuncBlocks function
              , active block
              , successor <- blockSuccessors block
              , not (needs successor)
              , not (phiTransfersRoot root (lblockName block) successor)
              ]
            terminalSites =
              [ ((lblockName block, releaseIndex block definition positions), root)
              | block <- lfuncBlocks function
              , active block
              , null (blockSuccessors block)
              , isNormalExit (lblockTerm block)
              , not (terminatorTransfersRoot root (lblockTerm block))
              ]
        in (terminalSites, edgeSites)

    releaseIndex block definition positions = case
        [ index
        | (blockName, index) <- positions
        , blockName == lblockName block
        ] of
      [] | fst definition == lblockName block -> snd definition
      [] -> length (lblockInstrs block)
      indices -> maximum indices

    blockSuccessors block = case lblockTerm block of
      LBr target -> [target]
      LCondBr _ yes no -> [yes, no]
      LSwitch _ fallback cases -> fallback : map snd cases
      _ -> []

    reachableBlocks start = go Set.empty [start]
      where
        go visited [] = Set.toList visited
        go visited (blockName:pending)
          | Set.member blockName visited = go visited pending
          | otherwise = go (Set.insert blockName visited)
              (maybe [] blockSuccessors (findBlock blockName) ++ pending)
    canReach start target = target `elem` reachableBlocks start

    phiTransfersRoot root predecessor successor = or
      [ rootOfOperand operand == Just root
      | block <- maybeToList (findBlock successor)
      , (name, instruction) <- lblockInstrs block
      , isOwnedPhi name instruction
      , LPhi incoming _ <- [instruction]
      , (operand, sourceBlock) <- incoming
      , sourceBlock == predecessor
      ]

    terminatorTransfersRoot root terminator = case terminator of
      LRet operand -> rootOfOperand operand == Just root
      LTailCall _ arguments _ -> any ((== Just root) . rootOfOperand) arguments
      LTailCallVoid _ arguments -> any ((== Just root) . rootOfOperand) arguments
      _ -> False
    isNormalExit terminator = case terminator of
      LRet{} -> True
      LRetVoid -> True
      LTailCall{} -> True
      LTailCallVoid{} -> True
      _ -> False

    lowerBlock block =
      let loweredInstructions = concat
            [ beforeInstruction block index instruction
              ++ [(name, instruction)]
              ++ afterInstruction block index name instruction
            | (index, (name, instruction)) <- zip [0..] (lblockInstrs block)
            ]
          terminalInstructions = beforeTerminator block
      in case lblockTerm block of
        LTailCall target arguments resultType
          | shouldDemoteTail target arguments ->
              let retained = [item | item@(_, instruction) <- terminalInstructions
                    , isRetain instruction]
                  cleanup = [item | item@(_, instruction) <- terminalInstructions
                    , not (isRetain instruction)]
                  resultName = "_own_tail_result_" ++ sanitize (lblockName block)
              in block
                { lblockInstrs = loweredInstructions ++ retained
                    ++ [(resultName, LCall target arguments resultType)] ++ cleanup
                , lblockTerm = if resultType == LTVoid
                    then LRetVoid else LRet (LVar resultName resultType)
                }
        LTailCallVoid target arguments
          | shouldDemoteTail target arguments ->
              let retained = [item | item@(_, instruction) <- terminalInstructions
                    , isRetain instruction]
                  cleanup = [item | item@(_, instruction) <- terminalInstructions
                    , not (isRetain instruction)]
                  resultName = "_own_tail_result_" ++ sanitize (lblockName block)
              in block
                { lblockInstrs = loweredInstructions ++ retained
                    ++ [(resultName, LCall target arguments LTVoid)] ++ cleanup
                , lblockTerm = LRetVoid
                }
        _ -> block { lblockInstrs = loweredInstructions ++ terminalInstructions }

    shouldDemoteTail target arguments = or
      [ not isOwned && (ownedDirectly argument || borrowsOwnedSource argument)
      | (argument, isOwned) <- zip arguments
          (Map.findWithDefault [] target abi ++ repeat False)
      ]
    ownedDirectly argument =
      maybe False (`Set.member` ownedRoots) (rootOfOperand argument)
    borrowsOwnedSource argument = case borrowedBases argument of
      Nothing -> False
      Just sources -> not $ Set.null (Set.intersection sources ownedRoots)
    ownedRoots = Set.union ownedLocalRoots
      (Set.fromList (map rootOf ownedParameterNames))

    beforeInstruction block index instruction =
      let prefix = "_own_" ++ sanitize (lblockName block) ++ "_"
            ++ show index ++ "_"
          edgeRetains =
            [ (prefix ++ "edge_" ++ show offset, LRetain pointer)
            | (offset, pointer) <- zip [0 :: Int ..]
                (storedPointers definitions instruction)
            , maybe True
                (\root -> Set.notMember
                  (lblockName block, index, root) movedStoreSites)
                (rootOfOperand pointer)
            ]
          argumentRetains = case instruction of
            LCall target arguments _ ->
              [ (prefix ++ "arg_" ++ show offset, LRetain pointer)
              | (offset, (argument, isOwned)) <- zip [0 :: Int ..]
                  (zip arguments
                    (Map.findWithDefault [] target abi ++ repeat False))
              , isOwned
              , maybe True
                  (\root -> Set.notMember
                    (lblockName block, index, offset, root) movedCallArgs)
                  (rootOfOperand argument)
              , Just pointer <- [pointerOperand definitions argument]
              ]
            _ -> []
      in edgeRetains ++ argumentRetains

    afterInstruction block index name instruction = releases
      where
        releases =
          [ ("_own_release_" ++ sanitize (lblockName block) ++ "_"
          ++ show index ++ "_" ++ show offset, LRelease pointer)
          | (offset, root) <- zip [0 :: Int ..]
              (Set.toList (Map.findWithDefault Set.empty
                (lblockName block, index) allReleaseSites))
          , Just pointer <- [pointerForRoot root]
          ]

    beforeTerminator block = phiEdgeRetains
      ++ returnRetain ++ tailRetains ++ terminalPlannedReleases
      ++ parameterReleases
      ++ localFallbackReleases ++ tailLocalReleases
      where
        term = lblockTerm block
        phiEdgeRetains =
          [ ("_own_phi_edge_" ++ sanitize (lblockName block)
              ++ "_" ++ show index, LRetain pointer)
          | (index, (root, pointer)) <- zip [0 :: Int ..] (phiInputsFrom block)
          , Set.notMember root ownedLocalRoots
          ]
        terminalPlannedReleases =
          [ ("_own_terminal_release_" ++ sanitize (lblockName block)
              ++ "_" ++ show index, LRelease pointer)
          | (index, root) <- zip [0 :: Int ..]
              (Set.toList (Map.findWithDefault Set.empty
                (lblockName block, length (lblockInstrs block)) allReleaseSites))
          , Just pointer <- [pointerForRoot root]
          ]
        returnedPointer = case term of
          LRet operand -> pointerOperand definitions operand
          _ -> Nothing
        returnedBorrowBases = returnedPointer >>= borrowedBases
        functionReturnsBorrowed = Map.member (lfuncName function) borrowedResults
        needsOwnedReturn = not functionReturnsBorrowed
          && maybe False (not . Set.null) returnedBorrowBases
        returnRetain =
          [ ("_own_return_retain_" ++ sanitize (lblockName block),
              LRetain pointer)
          | needsOwnedReturn
          , Just pointer <- [returnedPointer]
          ]
        parameterReleases = case term of
          LRet{} -> releases
          LRetVoid -> releases
          LTailCall{} -> releases
          LTailCallVoid{} -> releases
          _ -> []
        releases =
          [ ("_own_parameter_release_" ++ sanitize (lblockName block)
              ++ "_" ++ show index, LRelease (LVar name LTPtr))
          | (index, name) <- zip [0 :: Int ..] ownedParameterNames
          ]
        localFallbackReleases = case term of
          LRet{} -> localReleases
          LRetVoid -> localReleases
          LTailCall{} -> localReleases
          LTailCallVoid{} -> localReleases
          _ -> []
        localReleases =
          [ ("_own_entry_release_" ++ sanitize (lblockName block)
              ++ "_" ++ show index, LRelease pointer)
          | (index, root) <- zip [0 :: Int ..]
              (Set.toList entryFallbackRoots)
          , Just pointer <- [pointerForRoot root]
          ]
        tailRetains = case term of
          LTailCall target arguments _ -> retainTail target arguments
          LTailCallVoid target arguments -> retainTail target arguments
          _ -> []
        tailLocalReleases = case term of
          LTailCall _ arguments _ -> releaseTailLocals arguments
          LTailCallVoid _ arguments -> releaseTailLocals arguments
          _ -> []
        releaseTailLocals arguments =
          [ ("_own_tail_release_" ++ sanitize (lblockName block)
              ++ "_" ++ show index, LRelease pointer)
          | (index, root) <- zip [0 :: Int ..] (nub
              [ localRoot
              | argument <- arguments
              , Just argumentRoot <- [rootOfOperand argument]
              , localRoot <- Set.toList ownedLocalRoots
              , argumentRoot == localRoot
              , Set.notMember localRoot entryFallbackRoots
              ])
          , Just pointer <- [pointerForRoot root]
          ]
        retainTail target arguments =
          [ ("_own_tail_argument_" ++ sanitize (lblockName block)
              ++ "_" ++ show index, LRetain pointer)
          | (index, (argument, isOwned)) <- zip [0 :: Int ..]
              (zip arguments (Map.findWithDefault [] target abi ++ repeat False))
          , isOwned
          , Just pointer <- [pointerOperand definitions argument]
              ]

    phiInputsFrom predecessor = nub
      [ (root, pointer)
      | successor <- lfuncBlocks function
      , (name, instruction) <- lblockInstrs successor
      , isOwnedPhi name instruction
      , LPhi incoming _ <- [instruction]
      , (operand, sourceBlock) <- incoming
      , sourceBlock == lblockName predecessor
      , Just pointer <- [pointerOperand definitions operand]
      , Just root <- [rootOfOperand pointer]
      ]

    installEdgeCleanups loweredBlocks = rewrittenBlocks ++ cleanupBlocks
      where
        cleanupEntries =
          [ ((predecessor, successor), cleanupName predecessor successor,
              Set.toList roots)
          | ((predecessor, successor), roots) <- Map.toList edgeReleaseSites
          , not (Set.null roots)
          ]
        cleanupNames = Map.fromList
          [ (edge, name) | (edge, name, _) <- cleanupEntries ]
        cleanupName predecessor successor = "_own_edge_"
          ++ sanitize predecessor ++ "_to_" ++ sanitize successor
        rewrittenBlocks = map rewriteBlock loweredBlocks
        rewriteBlock block = block
          { lblockInstrs = map (rewritePhi block) (lblockInstrs block)
          , lblockTerm = rewriteTerm (lblockName block) (lblockTerm block)
          }
        rewritePhi block (name, LPhi incoming resultType) =
          (name, LPhi
            [ (operand, Map.findWithDefault predecessor
                (predecessor, lblockName block) cleanupNames)
            | (operand, predecessor) <- incoming
            ] resultType)
        rewritePhi _ named = named
        rewriteTerm predecessor terminator = case terminator of
          LBr target -> LBr (targetFor predecessor target)
          LCondBr condition yes no -> LCondBr condition
            (targetFor predecessor yes) (targetFor predecessor no)
          LSwitch value fallback cases -> LSwitch value
            (targetFor predecessor fallback)
            [ (literal, targetFor predecessor target)
            | (literal, target) <- cases
            ]
          other -> other
        targetFor predecessor successor = Map.findWithDefault successor
          (predecessor, successor) cleanupNames
        cleanupBlocks =
          [ LBlock name
              [ (name ++ "_release_" ++ show index, LRelease pointer)
              | (index, root) <- zip [0 :: Int ..] roots
              , Just pointer <- [pointerForRoot root]
              ]
              (LBr successor)
          | ((_, successor), name, roots) <- cleanupEntries
          ]

verifyMaterializedOwnership :: OwnershipABI -> LFunction -> [LIROwnershipProblem]
verifyMaterializedOwnership abi function =
  verifyMaterializedOwnershipWithResults runtimeABI
    (analyzeBorrowedResults [function]) function
  where
    runtimeABI = Map.insert "tlm_array_replace_take_rebind_acyclic_known"
      [False, False, True, False] $
      Map.insert "tlm_array_replace_take_rebind_known"
        [False, False, True, False] $
      Map.insert "tlm_array_replace_take_acyclic_known"
        [False, False, True] $ Map.insert "tlm_array_replace_take_known"
        [False, False, True] abi

verifyMaterializedOwnershipWithResults
  :: OwnershipABI
  -> BorrowedResultABI
  -> LFunction
  -> [LIROwnershipProblem]
verifyMaterializedOwnershipWithResults _ _ function
  | lfuncExtern function = []
verifyMaterializedOwnershipWithResults abi borrowedResults function =
  legacyFreeProblems ++ storeProblems
  ++ tokenProblems
  where
    legacyFreeProblems =
      [ problem "legacy free instruction"
          "Managed native code must release through the bounded ownership runtime."
      | block <- lfuncBlocks function
      , (_, LFree{}) <- lblockInstrs block
      ]
    definitions = Map.fromList
      [ (name, instruction)
      | block <- lfuncBlocks function
      , (name, instruction) <- lblockInstrs block
      ]
    aliases = ownershipAliasGraph definitions
    independentlyOwned pointer =
      borrowedValueBases definitions aliases borrowedResults pointer == Nothing
    storeProblems = concatMap checkBlock (lfuncBlocks function)
    checkBlock block = concat
      [ case storedPointers definitions instruction of
          [] -> []
          pointers
            | retainedBefore pointers previous
                || all independentlyOwned pointers -> []
            | otherwise -> [problem "missing owning-edge retain"
                ("Block '" ++ lblockName block ++ "' stores a managed pointer "
                  ++ "without a materialized retain.")]
      | (previous, (_, instruction)) <- withPrevious (lblockInstrs block)
      ]
    retainedBefore pointers previous = all
      (\pointer -> any (retains pointer . snd) previous) pointers
    retains pointer (LRetain retained) = retained == pointer
    retains pointer (LRetainChecked retained) = retained == pointer
    retains _ _ = False
    problem summary detail = LIROwnershipProblem
      (lfuncName function) summary detail

    tokenProblems = verifyOwnershipTokens abi borrowedResults function

-- | Independently interpret ownership operations over the complete CFG. The
-- insertion pass and this verifier intentionally share no liveness decisions:
-- joins must carry the same token count, every normal exit consumes all local
-- ownership, and no path may observe an already-consumed token.
verifyOwnershipTokens
  :: OwnershipABI
  -> BorrowedResultABI
  -> LFunction
  -> [LIROwnershipProblem]
verifyOwnershipTokens abi borrowedResults function =
  concatMap verifyRoot (Set.toList roots)
  where
    blocks = Map.fromList [(lblockName block, block) | block <- lfuncBlocks function]
    entryName = case lfuncBlocks function of
      block:_ -> Just (lblockName block)
      [] -> Nothing
    definitions = Map.fromList
      [ (name, instruction)
      | block <- lfuncBlocks function
      , (name, instruction) <- lblockInstrs block
      ]
    aliases = ownershipAliasGraph definitions
    classOf name = Set.fromList (reachable aliases name)
    rootOf name = case sort (Set.toList (classOf name)) of
      root:_ -> root
      [] -> name
    rootOfOperand operand = rootOf <$> operandVariable operand
    borrowedName name = borrowedValueBases definitions aliases
      borrowedResults (LVar name LTPtr)
    isOwnedPhi name instruction =
      isOwnershipPhi definitions instruction && borrowedName name == Nothing
    localRoots = Set.fromList
      [ rootOf name
      | (name, instruction) <- Map.toList definitions
      , borrowedName name == Nothing
      , verifierOwnsResult definitions instruction
      ]
    ownedParameterRoots = Set.fromList
      [ rootOf name
      | ((name, parameterType), isOwned) <- zip (lfuncParams function)
          (Map.findWithDefault [] (lfuncName function) abi ++ repeat False)
      , parameterType == LTPtr
      , isOwned
      ]
    borrowedParameterRoots = Set.fromList
      [ rootOf name
      | ((name, parameterType), isOwned) <- zip (lfuncParams function)
          (Map.findWithDefault [] (lfuncName function) abi ++ repeat False)
      , parameterType == LTPtr
      , not isOwned
      ]
    borrowedLocalRoots = Set.fromList
      [ rootOf name
      | (name, instruction) <- Map.toList definitions
      , instrResultType instruction == LTPtr
      , maybe False (const True) (borrowedName name)
      ]
    borrowedRoots = Set.union borrowedParameterRoots borrowedLocalRoots
    retainedRoots = Set.fromList
      [ root
      | block <- lfuncBlocks function
      , (_, instruction) <- lblockInstrs block
      , operand <- case instruction of
          LRetain value -> [value]
          LRetainChecked value -> [value]
          _ -> []
      , Just root <- [rootOfOperand operand]
      ]
    roots = Set.unions [localRoots, ownedParameterRoots, retainedRoots]

    verifyRoot root = case entryName of
      Nothing -> []
      Just entry -> walk root Map.empty [(entry, initialCount root)] []

    initialCount root = length
      [ ()
      | ((name, parameterType), isOwned) <- zip (lfuncParams function)
          (Map.findWithDefault [] (lfuncName function) abi ++ repeat False)
      , parameterType == LTPtr
      , isOwned
      , rootOf name == root
      ]

    walk _ _ [] problems = reverse problems
    walk root incoming ((blockName, count):pending) problems =
      case Map.lookup blockName incoming of
        Just expected
          | expected == count -> walk root incoming pending problems
          | otherwise -> walk root incoming pending
              (tokenProblem root "ownership mismatch at control-flow join"
                ("Block '" ++ blockName ++ "' receives " ++ show expected
                  ++ " and " ++ show count ++ " live tokens.") : problems)
        Nothing -> case Map.lookup blockName blocks of
          Nothing -> walk root (Map.insert blockName count incoming) pending
            (tokenProblem root "unknown ownership successor"
              ("Control flow references missing block '" ++ blockName ++ "'.")
              : problems)
          Just block ->
            let (outcome, blockProblems) = transferBlock root count block
                nextIncoming = Map.insert blockName count incoming
                (next, edgeProblems) = case outcome of
                  Nothing -> (pending, [])
                  Just finalCount ->
                    let adjusted = map (edgeTransfer root block finalCount)
                          (successors block)
                    in ([(successor, nextCount)
                        | (successor, nextCount, _) <- adjusted] ++ pending,
                        concat [issues | (_, _, issues) <- adjusted])
            in walk root nextIncoming next
                (reverse (blockProblems ++ edgeProblems) ++ problems)

    edgeTransfer root block count successor =
      let transferred = length
            [ ()
            | successorBlock <- maybeToList (Map.lookup successor blocks)
            , (name, instruction) <- lblockInstrs successorBlock
            , isOwnedPhi name instruction
            , LPhi incoming _ <- [instruction]
            , (operand, predecessor) <- incoming
            , predecessor == lblockName block
            , matches root operand
            ]
          issues =
            [ tokenProblem root "phi edge transfers unavailable ownership"
                ("Edge '" ++ lblockName block ++ "' -> '" ++ successor
                  ++ "' transfers " ++ show transferred ++ " token(s), but "
                  ++ show count ++ " remain.")
            | transferred > count
            ]
      in (successor, max 0 (count - transferred), issues)

    transferBlock root initial block =
      let (count, instructionProblems) = foldl'
            (transferInstruction root block) (initial, [])
            (lblockInstrs block)
          (result, terminatorProblems) = transferTerminator root block count
      in (result, instructionProblems ++ terminatorProblems)

    transferInstruction root block (count, problems) (name, instruction) =
      let (afterUse, useProblems) = checkInstructionUse root block count instruction
          acquired = if rootOf name == root
                && Set.member root localRoots
                && acquiresOwnedResult definitions instruction
            then afterUse + 1 else afterUse
      in (acquired, problems ++ useProblems)

    checkInstructionUse root block count instruction = case instruction of
      LRetain operand
        | matches root operand -> if count > 0
              || Set.member root borrowedRoots
            then (count + 1, [])
            else (count, [useAfterConsume root block "retain"])
      LRetainChecked operand
        | matches root operand -> if count > 0
              || Set.member root borrowedRoots
            then (count + 1, [])
            else (count, [useAfterConsume root block "checked retain"])
      LRelease operand
        | matches root operand -> if count > 0
            then (count - 1, [])
            else (count, [tokenProblem root "double ownership consumption"
              ("Block '" ++ lblockName block
                ++ "' releases a token that is no longer live.")])
      LReleaseChecked operand
        | matches root operand -> if count > 0
            then (count - 1, [])
            else (count, [tokenProblem root "double ownership consumption"
              ("Block '" ++ lblockName block
                ++ "' releases a checked token that is no longer live.")])
      instructionValue
        | isAliasInstruction instructionValue -> (count, [])
        | otherwise ->
            let usesRoot = any (matches root) (instructionOperands instructionValue)
                transferred = transferCount root instructionValue
                useProblems =
                  [useAfterConsume root block "instruction"
                  | usesRoot && count <= 0
                  , Set.notMember root borrowedRoots]
                transferProblems =
                  [tokenProblem root "ownership transfer without a token"
                    ("Block '" ++ lblockName block ++ "' transfers "
                      ++ show transferred ++ " token(s) while only "
                      ++ show count ++ " are live.")
                  | transferred > count]
            in (max 0 (count - transferred), useProblems ++ transferProblems)

    transferCount root instruction = case instruction of
      LReuseOrAlloc candidate _ _
        | matches root candidate -> 1
      LStore{} -> stored
      LStoreRaw{} -> stored
      LGepStore{} -> stored
      LCall target arguments _ -> length
        [ ()
        | (argument, isOwned) <- zip arguments
            (Map.findWithDefault [] target abi ++ repeat False)
        , isOwned
        , matches root argument
        ]
      _ -> 0
      where
        stored = length
          [ ()
          | pointer <- storedPointers definitions instruction
          , matches root pointer
          ]

    transferTerminator root block count = case lblockTerm block of
      LRet operand
        | matches root operand -> consumeExit "return" 1
        | otherwise -> finishExit
      LRetVoid -> finishExit
      LTailCall target arguments _ -> tailExit target arguments
      LTailCallVoid target arguments -> tailExit target arguments
      LUnreachable -> (Nothing, [])
      terminator ->
        let useProblems =
              [useAfterConsume root block "terminator"
              | any (matches root) (terminatorOperands terminator) && count <= 0
              , Set.notMember root borrowedRoots]
        in (Just count, useProblems)
      where
        finishExit
          | count == 0 = (Nothing, [])
          | otherwise = (Nothing,
              [tokenProblem root "owned value leaks on a normal exit"
                ("Block '" ++ lblockName block ++ "' returns with "
                  ++ show count ++ " live token(s).")])
        consumeExit label amount
          | amount > count = (Nothing,
              [tokenProblem root (label ++ " consumes unavailable ownership")
                ("Block '" ++ lblockName block ++ "' needs " ++ show amount
                  ++ " token(s), but " ++ show count ++ " remain.")])
          | count - amount == 0 = (Nothing, [])
          | otherwise = (Nothing,
              [tokenProblem root "owned value leaks on a normal exit"
                ("Block '" ++ lblockName block ++ "' transfers " ++ show amount
                  ++ " token(s) and leaves " ++ show (count - amount) ++ ".")])
        tailExit target arguments
          | any (matches root) arguments && count <= 0
              && Set.notMember root borrowedRoots =
              (Nothing, [useAfterConsume root block "tail call"])
          | otherwise = consumeExit "tail call"
              (ownedArguments target arguments)
        ownedArguments target arguments = length
          [ ()
          | (argument, isOwned) <- zip arguments
              (Map.findWithDefault [] target abi ++ repeat False)
          , isOwned
          , matches root argument
          ]

    matches root operand = rootOfOperand operand == Just root
    successors block = case lblockTerm block of
      LBr target -> [target]
      LCondBr _ yes no -> [yes, no]
      LSwitch _ fallback cases -> fallback : map snd cases
      _ -> []
    useAfterConsume root block context = tokenProblem root
      "use after ownership consumption"
      ("Block '" ++ lblockName block ++ "' uses the value in a "
        ++ context ++ " after its final token was consumed.")
    tokenProblem root summary detail = LIROwnershipProblem
      (lfuncName function) summary ("root '" ++ root ++ "': " ++ detail)

-- Resolve a borrowed pointer to the independently owned values that keep it
-- alive. Nothing means the operand itself owns an independent token; Just an
-- empty set means null or immortal storage.
borrowedValueBases
  :: Map Name LInstr
  -> Map Name (Set Name)
  -> BorrowedResultABI
  -> LOperand
  -> Maybe (Set Name)
borrowedValueBases definitions aliases summaries = top Set.empty
  where
    rootOf name = case sort (reachable aliases name) of
      root:_ -> root
      [] -> name
    top _ LLitNull = Just Set.empty
    top _ LLitString{} = Just Set.empty
    top _ LLitCString{} = Just Set.empty
    top visited (LVar name _)
      | Set.member name visited = Nothing
      | otherwise = case Map.lookup name definitions of
          Nothing -> Just (Set.singleton (rootOf name))
          Just instruction -> instructionTop (Set.insert name visited) instruction
    top _ _ = Nothing
    source visited operand = case top visited operand of
      Just roots -> Just roots
      Nothing -> case pointerOperand definitions operand >>= operandVariable of
        Just name -> Just (Set.singleton (rootOf name))
        Nothing -> Nothing
    instructionTop visited instruction = case instruction of
      LCopy operand -> top visited operand
      LBitcast operand _ -> top visited operand
      LIntToPtr operand -> projectionOrigin visited operand
      LPhi incoming _ -> Set.unions <$> mapM (top visited . fst) incoming
      LCall target arguments LTPtr -> do
        dependencies <- Map.lookup target summaries
        Set.unions <$> mapM
          (\index -> maybe Nothing (source visited) (atMay arguments index))
          (Set.toList dependencies)
      _ -> Nothing
    projectionOrigin visited (LVar sourceName _)
      | Set.member sourceName visited = Nothing
      | otherwise = case Map.lookup sourceName definitions of
          Just (LLoad object _ _) -> source (Set.insert sourceName visited) object
          Just (LCopy operand) -> projectionOrigin
            (Set.insert sourceName visited) operand
          Just (LBitcast operand _) -> projectionOrigin
            (Set.insert sourceName visited) operand
          -- 'top' must see the source once before marking it visited.  Adding
          -- it here makes every direct word parameter appear cyclic and turns
          -- a transported borrow into an invented owned token.
          _ -> top visited (LVar sourceName LTInt64)
    projectionOrigin visited operand = top visited operand

acquiresOwnedResult :: Map Name LInstr -> LInstr -> Bool
acquiresOwnedResult definitions instruction = case instruction of
  LAlloc{} -> True
  LAllocInline{} -> True
  LReuseOrAlloc{} -> True
  LAllocTupleInline{} -> True
  LLoadOwned{} -> True
  LCall _ _ LTPtr -> True
  LCallPtr _ _ LTPtr -> True
  LPhi{} | isOwnershipPhi definitions instruction -> True
  LIntToPtr operand -> intToPtrAcquiresOwnership definitions operand
  _ -> False

verifierOwnsResult :: Map Name LInstr -> LInstr -> Bool
verifierOwnsResult definitions instruction =
  ownsResult definitions instruction || isOwnershipPhi definitions instruction

isOwnershipPhi :: Map Name LInstr -> LInstr -> Bool
isOwnershipPhi definitions instruction = case instruction of
  LPhi incoming LTPtr -> not (null incoming)
  LPhi incoming _ -> any
    (maybe False (const True) . pointerOperand definitions . fst) incoming
  _ -> False

-- Pointer phis are ownership transfers, not aliases for linear accounting:
-- each incoming edge consumes its selected source token and the phi produces
-- one destination token (including the logical null alternative).
ownershipAliasGraph :: Map Name LInstr -> Map Name (Set Name)
ownershipAliasGraph definitions = foldl' addInstruction Map.empty
  (Map.toList definitions)
  where
    addInstruction graph (name, instruction) = foldl' (connect name) graph
      (if isOwnershipPhi definitions instruction
        then [] else aliasOperands instruction)
    connect left graph operand = case operandVariable operand of
      Nothing -> graph
      Just right -> Map.insertWith Set.union left (Set.singleton right)
        (Map.insertWith Set.union right (Set.singleton left) graph)

type UseMap = Map Name [(Name, Int)]

semanticUses :: (Name -> Name) -> [LBlock] -> UseMap
semanticUses rootOf = foldl' collectBlock Map.empty
  where
    collectBlock uses block =
      let instructionUses = foldl' (collectInstruction block) uses
            (zip [0..] (lblockInstrs block))
          termIndex = length (lblockInstrs block)
      in foldl' (insertUse block termIndex) instructionUses
          (terminatorOperands (lblockTerm block))
    collectInstruction block uses (index, (_, instruction))
      | isAliasInstruction instruction || isOwnershipInstruction instruction = uses
      | otherwise = foldl' (insertUse block index) uses
          (instructionOperands instruction)
    insertUse block index uses operand = case operandVariable operand of
      Nothing -> uses
      Just name -> Map.insertWith (++) (rootOf name)
        [(lblockName block, index)] uses

terminatorOperands :: LTerminator -> [LOperand]
terminatorOperands terminator = case terminator of
  LRet value -> [value]
  LRetVoid -> []
  LBr _ -> []
  LCondBr condition _ _ -> [condition]
  LSwitch value _ _ -> [value]
  LTailCall _ arguments _ -> arguments
  LTailCallVoid _ arguments -> arguments
  LUnreachable -> []

singleBlockLastUse :: Name -> UseMap -> Maybe (Name, Int)
singleBlockLastUse root uses = case Map.lookup root uses of
  Nothing -> Nothing
  Just positions -> case nub (map fst positions) of
    [blockName] -> Just (blockName, maximum (map snd positions))
    _ -> Nothing

ownsResult :: Map Name LInstr -> LInstr -> Bool
ownsResult definitions instruction = case instruction of
  LAlloc{} -> True
  LAllocInline{} -> True
  LReuseOrAlloc{} -> True
  LAllocTupleInline{} -> True
  LLoadOwned{} -> True
  LCall _ _ LTPtr -> True
  LCallPtr _ _ LTPtr -> True
  LIntToPtr operand -> case operand of
    LVar source _ -> case Map.lookup source definitions of
      Just LLoad{} -> True
      Just LLoadOwned{} -> False
      Just (LLoadRaw _ LTPtr) -> True
      Just (LGepLoad _ _ LTPtr) -> True
      _ -> intToPtrAcquiresOwnership definitions operand
    _ -> intToPtrAcquiresOwnership definitions operand
  _ -> False

-- Generic closure calls use a machine-word result ABI.  When that word is
-- subsequently interpreted as a pointer, trace copies and word phis back to
-- their origins.  A join acquires a logical token only when every arm is a
-- known owned result or an immortal/null pointer representation; an unknown
-- arm may be a borrow and must not be upgraded implicitly.
intToPtrAcquiresOwnership :: Map Name LInstr -> LOperand -> Bool
intToPtrAcquiresOwnership definitions operand =
  classify Set.empty operand == Just True
  where
    classify _ (LLitInt 0 _) = Just False
    classify visited (LVar name _)
      | Set.member name visited = Nothing
      | otherwise = case Map.lookup name definitions of
          Just LCall{} -> Just True
          Just LCallPtr{} -> Just True
          Just (LCopy source) -> classify next source
          Just (LBitcast source _) -> classify next source
          Just (LPhi incoming _) -> classifyJoin next (map fst incoming)
          Just (LPtrToInt LLitNull _) -> Just False
          Just (LPtrToInt LLitString{} _) -> Just False
          Just (LPtrToInt LLitCString{} _) -> Just False
          _ -> Nothing
      where next = Set.insert name visited
    classify _ _ = Nothing

    classifyJoin _ [] = Nothing
    classifyJoin visited incoming = do
      origins <- mapM (classify visited) incoming
      pure (or origins)

aliasGraph :: Map Name LInstr -> Map Name (Set Name)
aliasGraph definitions = foldl' addInstruction Map.empty
  (Map.toList definitions)
  where
    addInstruction graph (name, instruction) = foldl' (connect name) graph
      (aliasOperands instruction)
    connect left graph operand = case operandVariable operand of
      Nothing -> graph
      Just right -> Map.insertWith Set.union left (Set.singleton right)
        (Map.insertWith Set.union right (Set.singleton left) graph)

reachable :: Map Name (Set Name) -> Name -> [Name]
reachable graph start = go Set.empty [start]
  where
    go visited [] = Set.toList visited
    go visited (name:rest)
      | Set.member name visited = go visited rest
      | otherwise = go (Set.insert name visited)
          (Set.toList (Map.findWithDefault Set.empty name graph) ++ rest)

aliasOperands :: LInstr -> [LOperand]
aliasOperands instruction = case instruction of
  LCopy operand -> [operand]
  LBitcast operand _ -> [operand]
  LIntToPtr operand -> [operand]
  LPtrToInt operand _ -> [operand]
  LPhi pairs _ -> map fst pairs
  _ -> []

isAliasInstruction :: LInstr -> Bool
isAliasInstruction = not . null . aliasOperands

isOwnershipInstruction :: LInstr -> Bool
isOwnershipInstruction instruction = case instruction of
  LRetain{} -> True
  LRelease{} -> True
  LRetainChecked{} -> True
  LReleaseChecked{} -> True
  LPromoteShared{} -> True
  _ -> False

isRetain :: LInstr -> Bool
isRetain instruction = case instruction of
  LRetain{} -> True
  LRetainChecked{} -> True
  _ -> False

storedPointers :: Map Name LInstr -> LInstr -> [LOperand]
storedPointers definitions instruction = case instruction of
  LStore value _ _ -> maybeToList (pointerOperand definitions value)
  LStoreRaw value _ _ -> maybeToList (pointerOperand definitions value)
  LGepStore value _ _ _ -> maybeToList (pointerOperand definitions value)
  _ -> []

pointerOperand :: Map Name LInstr -> LOperand -> Maybe LOperand
pointerOperand definitions = go Set.empty
  where
    go _ LLitNull = Nothing
    go _ LLitString{} = Nothing
    go _ LLitCString{} = Nothing
    go _ LFuncRef{} = Nothing
    go visited operand@(LVar name LTPtr)
      | Set.member name visited = Just operand
      | otherwise = case Map.lookup name definitions of
          Just (LCopy source) -> go next source
          Just (LBitcast source LTPtr) -> go next source
          Just (LIntToPtr source) -> fromWord next source `orElse` Just operand
          _ -> Just operand
      where next = Set.insert name visited
    go visited (LVar name _)
      | Set.member name visited = Nothing
      | otherwise = fromWord visited (LVar name LTInt64)
    go _ _ = Nothing
    fromWord visited (LVar name _)
      | Set.member name visited = Nothing
      | otherwise = case Map.lookup name definitions of
          Just (LPtrToInt source _) -> go (Set.insert name visited) source
          Just (LCopy source) -> fromWord (Set.insert name visited) source
          Just (LBitcast source _) -> fromWord (Set.insert name visited) source
          Just (LPhi incoming _) -> firstJust
            [ fromWord (Set.insert name visited) source
            | (source, _) <- incoming
            ]
          _ -> Nothing
    fromWord _ _ = Nothing

instructionOperands :: LInstr -> [LOperand]
instructionOperands instruction = case instruction of
  LAdd a b -> [a,b]; LSub a b -> [a,b]; LMul a b -> [a,b]
  LDiv a b -> [a,b]; LRem a b -> [a,b]; LUDiv a b -> [a,b]; LURem a b -> [a,b]
  LNeg a -> [a]; LFAdd a b -> [a,b]; LFSub a b -> [a,b]; LFMul a b -> [a,b]
  LFDiv a b -> [a,b]; LFNeg a -> [a]
  LICmpEq a b -> [a,b]; LICmpNe a b -> [a,b]; LICmpLt a b -> [a,b]
  LICmpLe a b -> [a,b]; LICmpGt a b -> [a,b]; LICmpGe a b -> [a,b]
  LICmpULt a b -> [a,b]; LICmpULe a b -> [a,b]; LICmpUGt a b -> [a,b]
  LICmpUGe a b -> [a,b]
  LFCmpEq a b -> [a,b]; LFCmpNe a b -> [a,b]; LFCmpLt a b -> [a,b]
  LFCmpLe a b -> [a,b]; LFCmpGt a b -> [a,b]; LFCmpGe a b -> [a,b]
  LAnd a b -> [a,b]; LOr a b -> [a,b]; LXor a b -> [a,b]; LShl a b -> [a,b]
  LAShr a b -> [a,b]; LLShr a b -> [a,b]
  LStore value object _ -> [value, object]
  LReplaceField value object _ -> [value, object]
  LLoadOwned object _ -> [object]
  LLoadUnmanaged object _ _ -> [object]
  LLoad object _ _ -> [object]
  LGetTag object -> [object]
  LTagEquals _ object -> [object]
  LLayoutEquals _ object -> [object]
  LFree object -> [object]
  LRetain object -> [object]
  LRelease object -> [object]
  LRetainChecked object -> [object]
  LReleaseChecked object -> [object]
  LPromoteShared object -> [object]
  LStoreRaw value pointer _ -> [value, pointer]
  LLoadRaw pointer _ -> [pointer]
  LGepLoad pointer index _ -> [pointer, index]
  LGepStore value pointer index _ -> [value, pointer, index]
  LIsNull object -> [object]
  LIsNotNull object -> [object]
  LCall _ arguments _ -> arguments
  LCallPtr callee arguments _ -> callee:arguments
  LSext value _ -> [value]; LZext value _ -> [value]; LTrunc value _ -> [value]
  LSIToFP value _ -> [value]; LFPToSI value _ -> [value]
  LFPExt value _ -> [value]; LFPTrunc value _ -> [value]
  LBitcast value _ -> [value]; LIntToPtr value -> [value]; LPtrToInt value _ -> [value]
  LPhi pairs _ -> map fst pairs
  LCopy value -> [value]
  LReuseOrAlloc candidate _ _ -> [candidate]
  LAlloc{} -> []; LAllocInline{} -> []; LAllocTupleInline{} -> []; LAlloca{} -> []

operandVariable :: LOperand -> Maybe Name
operandVariable (LVar name _) = Just name
operandVariable _ = Nothing

withPrevious :: [a] -> [([a], a)]
withPrevious = go []
  where
    go _ [] = []
    go previous (value:rest) = (previous, value) : go (previous ++ [value]) rest

firstJust :: [Maybe a] -> Maybe a
firstJust [] = Nothing
firstJust (Just value:_) = Just value
firstJust (Nothing:rest) = firstJust rest

maybeToList :: Maybe a -> [a]
maybeToList Nothing = []
maybeToList (Just value) = [value]

atMay :: [a] -> Int -> Maybe a
atMay values index
  | index < 0 = Nothing
  | otherwise = case drop index values of
      value:_ -> Just value
      [] -> Nothing

orElse :: Maybe a -> Maybe a -> Maybe a
orElse (Just value) _ = Just value
orElse Nothing fallback = fallback

sanitize :: String -> String
sanitize = map (\character -> if character `elem` ['a'..'z']
    || character `elem` ['A'..'Z'] || character `elem` ['0'..'9']
    then character else '_')
