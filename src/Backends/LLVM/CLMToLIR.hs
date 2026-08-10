{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Lower CLM (Core List Machine) to LIR (Low-Level IR).
--
-- Phase A.1 subset: CLMLIT, CLMID, CLMAPP, CLMCON, CLMCASE,
-- CLMLam/CLMLamCases, CLMFieldAccess, CLMPROG, CLMBIND, CLMERR, CLMEMPTY, CLMU.
module Backends.LLVM.CLMToLIR
  ( lowerFunction
  , lowerFunctionWithEscapes
  , lowerFunctionWithStorage
  , lowerFunctionWithLayouts
  , lowerFunctionWithOwnershipLayouts
  , NonEscapingParams
  , analyzeNonEscapingParameters
  , MutableStorage(..)
  , ElementOwnership(..)
  , ElementCycleCapability(..)
  , MutableFunctionStorage
  , ObjectLayoutIds(..)
  , emptyObjectLayoutIds
  , TypeStorageMap
  , LowerError(..)
  , sanitizeName
  -- * Declarative extern mapping (replaces hardcoded intrinsicToLIR)
  , ExternInfo(..)
  , ExternKind(..)
  , ContiguousOperation(..)
  , ExternMap
  , buildExternMapWith
  , buildExternMapWithOwnership
  , resolveExtern
  , llvmInstrBuilder
  , externDeclarations
  , detectNullaryAsNull
  ) where

import qualified Data.HashMap.Strict as Map
import Data.HashMap.Strict (HashMap)
import Data.Hashable (Hashable)
import qualified Data.HashSet as HSet
import Control.Monad (forM, forM_, void, when, zipWithM)
import Data.List (find, foldl', nub, nubBy, partition)
import Data.Char (isLower)
import Control.Monad.Trans.State.Strict
import Control.Monad.Trans.Except
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Surface
  ( Name, Var(..), Expr(..), ConsTag(..), Literal(..), litTypeName )
import Logs (SourceInfo(..))
import CLM
import Backends.LLVM.LIR
import Compiler.TargetProvider
  ( SemanticTypeId(..)
  , literalEqualityOperationId
  , unProviderOperationId
  )
import GHC.Generics (Generic)

-- ============================================================================
-- Lowering Errors
-- ============================================================================

data LowerError = LowerError String
  deriving (Show, Eq)

-- ============================================================================
-- Declarative extern mapping
-- ============================================================================

-- | How a primitive extern function maps to LIR.
data ExternInfo = ExternInfo
  { eiParamTypes :: [LType]     -- ^ Parameter types (for function signatures)
  , eiRetType    :: LType       -- ^ Return type
  , eiKind       :: ExternKind  -- ^ How to lower calls to this extern
  , eiParamChecked :: [Bool]    -- ^ Parameters with dynamic pointer provenance
  , eiRetChecked :: Bool        -- ^ Result requires checked ownership operations
  } deriving (Show, Eq)

-- | The target-declared kinds of extern functions.
data ExternKind
  = EKInline String           -- ^ Inline LLVM instruction (e.g. "add", "icmp eq")
  | EKLLVMIntrinsic String    -- ^ LLVM intrinsic call (e.g. "llvm.sqrt.f64")
  | EKRuntimeCall Name        -- ^ C runtime function call and exact target symbol
  | EKContiguous ContiguousOperation Name
      -- ^ Representation-polymorphic contiguous operation and the canonical
      -- container type named by its checked declarative schema.
  deriving (Show, Eq)

data ContiguousOperation
  = ContiguousLength
  | ContiguousIndex
  | ContiguousSlice
  | ContiguousUpdate
  | ContiguousGenerate
  deriving (Show, Eq)

-- | Map from extern function name to its specification.
type ExternMap = HashMap Name ExternInfo

-- | Function parameter positions whose values are observed locally but never
-- captured, returned, or stored.  The summary is computed over one closed
-- RuntimeCore artifact and is therefore safe to use across recursive SCCs.
type NonEscapingParams = HashMap Name (HSet.HashSet Int)

-- | Provider-selected element storage for the two mutable container families.
-- The semantic container remains opaque; only its already-selected element
-- representation crosses into native lowering.
data ElementOwnership
  = ImmediateElement
  | StrongElement
  | CheckedElement
  deriving (Show, Eq, Ord, Generic)

instance Hashable ElementOwnership

data ElementCycleCapability
  = AcyclicElement
  | CycleCapableElement
  deriving (Show, Eq, Ord, Generic)

instance Hashable ElementCycleCapability

defaultElementOwnership :: LType -> ElementOwnership
defaultElementOwnership LTPtr = StrongElement
defaultElementOwnership _ = ImmediateElement

data MutableStorage
  = RefStorage LType ElementOwnership ElementCycleCapability
  | ArrayStorage LType ElementOwnership ElementCycleCapability
  deriving (Show, Eq)

-- | Mutable storage carried by checked runtime signatures. Parameter entries
-- line up with runtime parameters and the final entry describes the result.
type MutableFunctionStorage = HashMap Name ([Maybe MutableStorage], Maybe MutableStorage)

data ObjectLayoutIds = ObjectLayoutIds
  { constructorLayoutIds :: HashMap (Name, Int) Int
  , tupleLayoutIds :: HashMap Int Int
  , classLayoutIds :: HashMap (Name, Int) Int
  , closureLayoutIds :: HashMap Int Int
  , referenceLayoutIds :: HashMap
      (ElementOwnership, ElementCycleCapability) Int
  , mutableArrayLayoutIds :: HashMap
      (ElementOwnership, ElementCycleCapability) Int
  , immutableArrayLayoutIds :: HashMap ElementOwnership Int
  } deriving (Show, Eq)

emptyObjectLayoutIds :: ObjectLayoutIds
emptyObjectLayoutIds = ObjectLayoutIds
  Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty

-- | Atomic provider-selected storage used by nested binders and checked
-- RuntimeCore type annotations.
type TypeStorageMap = HashMap Name LType

type TypeOwnershipMap = HashMap Name ElementOwnership

type AcyclicTypeNames = HSet.HashSet Name

-- | Freeze checked target extern declarations using representation decisions
-- supplied by the provider plan.  This module understands LLVM operations, but
-- deliberately contains no Tulam-type-to-LLVM-type table.
buildExternMapWith
  :: (Expr -> Either String LType)
  -> (Expr -> Either String LType)
  -> HashMap Name ([Var], Expr, Maybe (Name, String))
  -> Either [String] ExternMap
buildExternMapWith valueType returnType =
  buildExternMapWithOwnership valueType returnType
    (const (Right False)) (const (Right False))

buildExternMapWithOwnership
  :: (Expr -> Either String LType)
  -> (Expr -> Either String LType)
  -> (Expr -> Either String Bool)
  -> (Expr -> Either String Bool)
  -> HashMap Name ([Var], Expr, Maybe (Name, String))
  -> Either [String] ExternMap
buildExternMapWithOwnership valueType returnType parameterChecked resultChecked
    declarations =
  let results = map buildOne (Map.toList declarations)
      problems = [problem | Left problem <- results]
      entries = [entry | Right entry <- results]
  in if null problems then Right (Map.fromList entries) else Left problems
  where
    contiguousIndexTypes = nub
      [ stripSchemaType resultType
      | (_, (_, resultType, Just ("inline", "array length"))) <-
          Map.toList declarations
      ]

    buildOne (funcName, (parameters, resultType, specification)) = do
      parameterTypes <- traverse
        (withContext funcName "parameter" . valueType . typ) parameters
      result <- withContext funcName "result" (returnType resultType)
      parameterChecks <- traverse
        (withContext funcName "parameter lifetime" . parameterChecked . typ)
        parameters
      resultCheck <- withContext funcName "result lifetime"
        (resultChecked resultType)
      kind <- externKind funcName (map typ parameters) resultType
        parameterTypes result specification
      pure (funcName, ExternInfo parameterTypes result kind
        parameterChecks resultCheck)

    externKind funcName _ _ _ _ Nothing = Right (EKRuntimeCall funcName)
    externKind funcName sourceParameters sourceResult parameterTypes
        resultStorage (Just ("inline", instruction))
      | Just operation <- contiguousOperation instruction =
          validateContiguousSchema funcName operation sourceParameters sourceResult
      | instruction == "load indexed" && length parameterTypes == 2 =
          Right (EKInline "load indexed")
      | instruction == "identity" =
          case parameterTypes of
            [parameterType]
              | parameterType == resultStorage -> Right (EKInline "identity")
            _ -> Left ("extern '" ++ funcName
              ++ "' selects inline identity with incompatible storage types")
      | instruction == "truncate" || instruction == "zero extend" =
          validateIntegerConversion funcName instruction parameterTypes resultStorage
      | otherwise = case llvmInstrBuilder instruction (length parameterTypes) of
          Nothing -> Left ("extern '" ++ funcName ++ "' selects unsupported LLVM "
            ++ "inline operation '" ++ instruction ++ "' with arity "
            ++ show (length parameterTypes))
          Just _ -> Right (EKInline instruction)
    externKind funcName _ _ _ _ (Just ("llvm", intrinsicName))
      | null intrinsicName = Left
          ("extern '" ++ funcName ++ "' has an empty LLVM intrinsic name")
      | otherwise = Right (EKLLVMIntrinsic intrinsicName)
    externKind funcName _ _ _ _ (Just (kind, _)) = Left
      ("extern '" ++ funcName ++ "' uses unsupported provider kind '" ++ kind ++ "'")

    validateIntegerConversion funcName instruction parameterTypes resultStorage =
      case (parameterTypes, integerWidth resultStorage) of
        ([parameterStorage], Just resultWidth) ->
          case integerWidth parameterStorage of
            Just parameterWidth
              | parameterWidth == resultWidth ->
                  Right (EKInline "identity")
              | instruction == "truncate" && parameterWidth > resultWidth ->
                  Right (EKInline instruction)
              | instruction == "zero extend" && parameterWidth < resultWidth ->
                  Right (EKInline instruction)
              | otherwise -> invalid
            Nothing -> invalid
        _ -> invalid
      where
        invalid = Left ("extern '" ++ funcName ++ "' has invalid LLVM "
          ++ instruction ++ " storage widths: parameters="
          ++ show parameterTypes ++ ", result=" ++ show resultStorage)

    integerWidth storage = lookup storage
      [ (LTBool, 1)
      , (LTInt8, 8), (LTWord8, 8)
      , (LTInt16, 16), (LTWord16, 16)
      , (LTInt32, 32), (LTWord32, 32), (LTChar, 32)
      , (LTInt64, 64), (LTWord64, 64)
      ]

    withContext funcName role result = case result of
      Left problem -> Left ("extern '" ++ funcName ++ "' " ++ role ++ ": " ++ problem)
      Right value -> Right value

    contiguousOperation instruction = lookup instruction
      [ ("array length", ContiguousLength)
      , ("array index", ContiguousIndex)
      , ("array slice", ContiguousSlice)
      , ("array update", ContiguousUpdate)
      , ("array generate", ContiguousGenerate)
      ]

    validateContiguousSchema funcName operation sourceParameters sourceResult =
      case contiguousSchema operation sourceParameters sourceResult of
        Left problem -> Left ("extern '" ++ funcName
          ++ "' has invalid representation-polymorphic ABI: " ++ problem)
        Right containerName -> Right (EKContiguous operation containerName)

    contiguousSchema ContiguousLength [containerType] resultType = do
      (containerName, _) <- containerElement containerType
      requireIndexType "length result" resultType
      Right containerName
    contiguousSchema ContiguousIndex [containerType, indexType] resultType = do
      (containerName, elementType) <- containerElement containerType
      requireIndexType "index parameter" indexType
      requireSame "indexed result" elementType resultType
      Right containerName
    contiguousSchema ContiguousSlice [containerType, startType, endType] resultType = do
      (containerName, _) <- containerElement containerType
      requireIndexType "slice start" startType
      requireIndexType "slice end" endType
      requireSame "slice result" containerType resultType
      Right containerName
    contiguousSchema ContiguousUpdate [containerType, indexType, valueType] resultType = do
      (containerName, elementType) <- containerElement containerType
      requireIndexType "update index" indexType
      requireSame "update value" elementType valueType
      requireSame "update result" containerType resultType
      Right containerName
    contiguousSchema ContiguousGenerate [countType, functionType] resultType = do
      requireIndexType "generate count" countType
      (containerName, elementType) <- containerElement resultType
      case stripSchemaType functionType of
        Pi _ argumentType functionResult -> do
          requireIndexType "generator parameter" argumentType
          requireSame "generator result" elementType functionResult
        _ -> Left "generator must have type Int -> a"
      Right containerName
    contiguousSchema operation parameters _ = Left
      (show operation ++ " received " ++ show (length parameters)
        ++ " parameter(s)")

    containerElement expression = case stripSchemaType expression of
      App (Id containerName) [elementType] -> Right (containerName, elementType)
      _ -> Left "container must have one checked element type"

    requireSame label expected actual
      | stripSchemaType expected == stripSchemaType actual = Right ()
      | otherwise = Left (label ++ " expected " ++ show expected
          ++ ", got " ++ show actual)

    requireIndexType label actual = case contiguousIndexTypes of
      [indexType] -> requireSame label indexType actual
      [] -> Left (label ++ " requires one array length schema to declare "
        ++ "the contiguous operation family's index type")
      indexTypes -> Left (label ++ " is ambiguous because array length schemas "
        ++ "declare multiple index types: " ++ show indexTypes)

    stripSchemaType expression = case expression of
      Typed _ valueType -> stripSchemaType valueType
      LevelConstrained _ valueType -> stripSchemaType valueType
      other -> other

-- | Resolve an extern function name to an LIR instruction builder.
-- Uses the declarative ExternMap built from Native.tl declarations.
resolveExtern :: ExternMap -> Name -> Maybe ([LOperand] -> LInstr)
resolveExtern externMap funcName =
  case Map.lookup funcName externMap of
    Nothing -> Nothing
    Just info -> case eiKind info of
      EKInline "load indexed" -> Just $ \ops -> case ops of
        [container, index] -> LGepLoad container index (eiRetType info)
        _ -> error "validated indexed load received the wrong arity"
      EKInline "identity" -> Just $ \ops -> case ops of
        [value] -> LCopy value
        _ -> error "validated identity received the wrong arity"
      EKInline "truncate" -> Just $ \ops -> case ops of
        [value] -> LTrunc value (eiRetType info)
        _ -> error "validated truncate received the wrong arity"
      EKInline "zero extend" -> Just $ \ops -> case ops of
        [value] -> LZext value (eiRetType info)
        _ -> error "validated zero extend received the wrong arity"
      EKInline instr    -> llvmInstrBuilder instr (length (eiParamTypes info))
      EKLLVMIntrinsic n -> Just $ \ops -> LCall n ops (eiRetType info)
      EKRuntimeCall symbol -> Just $ \ops -> LCall symbol ops (eiRetType info)
      EKContiguous _ _  -> Nothing

-- | Map LLVM instruction name + arity to LIR constructor.
-- This is GENERIC LLVM knowledge — not tulam-specific.
-- The tulam-specific mappings live in Native.tl extern declarations.
llvmInstrBuilder :: String -> Int -> Maybe ([LOperand] -> LInstr)
-- Integer arithmetic
llvmInstrBuilder "add" 2       = Just $ \[a,b] -> LAdd a b
llvmInstrBuilder "sub" 2       = Just $ \[a,b] -> LSub a b
llvmInstrBuilder "mul" 2       = Just $ \[a,b] -> LMul a b
llvmInstrBuilder "sdiv" 2      = Just $ \[a,b] -> LDiv a b
llvmInstrBuilder "srem" 2      = Just $ \[a,b] -> LRem a b
llvmInstrBuilder "udiv" 2      = Just $ \[a,b] -> LUDiv a b
llvmInstrBuilder "urem" 2      = Just $ \[a,b] -> LURem a b
llvmInstrBuilder "neg" 1       = Just $ \[a]   -> LNeg a
-- Float arithmetic
llvmInstrBuilder "fadd" 2      = Just $ \[a,b] -> LFAdd a b
llvmInstrBuilder "fsub" 2      = Just $ \[a,b] -> LFSub a b
llvmInstrBuilder "fmul" 2      = Just $ \[a,b] -> LFMul a b
llvmInstrBuilder "fdiv" 2      = Just $ \[a,b] -> LFDiv a b
llvmInstrBuilder "fneg" 1      = Just $ \[a]   -> LFNeg a
-- Bitwise
llvmInstrBuilder "and" 2       = Just $ \[a,b] -> LAnd a b
llvmInstrBuilder "or" 2        = Just $ \[a,b] -> LOr a b
llvmInstrBuilder "xor" 2       = Just $ \[a,b] -> LXor a b
llvmInstrBuilder "shl" 2       = Just $ \[a,b] -> LShl a b
llvmInstrBuilder "ashr" 2      = Just $ \[a,b] -> LAShr a b
llvmInstrBuilder "lshr" 2      = Just $ \[a,b] -> LLShr a b
-- Integer comparison
llvmInstrBuilder "icmp eq" 2   = Just $ \[a,b] -> LICmpEq a b
llvmInstrBuilder "icmp ne" 2   = Just $ \[a,b] -> LICmpNe a b
llvmInstrBuilder "icmp slt" 2  = Just $ \[a,b] -> LICmpLt a b
llvmInstrBuilder "icmp sle" 2  = Just $ \[a,b] -> LICmpLe a b
llvmInstrBuilder "icmp sgt" 2  = Just $ \[a,b] -> LICmpGt a b
llvmInstrBuilder "icmp sge" 2  = Just $ \[a,b] -> LICmpGe a b
llvmInstrBuilder "icmp ult" 2  = Just $ \[a,b] -> LICmpULt a b
llvmInstrBuilder "icmp ule" 2  = Just $ \[a,b] -> LICmpULe a b
llvmInstrBuilder "icmp ugt" 2  = Just $ \[a,b] -> LICmpUGt a b
llvmInstrBuilder "icmp uge" 2  = Just $ \[a,b] -> LICmpUGe a b
-- Float comparison
llvmInstrBuilder "fcmp oeq" 2  = Just $ \[a,b] -> LFCmpEq a b
llvmInstrBuilder "fcmp one" 2  = Just $ \[a,b] -> LFCmpNe a b
llvmInstrBuilder "fcmp olt" 2  = Just $ \[a,b] -> LFCmpLt a b
llvmInstrBuilder "fcmp ole" 2  = Just $ \[a,b] -> LFCmpLe a b
llvmInstrBuilder "fcmp ogt" 2  = Just $ \[a,b] -> LFCmpGt a b
llvmInstrBuilder "fcmp oge" 2  = Just $ \[a,b] -> LFCmpGe a b
-- Type conversions
llvmInstrBuilder "sitofp" 1    = Just $ \[a] -> LSIToFP a LTFloat64
llvmInstrBuilder "fptosi" 1    = Just $ \[a] -> LFPToSI a LTInt64
llvmInstrBuilder "fpext" 1     = Just $ \[a] -> LFPExt a LTFloat64
llvmInstrBuilder "fptrunc" 1   = Just $ \[a] -> LFPTrunc a LTFloat32
llvmInstrBuilder _ _           = Nothing

-- | Generate LLVM extern declarations for non-inline externs.
-- Inline externs don't need declarations (they're expanded in place).
-- LLVM intrinsics and runtime calls need `declare` statements.
externDeclarations :: ExternMap -> [LFunction]
externDeclarations = nubBy sameSymbol
  . map mkExtern . filter needsDecl . Map.toList
  where
    sameSymbol left right = lfuncName left == lfuncName right
    needsDecl (_, info) = case eiKind info of
      EKInline _        -> False   -- inlined at call site
      EKContiguous _ _  -> False   -- specialized at the reachable call site
      EKLLVMIntrinsic _ -> True    -- needs declare @llvm.sqrt.f64(...)
      EKRuntimeCall _   -> True    -- needs a declaration for its target symbol
    mkExtern (name, info) =
      let symName = case eiKind info of
            EKLLVMIntrinsic n -> n   -- use the LLVM intrinsic name
            EKRuntimeCall n   -> n
            _                 -> name -- use the extern function name
          params = [("", ty) | ty <- eiParamTypes info]
      in LFunction symName params (eiRetType info) [] True []

-- ============================================================================
-- Lowering Monad
-- ============================================================================

data LowerState = LowerState
  { lsNextVar       :: !Int
  , lsNextBlock     :: !Int
  , lsBlocks        :: [LBlock]              -- Accumulated blocks (reversed)
  , lsCurrentInstrs :: [(Name, LInstr)]      -- Current block instrs (reversed)
  , lsCurrentBlock  :: Name                  -- Current block label
  , lsGlobals       :: [LGlobal]             -- Accumulated globals (reversed)
  , lsStringMap     :: HashMap String Name   -- Dedup string constants
  , lsCStringMap    :: HashMap String Name   -- Dedup raw metadata strings
  , lsEnv           :: HashMap Name LOperand -- Variable bindings
  , lsFuncMap       :: HashMap Name (Name, [LType], LType) -- func name → (llvm name, param types, ret type)
  , lsExternMap     :: ExternMap             -- Declarative extern specs from Native.tl
  , lsGlobalPrefix  :: !Name                 -- Prefix for global names (function-scoped uniqueness)
  , lsLiftedFuncs   :: [LFunction]           -- Lambda-lifted anonymous functions
  , lsLiftedCount   :: !Int                  -- Counter for unique lifted function names
  , lsSingletonMap  :: HashMap Int Name      -- Zero-field constructor tag → global name
  , lsNullaryAsNull :: HSet.HashSet Name   -- Constructor names represented as null pointers
  , lsAllocaRefs   :: HSet.HashSet Name    -- Ref variables eligible for alloca (Phase N1)
  , lsHeapRefs     :: HSet.HashSet Name    -- pointer-valued refs forced to managed heap cells
  , lsBodyUseCounts :: HashMap Name Int    -- Whole-body variable use counts (Phase N5)
  , lsFuncParams   :: HSet.HashSet Name   -- Function parameter names (Phase N5: don't free params)
  , lsClassMeta    :: HashMap Name (Int, Int)  -- Phase N8: className -> (classTag, fieldCount)
  , lsMutableEnv   :: HashMap Name MutableStorage
  , lsMutableFunctions :: MutableFunctionStorage
  , lsTypeStorage :: TypeStorageMap
  , lsTypeOwnership :: TypeOwnershipMap
  , lsAcyclicTypes :: AcyclicTypeNames
  , lsObjectLayouts :: ObjectLayoutIds
  }

type LowerM = ExceptT LowerError (StateT LowerState IO)

runLowerM :: LowerState -> LowerM a -> IO (Either LowerError (a, LowerState))
runLowerM st action = do
  (result, st') <- runStateT (runExceptT action) st
  case result of
    Left err -> return (Left err)
    Right a  -> return (Right (a, st'))

throwL :: String -> LowerM a
throwL = throwE . LowerError

-- Lifted state operations
getS :: LowerM LowerState
getS = lift get

getsS :: (LowerState -> a) -> LowerM a
getsS = lift . gets

putS :: LowerState -> LowerM ()
putS = lift . put

modifyS :: (LowerState -> LowerState) -> LowerM ()
modifyS = lift . modify'

-- ============================================================================
-- Fresh name/block generation
-- ============================================================================

freshVar :: String -> LowerM Name
freshVar prefix = do
  n <- getsS lsNextVar
  modifyS $ \s -> s { lsNextVar = n + 1 }
  return (prefix ++ show n)

freshBlock :: String -> LowerM Name
freshBlock prefix = do
  n <- getsS lsNextBlock
  modifyS $ \s -> s { lsNextBlock = n + 1 }
  return (prefix ++ show n)

-- ============================================================================
-- Instruction emission
-- ============================================================================

-- | Emit an instruction, returning the result name.
emit :: Name -> LInstr -> LowerM Name
emit name instr = do
  modifyS $ \s -> s { lsCurrentInstrs = (name, instr) : lsCurrentInstrs s }
  return name

-- | Emit with a fresh name, returning a typed operand.
emitFresh :: String -> LType -> LInstr -> LowerM LOperand
emitFresh prefix ty instr = do
  name <- freshVar prefix
  _ <- emit name instr
  return (LVar name ty)

-- | Seal current block with terminator, start new block.
sealBlock :: LTerminator -> Name -> LowerM ()
sealBlock term newLabel = do
  st <- getS
  let block = LBlock (lsCurrentBlock st) (reverse (lsCurrentInstrs st)) term
  putS st
    { lsBlocks = block : lsBlocks st
    , lsCurrentInstrs = []
    , lsCurrentBlock = newLabel
    }

-- | Bind a variable in the local environment.
bindVar :: Name -> LOperand -> LowerM ()
bindVar name op = modifyS $ \s -> s { lsEnv = Map.insert name op (lsEnv s) }

-- | Look up a variable.
lookupVar :: Name -> LowerM (Maybe LOperand)
lookupVar name = getsS (Map.lookup name . lsEnv)

-- ============================================================================
-- String constant management
-- ============================================================================

getOrCreateString :: String -> LowerM Name
getOrCreateString str = do
  mname <- getsS (Map.lookup str . lsStringMap)
  case mname of
    Just name -> return name
    Nothing -> do
      prefix <- getsS lsGlobalPrefix
      n <- getsS lsNextVar
      modifyS $ \s -> s { lsNextVar = n + 1 }
      let gname = prefix ++ "str_" ++ show n
          global = LGlobalString gname str
      modifyS $ \s -> s
        { lsGlobals = global : lsGlobals s
        , lsStringMap = Map.insert str gname (lsStringMap s)
        }
      return gname

getOrCreateCString :: String -> LowerM Name
getOrCreateCString str = do
  mname <- getsS (Map.lookup str . lsCStringMap)
  case mname of
    Just name -> return name
    Nothing -> do
      prefix <- getsS lsGlobalPrefix
      n <- getsS lsNextVar
      modifyS $ \s -> s { lsNextVar = n + 1 }
      let gname = prefix ++ "cstr_" ++ show n
          global = LGlobalCString gname str
      modifyS $ \s -> s
        { lsGlobals = global : lsGlobals s
        , lsCStringMap = Map.insert str gname (lsCStringMap s)
        }
      return gname

-- ============================================================================
-- Core lowering: CLMExpr → LOperand
-- ============================================================================

-- RuntimeCore annotations preserve the checked semantic storage identity at
-- aggregate projections and erased-polymorphic boundaries. Reapply that
-- identity from the target provider's declarative representation map; tuple
-- fields themselves intentionally use the uniform machine-word layout.
lowerCheckedValue :: CLMExpr -> CLMExpr -> LowerM LOperand
lowerCheckedValue inner valueType = do
  operand <- lowerExpr inner
  if isClosureValue inner
    then pure operand
    else do
      typeStorage <- getsS lsTypeStorage
      case checkedCLMStorage typeStorage valueType of
        Nothing -> pure operand
        Just expected -> coerceArg operand expected

-- Historical checked CLM annotates a lambda node with its codomain while the
-- node itself is a first-class closure pointer. Preserve that established
-- internal contract until Stage-R carries the full Pi at this exact boundary.
isClosureValue :: CLMExpr -> Bool
isClosureValue CLMLAM{} = True
isClosureValue (CLMTYPED value _) = isClosureValue value
isClosureValue _ = False

checkedCLMStorage :: TypeStorageMap -> CLMExpr -> Maybe LType
checkedCLMStorage typeStorage valueType = case valueType of
  CLMID typeName -> Map.lookup typeName typeStorage
  CLMTYPED _ nestedType -> checkedCLMStorage typeStorage nestedType
  CLMAPP (CLMID typeName) _ -> Map.lookup typeName typeStorage
  CLMEMPTY -> Nothing
  _ -> Nothing

lowerExpr :: CLMExpr -> LowerM LOperand

-- Literals
lowerExpr (CLMLIT (LInt n))     = return $ LLitInt (fromIntegral n) LTInt64
lowerExpr (CLMLIT (LFloat d))   = return $ LLitFloat d LTFloat64
lowerExpr (CLMLIT (LChar c))    = return $ LLitInt (fromIntegral (fromEnum c)) LTChar
lowerExpr (CLMLIT (LInt8 n))    = return $ LLitInt (fromIntegral n) LTInt8
lowerExpr (CLMLIT (LInt16 n))   = return $ LLitInt (fromIntegral n) LTInt16
lowerExpr (CLMLIT (LInt32 n))   = return $ LLitInt (fromIntegral n) LTInt32
lowerExpr (CLMLIT (LInt64 n))   = return $ LLitInt (fromIntegral n) LTInt64
lowerExpr (CLMLIT (LWord8 n))   = return $ LLitInt (fromIntegral n) LTWord8
lowerExpr (CLMLIT (LWord16 n))  = return $ LLitInt (fromIntegral n) LTWord16
lowerExpr (CLMLIT (LWord32 n))  = return $ LLitInt (fromIntegral n) LTWord32
lowerExpr (CLMLIT (LWord64 n))  = return $ LLitInt (fromIntegral n) LTWord64
lowerExpr (CLMLIT (LFloat32 f)) = return $ LLitFloat (realToFrac f) LTFloat32

lowerExpr (CLMLIT (LString s)) = do
  gname <- getOrCreateString s
  return $ LLitString gname s

lowerExpr (CLMLIT (LList _))   = throwL "LList not supported in Phase A.1"
lowerExpr (CLMLIT (LVec _))    = throwL "LVec not supported in Phase A.1"
lowerExpr (CLMLIT (LNTuple _)) = throwL "LNTuple literals not supported in Phase A.1"

-- Variable reference
lowerExpr (CLMID name) = do
  mop <- lookupVar name
  case mop of
    Just op -> return op
    Nothing -> do
      -- Functions and declarative target externs are both first-class values.
      -- Closure dispatch uses a uniform word ABI, so either kind receives an
      -- explicit wrapper. Inline externs are expanded inside that wrapper;
      -- target knowledge remains entirely in ExternMap.
      fmap' <- getsS lsFuncMap
      extMap <- getsS lsExternMap
      case Map.lookup name extMap of
        Just externInfo -> do
          wrapperName <- wrapExternAsClosure name externInfo
          allocateFunctionClosure wrapperName
        Nothing -> case Map.lookup name fmap' of
          Just (llvmName, paramTys, retTy) -> do
            wrapperName <- wrapTopLevelAsClosure llvmName paramTys retTy
            allocateFunctionClosure wrapperName
          Nothing -> throwL $ "unknown value reference '" ++ name
            ++ "' reached native LIR lowering"

-- Mutable storage operations are specialized from the provider-selected
-- element representation. The operation association still comes from the
-- selected Native.tl handler; the provider owns only its memory encoding.
lowerExpr expression
  | Just initializer <- newRefInitializer expression =
      fst <$> lowerHeapRef initializer

lowerExpr expression
  | Just (sizeExpression, initializer) <- newMutArrayInitializer expression =
      fst <$> lowerMutableArray sizeExpression initializer

-- readRef/__readref(ref) -> direct typed load from the selected element layout.
lowerExpr (CLMAPP (CLMID fn_) [refExpr])
  | isReadRefName fn_ = do
  refOp <- lowerExpr refExpr
  storage <- mutableElementStorage RefStorage refExpr LTInt64
  lowerRefRead refExpr refOp storage

-- writeRef/__writeref(ref, val) -> direct typed store.
lowerExpr (CLMAPP (CLMID fn_) [refExpr, valExpr])
  | isWriteRefName fn_ = do
  refOp <- lowerExpr refExpr
  valOp <- lowerExpr valExpr
  storage <- mutableElementStorage RefStorage refExpr (operandType valOp)
  coercedVal <- coerceArg valOp (mutableStorageType storage)
  lowerRefWrite refExpr refOp storage coercedVal

-- A non-literal updater uses the ordinary closure calling convention. Keeping
-- this in LIR avoids a target-runtime operation whose ABI would have to encode
-- every possible Ref element type and function representation.
lowerExpr (CLMAPP (CLMID fn_) [refExpr, updateExpr])
  | isModifyRefName fn_ = do
  refOp <- lowerExpr refExpr
  storage <- mutableElementStorage RefStorage refExpr LTInt64
  let elementType = mutableStorageType storage
  curVal <- lowerRefRead refExpr refOp storage
  functionMap <- getsS lsFuncMap
  newVal <- case inlineUnaryLambda updateExpr of
    Just (varName, body) -> do
      bindVar varName curVal
      lowerExpr body >>= (`coerceArg` elementType)
    Nothing -> case stripCheckedCLM updateExpr of
      CLMID updateName
        | Just (llvmName, [parameterType], resultType) <-
            Map.lookup updateName functionMap -> do
            argument <- coerceArg curVal parameterType
            directResult <- emitFresh "modify_direct_" resultType
              (LCall llvmName [argument] resultType)
            coerceArg directResult elementType
      _ -> do
        updateOp <- lowerExpr updateExpr
        packedNewVal <- dispatchClosure updateOp [curVal]
        unpackClosureWord packedNewVal elementType
  lowerRefWrite refExpr refOp storage newVal

-- Inline MutArray operations as a byte header plus a typed contiguous payload.
lowerExpr (CLMAPP (CLMID fn_) [arrExpr, idxExpr])
  | fn_ == "__mutread" || fn_ == "mutRead" = do
  arrOp <- lowerExpr arrExpr
  idxOp <- lowerExpr idxExpr
  coercedIdx <- coerceArg idxOp LTInt64
  storage <- mutableElementStorage ArrayStorage arrExpr LTInt64
  lowerArrayRead "mrd_" arrOp coercedIdx storage

-- __mutwrite(arr, index, value) -> typed payload store.
lowerExpr (CLMAPP (CLMID fn_) [arrExpr, idxExpr, valExpr])
  | fn_ == "__mutwrite" || fn_ == "mutWrite" = do
  arrOp <- lowerExpr arrExpr
  idxOp <- lowerExpr idxExpr
  valOp <- lowerExpr valExpr
  coercedIdx <- coerceArg idxOp LTInt64
  storage <- mutableElementStorage ArrayStorage arrExpr (operandType valOp)
  let elementType = mutableStorageType storage
  coercedVal <- coerceArg valOp elementType
  lowerArrayWrite "_mwr_" arrOp coercedIdx storage coercedVal

-- Direct function application: CLMAPP (CLMID funcName) args
-- Resolution order: (1) declarative ExternMap, (2) lexical value,
-- (3) known compiled function. Target operations must be declared by the
-- selected provider; there is no second hard-coded intrinsic registry here.
lowerExpr (CLMAPP (CLMID funcName) args) = do
  extMap <- getsS lsExternMap
  case Map.lookup funcName extMap of
    Just info | EKContiguous operation containerName <- eiKind info ->
      lowerContiguousOperation Nothing operation containerName args
    _ -> case resolveExtern extMap funcName of
      Just mkInstr -> do
        ops <- mapM lowerExpr args
        -- For runtime calls, coerce args to expected param types
        let ei = Map.lookup funcName extMap
        coercedOps <- case ei of
          Just info | not (null (eiParamTypes info)) ->
            zipWithM coerceArg ops (eiParamTypes info ++ repeat LTInt64)
          _ -> return ops
        let instr = mkInstr coercedOps
        emitFresh "t_" (instrResultType instr) instr

      Nothing -> do
        fmap' <- getsS lsFuncMap
        mLocalOp <- lookupVar funcName
        case (Map.lookup funcName fmap', mLocalOp) of
          -- Lexical binders shadow globals and legacy intrinsic names.
          (_, Just localOp) -> do
            ops <- mapM lowerExpr args
            dispatchClosure localOp ops

          -- Known top-level function: direct call.
          (Just (_, expectedPtys, retTy), Nothing) -> do
            ops <- mapM lowerExpr args
            let llvmName = "tulam_" ++ sanitizeName funcName
            coercedOps <- zipWithM coerceArg ops (expectedPtys ++ repeat LTInt64)
            emitFresh "r_" retTy (LCall llvmName coercedOps retTy)

          (Nothing, Nothing) -> do
            lexicalEnv <- getsS lsEnv
            scopePrefix <- getsS lsGlobalPrefix
            throwL $ "unknown direct callee '" ++ funcName
              ++ "' reached native LIR lowering"
              ++ "; lifted scope='" ++ scopePrefix ++ "'"
              ++ "; lexical bindings=" ++ show (Map.keys lexicalEnv)

-- Immediately-applied lambda: beta-reduce (let bindings, if/then/else)
-- CLMAPP (CLMLAM (CLMLam [vars] body)) [args] → bind vars=args, lower body
lowerExpr (CLMAPP (CLMLAM (CLMLam vars body)) args) = do
  ops <- zipWithM lowerImmediateArgument vars args
  -- Bind each param to its argument value
  mapM_ (\((name, _), op) -> bindVar name op) (zip vars ops)
  lowerExpr body

-- Immediately-applied case lambda: bind params, then lower case chain
-- CLMAPP (CLMLAM (CLMLamCases [vars] cases)) [args] → bind vars=args, match cases
lowerExpr (CLMAPP (CLMLAM (CLMLamCases vars cases)) args) = do
  ops <- zipWithM lowerImmediateArgument vars args
  mapM_ (\((name, _), op) -> bindVar name op) (zip vars ops)
  -- Lower cases as a chain of checks (same as lowerCaseChain but inline)
  lowerCaseExprChain cases

-- Application where func is not a simple name — closure dispatch
lowerExpr (CLMAPP func args) = do
  funcOp <- lowerExpr func
  ops <- mapM lowerExpr args
  dispatchClosure funcOp ops

-- Bool constructors: unboxed i1 values (no heap allocation)
lowerExpr (CLMCON (ConsTag "True" _) [])  = return $ LLitBool True
lowerExpr (CLMCON (ConsTag "False" _) []) = return $ LLitBool False

-- Nullary constructor: use null pointer (Phase 2 optimization)
-- Null is safe because arena never returns null (exits on OOM).
-- Singletons are kept as fallback for pure enum types where all constructors are nullary.
lowerExpr (CLMCON (ConsTag cname tag) []) = do
  nullSet <- getsS lsNullaryAsNull
  if HSet.member cname nullSet
    then return LLitNull
    else do
      -- Allocate every time. Singleton optimization is unsound in SSA because
      -- a value defined in one branch can't be used in a sibling branch (LLVM
      -- dominance rules). Zero-field allocs are cheap (~one function call).
      layoutId <- constructorLayoutId cname tag 0
      emitFresh "obj_" LTPtr (LAlloc layoutId 0)

-- Constructor with fields: inline bump allocation (Phase 1)
lowerExpr (CLMCON (ConsTag cname tag) fields) = do
  ops <- mapM lowerExpr fields
  layoutId <- constructorLayoutId cname tag (length ops)
  obj <- emitFresh "obj_" LTPtr (LAllocInline layoutId (length ops))
  forM_ (zip [0..] ops) $ \(i, op) -> do
    val64 <- coerceToI64ForStore op
    emitFresh "_s_" LTVoid (LStore val64 obj i)
  return obj

-- Canonical n-tuple: one flat allocation with no constructor semantics.
-- Field labels are compile-time projection metadata and are erased in LIR.
lowerExpr (CLMTUPLE fields) = do
  when (length fields > 255) $
    throwL ("tuple arity " ++ show (length fields)
      ++ " exceeds the current LLVM object-layout limit of 255 fields")
  ops <- mapM (lowerExpr . snd) fields
  layoutId <- tupleLayoutId (length ops)
  obj <- emitFresh "tuple_" LTPtr (LAllocInline layoutId (length ops))
  forM_ (zip [0..] ops) $ \(i, op) -> do
    val64 <- coerceToI64ForStore op
    emitFresh "_s_" LTVoid (LStore val64 obj i)
  return obj

-- Field access
lowerExpr (CLMFieldAccess (_name, idx) obj) = do
  objOp <- lowerExpr obj
  -- Coerce to ptr if needed (e.g., i64 from __mutread containing a heap pointer)
  objPtr <- coerceArg objOp LTPtr
  emitFresh "fld_" LTInt64 (LLoad objPtr idx LTInt64)

-- Sequential statements
lowerExpr (CLMPROG [])     = return LLitNull
lowerExpr (CLMPROG [e])    = lowerExpr e
lowerExpr (CLMPROG (e:es)) = lowerExpr e >> lowerExpr (CLMPROG es)

-- Let binding — with Phase N1 alloca interception for newRef/__newref
lowerExpr (CLMBIND name (CLMAPP (CLMID fn_) [initExpr]))
  | isNewRefName fn_ = do
  allocaSet <- getsS lsAllocaRefs
  (op, storage) <- lowerBoundRef name (HSet.member name allocaSet) initExpr
  bindVar name op
  bindMutableStorage name (Just storage)
  return op

lowerExpr (CLMBIND name expression)
  | Just (sizeExpression, initializer) <- newMutArrayInitializer expression = do
      (op, storage) <- lowerMutableArray sizeExpression initializer
      bindVar name op
      bindMutableStorage name (Just storage)
      return op

lowerExpr (CLMBIND name expr) = do
  op <- lowerExpr expr
  bindVar name op
  storage <- mutableStorageForExpression expr
  bindMutableStorage name storage
  return op

-- Error
lowerExpr (CLMERR msg _srcInfo) = do
  gname <- getOrCreateCString msg
  emitFresh "_err_" LTVoid (LCall "tlm_error" [LLitCString gname msg] LTVoid)
  return LLitNull

-- Erased types
lowerExpr CLMEMPTY = return LLitNull
lowerExpr (CLMU _) = return LLitNull

-- Inline guarded expression. A failed guard is a pattern-match failure and
-- therefore has no edge to the merge block. The successful body is its only
-- predecessor, so its value already dominates the merge and needs no phi.
-- Avoiding a degenerate phi also keeps nested body CFGs (allocations, closure
-- dispatch, and inner matches) from acquiring a stale entry-block label.
lowerExpr (CLMCASE checks body)
  | null checks = lowerExpr body
  | otherwise = do
      cond <- lowerPatternChecks checks
      thenLabel  <- freshBlock "case_body_"
      elseLabel  <- freshBlock "case_skip_"
      mergeLabel <- freshBlock "case_merge_"

      sealBlock (LCondBr cond thenLabel elseLabel) thenLabel

      bodyOp <- lowerExpr body
      sealBlock (LBr mergeLabel) elseLabel

      errStr <- getOrCreateCString "pattern match failure"
      _ <- emitFresh "_err_" LTVoid
        (LCall "tlm_error" [LLitCString errStr "pattern match failure"] LTVoid)
      sealBlock LUnreachable mergeLabel
      pure bodyOp

-- Checked type metadata specializes relational provider ABIs without becoming
-- an executable dependency edge in RuntimeCore.
lowerExpr (CLMTYPED inner valueType) = case inner of
  CLMAPP (CLMID functionName) arguments -> do
    externMap <- getsS lsExternMap
    case Map.lookup functionName externMap of
      Just info | EKContiguous operation containerName <- eiKind info ->
        lowerContiguousOperation (Just valueType) operation containerName arguments
      _ -> lowerCheckedValue inner valueType
  _ -> lowerCheckedValue inner valueType

-- Lambda value — lift to top-level function, return function pointer
lowerExpr (CLMLAM (CLMLam vars body)) = liftLambda vars body
lowerExpr (CLMLAM (CLMLamCases vars cases)) =
    -- Wrap cases in CLMPROG for lowering
    liftLambda vars (CLMPROG cases)
lowerExpr (CLMLAM clm)        = throwL $ "Unsupported CLMLam shape: " ++ take 200 (show clm)

-- Phase 2: Residual CLMIAP — should be mostly resolved by monomorphization.
-- Fallback: treat as direct call or closure dispatch.
lowerExpr (CLMIAP (CLMID name) []) = do
  -- Zero-arg CLMIAP on a name: just read the variable (local or function ref)
  mop <- lookupVar name
  case mop of
    Just op -> return op
    Nothing -> return $ LVar name LTPtr
lowerExpr (CLMIAP (CLMID name) args) = do
  -- Delegate to the regular CLMAPP (CLMID name) path
  lowerExpr (CLMAPP (CLMID name) args)
lowerExpr (CLMIAP func args) = do
  -- General: lower func, closure dispatch
  funcOp <- lowerExpr func
  ops <- mapM lowerExpr args
  dispatchClosure funcOp ops

-- Phase 6: Partial application — use the same lowering path as CLMAPP.
lowerExpr (CLMPAP func args) = lowerExpr (CLMAPP func args)

-- Phase N8: OOP class construction. Look up the class's unique tag and
-- field count from lsClassMeta, then emit inline bump-allocation identical
-- to CLMCON. Objects are plain tagged heap records. Shared class lowering
-- rewrites method and super calls to portable direct dispatch functions before
-- the target-provider boundary.
lowerExpr (CLMNEW className args) = do
  meta <- getsS lsClassMeta
  case Map.lookup className meta of
    Just (tag, fieldCount) -> do
      ops <- mapM lowerExpr args
      let nActual = length ops
      -- Classes may have inherited fields not supplied directly at construction;
      -- we use the actual arg count to size the allocation so field access by
      -- index remains valid (classDecls gives full count including inherited).
      -- In practice, args include all fields (including super's) after parser/
      -- case-opt; use the declared fieldCount as the canonical size.
      let n = max nActual fieldCount
      layoutId <- classLayoutId className tag n
      obj <- emitFresh "obj_" LTPtr (LAllocInline layoutId n)
      forM_ (zip [0..] ops) $ \(i, op) -> do
        val64 <- coerceToI64ForStore op
        emitFresh "_s_" LTVoid (LStore val64 obj i)
      return obj
    Nothing ->
      throwL $ "CLMNEW: unknown class " ++ className

-- These nodes are forbidden at the native provider boundary. Reaching this
-- point means the shared portable class-dispatch rewrite was bypassed.
lowerExpr (CLMMCALL _ method _) = throwL $
  "runtime-core invariant violated: dynamic method call '" ++ method
    ++ "' reached native LIR after class-dispatch lowering"
lowerExpr (CLMSCALL _ method _) = throwL $
  "runtime-core invariant violated: super method call '" ++ method
    ++ "' reached native LIR after class-dispatch lowering"

lowerExpr (CLMEFFECT request _) =
  throwL $ "unlowered effect request: " ++ show request
lowerExpr (CLMREQUEST request _ _) =
  throwL $ "reified effect request reached LIR: " ++ show request
lowerExpr (CLMRESUME _) =
  throwL "resumption marker reached LIR"
lowerExpr (CLMHANDLE _ handler) =
  throwL $ "effect handler reached LIR before effect lowering: "
    ++ clmHandlerName handler
lowerExpr (CLMENSURE body finalizer) = do
  result <- lowerExpr body
  _ <- lowerExpr finalizer
  return result

-- Compile-time evaluator handles have no stable native representation.
lowerExpr (CLMREF refId) = throwL $
  "compile-time reference handle escaped into native core: " ++ show refId
lowerExpr (CLMMUTARRAY arrayId) = throwL $
  "compile-time mutable-array handle escaped into native core: " ++ show arrayId

-- Phase 3: Array literals
lowerExpr (CLMARRAY elems) = lowerContiguousValues elems
lowerExpr (CLMVECTOR lanes) = lowerContiguousValues lanes

lowerExpr CLMPRIMCALL = throwL "bare primitive marker reached native LIR lowering"

lowerContiguousValues :: [CLMExpr] -> LowerM LOperand
lowerContiguousValues elems = do
  ops <- mapM lowerExpr elems
  ownerships <- zipWithM expressionElementOwnership elems ops
  cycleCapabilities <- zipWithM expressionCycleCapability elems ops
  let n = length ops
      elementType = case ops of
        first:_ -> operandType first
        [] -> LTInt64
      elementOwnership = foldl' combineElementOwnership ImmediateElement ownerships
      cycleCapability = foldl' combineCycleCapability
        AcyclicElement cycleCapabilities
      storage = ArrayStorage elementType elementOwnership cycleCapability
      initialValue = case ops of
        first:_ -> first
        [] -> LLitInt 0 LTInt64
  initialWord <- packStorageWord initialValue
  let allocationWord = if elementOwnership /= ImmediateElement
        then LLitInt 0 LTInt64 else initialWord
  layoutId <- immutableArrayLayoutId elementOwnership
  arr <- emitFresh "arr_" LTPtr (LCall "tlm_mutarray_alloc"
    [ LLitInt (fromIntegral layoutId) LTInt32
    , LLitInt (fromIntegral n) LTInt64
    , allocationWord
    , LLitInt (fromIntegral (typeSize elementType)) LTInt64
    ] LTPtr)
  forM_ (zip [0..] ops) $ \(i, op) -> do
    coercedVal <- coerceArg op elementType
    let idx = LLitInt (fromIntegral (i :: Int)) LTInt64
    void $ lowerArrayInitialize "_as_" arr idx storage coercedVal
  return arr

-- | Realize a checked relational contiguous-operation schema at one reachable
-- call. The operation identity and container role come from Native.tl; only the
-- concrete storage width comes from the frozen provider representation map.
lowerContiguousOperation
  :: Maybe CLMExpr
  -> ContiguousOperation
  -> Name
  -> [CLMExpr]
  -> LowerM LOperand
lowerContiguousOperation expectedType operation containerName arguments =
  case (operation, arguments) of
    (ContiguousLength, [arrayExpression]) -> do
      arrayOperand <- lowerExpr arrayExpression >>= (`coerceArg` LTPtr)
      emitFresh "array_len_" LTInt64
        (LCall "tlm_array_length_known" [arrayOperand] LTInt64)

    (ContiguousIndex, [arrayExpression, indexExpression]) -> do
      arrayOperand <- lowerExpr arrayExpression >>= (`coerceArg` LTPtr)
      indexOperand <- lowerExpr indexExpression >>= (`coerceArg` LTInt64)
      fallback <- mutableElementStorage ArrayStorage arrayExpression LTPtr
      storage <- case expectedType of
        Just resultType -> storageForCLMType ArrayStorage resultType
        Nothing -> return fallback
      lowerArrayRead "array_index_" arrayOperand indexOperand storage

    (ContiguousSlice, [arrayExpression, startExpression, endExpression]) -> do
      arrayOperand <- lowerExpr arrayExpression >>= (`coerceArg` LTPtr)
      startOperand <- lowerExpr startExpression >>= (`coerceArg` LTInt64)
      endOperand <- lowerExpr endExpression >>= (`coerceArg` LTInt64)
      fallback <- mutableElementStorage ArrayStorage arrayExpression LTPtr
      storage <- expectedElementStorage containerName expectedType fallback
      let elementType = mutableStorageType storage
      emitFresh "array_slice_" LTPtr (LCall "tlm_array_slice"
        [ arrayOperand
        , startOperand
        , endOperand
        , LLitInt (fromIntegral (typeSize elementType)) LTInt64
        ] LTPtr)

    (ContiguousUpdate, [arrayExpression, indexExpression, valueExpression]) -> do
      arrayOperand <- lowerExpr arrayExpression >>= (`coerceArg` LTPtr)
      indexOperand <- lowerExpr indexExpression >>= (`coerceArg` LTInt64)
      valueOperand <- lowerExpr valueExpression
      fallback <- expressionArrayStorage valueExpression valueOperand
      storage <- expectedElementStorage containerName expectedType fallback
      let elementType = mutableStorageType storage
      storedValue <- coerceArg valueOperand elementType >>= packStorageWord
      emitFresh "array_update_" LTPtr (LCall "tlm_array_update"
        [ arrayOperand
        , indexOperand
        , storedValue
        , LLitInt (fromIntegral (typeSize elementType)) LTInt64
        ] LTPtr)

    (ContiguousGenerate, [countExpression, functionExpression]) -> do
      countOperand <- lowerExpr countExpression >>= (`coerceArg` LTInt64)
      functionOperand <- lowerExpr functionExpression >>= (`coerceArg` LTPtr)
      storage <- expectedElementStorage containerName expectedType
        (ArrayStorage LTPtr CheckedElement CycleCapableElement)
      let elementType = mutableStorageType storage
      layoutId <- immutableArrayLayoutId (mutableStorageOwnership storage)
      arrayOperand <- emitFresh "array_generate_" LTPtr
        (LCall "tlm_mutarray_alloc"
          [ LLitInt (fromIntegral layoutId) LTInt32
          , countOperand
          , LLitInt 0 LTInt64
          , LLitInt (fromIntegral (typeSize elementType)) LTInt64
          ] LTPtr)
      lowerGenerateLoop arrayOperand countOperand functionOperand storage
      return arrayOperand

    _ -> throwL $ "validated " ++ show operation ++ " operation received "
      ++ show (length arguments) ++ " argument(s)"

expectedElementStorage
  :: Name
  -> Maybe CLMExpr
  -> MutableStorage
  -> LowerM MutableStorage
expectedElementStorage _ Nothing fallback = return fallback
expectedElementStorage containerName (Just resultType) fallback = do
  case containerElementType containerName resultType of
    Just elementType -> storageForCLMType ArrayStorage elementType
    Nothing -> return fallback

clmValueStorage :: CLMExpr -> LowerM LType
clmValueStorage valueType = do
  typeStorage <- getsS lsTypeStorage
  return (clmBinderTypeToLType typeStorage valueType)

containerElementType :: Name -> CLMExpr -> Maybe CLMExpr
containerElementType containerName expression = case expression of
  CLMAPP (CLMID actualName) [elementType]
    | actualName == containerName -> Just elementType
  CLMTYPED _ valueType -> containerElementType containerName valueType
  _ -> Nothing

lowerGenerateLoop :: LOperand -> LOperand -> LOperand -> MutableStorage -> LowerM ()
lowerGenerateLoop arrayOperand countOperand functionOperand storage = do
  let elementType = mutableStorageType storage
  conditionLabel <- freshBlock "array_generate_cond_"
  bodyLabel <- freshBlock "array_generate_body_"
  doneLabel <- freshBlock "array_generate_done_"
  indexSlot <- emitFresh "array_generate_index_slot_" LTPtr (LAlloca LTInt64)
  _ <- emitFresh "_array_generate_index_init_" LTVoid
    (LStoreRaw (LLitInt 0 LTInt64) indexSlot LTInt64)
  sealBlock (LBr conditionLabel) conditionLabel
  indexOperand <- emitFresh "array_generate_index_" LTInt64
    (LLoadRaw indexSlot LTInt64)
  inBounds <- emitFresh "array_generate_more_" LTBool
    (LICmpLt indexOperand countOperand)
  sealBlock (LCondBr inBounds bodyLabel doneLabel) bodyLabel
  packedValue <- dispatchClosure functionOperand [indexOperand]
  valueOperand <- unpackClosureWord packedValue elementType
  void $ lowerArrayInitialize "_array_generate_store_" arrayOperand
    indexOperand storage valueOperand
  nextOperand <- emitFresh "array_generate_next_" LTInt64
    (LAdd indexOperand (LLitInt 1 LTInt64))
  _ <- emitFresh "_array_generate_index_step_" LTVoid
    (LStoreRaw nextOperand indexSlot LTInt64)
  sealBlock (LBr conditionLabel) doneLabel

-- | Lower an ANF/let argument, intercepting a locally bound newRef before the
-- ordinary extern call allocates it on the heap.
lowerImmediateArgument :: CLMVar -> CLMExpr -> LowerM LOperand
lowerImmediateArgument (binder, _) argument = do
  allocaSet <- getsS lsAllocaRefs
  case newRefInitializer argument of
    Just initializer -> do
      (op, storage) <- lowerBoundRef binder
        (HSet.member binder allocaSet) initializer
      bindMutableStorage binder (Just storage)
      return op
    Nothing -> case newMutArrayInitializer argument of
      Just (sizeExpression, initializer) -> do
        (op, storage) <- lowerMutableArray sizeExpression initializer
        bindMutableStorage binder (Just storage)
        return op
      Nothing -> do
        op <- lowerExpr argument
        storage <- mutableStorageForExpression argument
        bindMutableStorage binder storage
        return op

newRefInitializer :: CLMExpr -> Maybe CLMExpr
newRefInitializer (CLMAPP (CLMID functionName) [initializer])
  | isNewRefName functionName = Just initializer
newRefInitializer (CLMTYPED value _) = newRefInitializer value
newRefInitializer _ = Nothing

newMutArrayInitializer :: CLMExpr -> Maybe (CLMExpr, CLMExpr)
newMutArrayInitializer (CLMAPP (CLMID functionName) [sizeExpression, initializer])
  | isNewMutArrayName functionName = Just (sizeExpression, initializer)
newMutArrayInitializer (CLMTYPED value _) = newMutArrayInitializer value
newMutArrayInitializer _ = Nothing

lowerStackRef :: CLMExpr -> LowerM (LOperand, MutableStorage)
lowerStackRef initializer = do
  initOp <- lowerExpr initializer
  lowerStackRefValue initOp

lowerStackRefValue :: LOperand -> LowerM (LOperand, MutableStorage)
lowerStackRefValue initOp = do
  let elementType = operandType initOp
  coercedInit <- coerceArg initOp elementType
  refOp <- emitFresh "sref_" LTPtr (LAlloca elementType)
  _ <- emitFresh "_sinit_" LTVoid
    (LStoreRaw coercedInit refOp elementType)
  return (refOp, RefStorage elementType ImmediateElement AcyclicElement)

lowerHeapRef :: CLMExpr -> LowerM (LOperand, MutableStorage)
lowerHeapRef initializer = do
  initOp <- lowerExpr initializer
  ownership <- expressionElementOwnership initializer initOp
  cycleCapability <- expressionCycleCapability initializer initOp
  lowerHeapRefValue ownership cycleCapability initOp

lowerHeapRefValue :: ElementOwnership -> ElementCycleCapability -> LOperand
                  -> LowerM (LOperand, MutableStorage)
lowerHeapRefValue ownership cycleCapability initOp = do
  initialWord <- packStorageWord initOp
  layoutId <- referenceLayoutId ownership cycleCapability
  refOp <- emitFresh "href_" LTPtr (LAllocInline layoutId 1)
  _ <- emitFresh "_href_init_" LTVoid (LStore initialWord refOp 0)
  return (refOp, RefStorage (operandType initOp) ownership cycleCapability)

lowerBoundRef :: Name -> Bool -> CLMExpr -> LowerM (LOperand, MutableStorage)
lowerBoundRef binder preferStack initializer = do
  initOp <- lowerExpr initializer
  ownership <- expressionElementOwnership initializer initOp
  if preferStack && operandType initOp /= LTPtr
    then lowerStackRefValue initOp
    else do
      when preferStack $ modifyS $ \state -> state
        { lsHeapRefs = HSet.insert binder (lsHeapRefs state) }
      cycleCapability <- expressionCycleCapability initializer initOp
      lowerHeapRefValue ownership cycleCapability initOp

lowerRefRead :: CLMExpr -> LOperand -> MutableStorage -> LowerM LOperand
lowerRefRead refExpression refOperand storage = do
  let elementType = mutableStorageType storage
  stackAllocated <- isStackRefExpression refExpression
  if stackAllocated
    then emitFresh "refval_" elementType
      (LLoadRaw refOperand elementType)
    else case mutableStorageOwnership storage of
      ImmediateElement -> do
        raw <- emitFresh "refword_" LTInt64
          (LLoad refOperand 0 LTInt64)
        unpackStorageWord raw elementType
      _ -> do
        raw <- emitFresh "refowned_word_" LTInt64
          (LLoadOwned refOperand 0)
        unpackStorageWord raw elementType

lowerRefWrite :: CLMExpr -> LOperand -> MutableStorage -> LOperand
              -> LowerM LOperand
lowerRefWrite refExpression refOperand storage value = do
  stackAllocated <- isStackRefExpression refExpression
  if stackAllocated
    then emitFresh "_wref_" LTVoid
      (LStoreRaw value refOperand (operandType value))
    else do
      storedValue <- packStorageWord value
      emitFresh "_wref_" LTVoid $ if
          mutableStorageOwnership storage /= ImmediateElement
        then LReplaceField storedValue refOperand 0
        else LStore storedValue refOperand 0

lowerMutableArray :: CLMExpr -> CLMExpr
                  -> LowerM (LOperand, MutableStorage)
lowerMutableArray sizeExpression initializer = do
  sizeOp <- lowerExpr sizeExpression >>= (`coerceArg` LTInt64)
  initOp <- lowerExpr initializer
  let elementType = operandType initOp
  when (elementType == LTVoid) $
    throwL "cannot allocate mutable storage for a void element"
  initialWord <- packStorageWord initOp
  ownership <- expressionElementOwnership initializer initOp
  cycleCapability <- expressionCycleCapability initializer initOp
  layoutId <- mutableArrayLayoutId ownership cycleCapability
  arrayOp <- emitFresh "marr_" LTPtr (LCall "tlm_mutarray_alloc"
    [ LLitInt (fromIntegral layoutId) LTInt32
    , sizeOp
    , initialWord
    , LLitInt (fromIntegral (typeSize elementType)) LTInt64
    ] LTPtr)
  return (arrayOp, ArrayStorage elementType ownership cycleCapability)

bindMutableStorage :: Name -> Maybe MutableStorage -> LowerM ()
bindMutableStorage _ Nothing = return ()
bindMutableStorage name (Just storage) = modifyS $ \state -> state
  { lsMutableEnv = Map.insert name storage (lsMutableEnv state) }

isStackRefExpression :: CLMExpr -> LowerM Bool
isStackRefExpression expression = case simpleVariable expression of
  Nothing -> return False
  Just name -> getsS $ \state ->
    HSet.member name (lsAllocaRefs state)
      && not (HSet.member name (lsHeapRefs state))

mutableStorageForExpression :: CLMExpr -> LowerM (Maybe MutableStorage)
mutableStorageForExpression expression = case expression of
  CLMID name -> do
    localStorage <- getsS (Map.lookup name . lsMutableEnv)
    case localStorage of
      Just storage -> return (Just storage)
      Nothing -> getsS (maybe Nothing snd . Map.lookup name . lsMutableFunctions)
  CLMAPP (CLMID functionName) _ ->
    getsS (maybe Nothing snd . Map.lookup functionName . lsMutableFunctions)
  CLMTYPED value valueType -> do
    annotated <- contiguousStorageForType valueType
    case annotated of
      Just storage -> return (Just storage)
      Nothing -> mutableStorageForExpression value
  CLMARRAY (firstValue:_) -> do
    elementType <- expressionValueStorage firstValue
    case elementType of
      Nothing -> return Nothing
      Just valueType -> do
        ownership <- expressionElementOwnership firstValue
          (LVar "_element_probe" valueType)
        cycleCapability <- expressionCycleCapability firstValue
          (LVar "_element_probe" valueType)
        return (Just (ArrayStorage valueType ownership cycleCapability))
  _ -> return Nothing

contiguousStorageForType :: CLMExpr -> LowerM (Maybe MutableStorage)
contiguousStorageForType valueType = do
  externMap <- getsS lsExternMap
  let containerNames =
        [ containerName
        | info <- Map.elems externMap
        , EKContiguous _ containerName <- [eiKind info]
        ]
      elementTypes =
        [ elementType
        | containerName <- containerNames
        , Just elementType <- [containerElementType containerName valueType]
        ]
  case elementTypes of
    elementType:_ -> Just <$> storageForCLMType ArrayStorage elementType
    [] -> return Nothing

expressionValueStorage :: CLMExpr -> LowerM (Maybe LType)
expressionValueStorage expression = case expression of
  CLMLIT (LInt _) -> return (Just LTInt64)
  CLMLIT (LFloat _) -> return (Just LTFloat64)
  CLMLIT (LChar _) -> return (Just LTChar)
  CLMLIT (LString _) -> return (Just LTPtr)
  CLMLIT (LInt8 _) -> return (Just LTInt8)
  CLMLIT (LInt16 _) -> return (Just LTInt16)
  CLMLIT (LInt32 _) -> return (Just LTInt32)
  CLMLIT (LInt64 _) -> return (Just LTInt64)
  CLMLIT (LWord8 _) -> return (Just LTWord8)
  CLMLIT (LWord16 _) -> return (Just LTWord16)
  CLMLIT (LWord32 _) -> return (Just LTWord32)
  CLMLIT (LWord64 _) -> return (Just LTWord64)
  CLMLIT (LFloat32 _) -> return (Just LTFloat32)
  CLMID name -> getsS (fmap operandType . Map.lookup name . lsEnv)
  CLMTYPED _ valueType -> Just <$> clmValueStorage valueType
  CLMCON _ _ -> return (Just LTPtr)
  CLMTUPLE _ -> return (Just LTPtr)
  CLMLAM _ -> return (Just LTPtr)
  CLMARRAY _ -> return (Just LTPtr)
  CLMVECTOR _ -> return (Just LTPtr)
  _ -> return Nothing

mutableElementStorage
  :: (LType -> ElementOwnership -> ElementCycleCapability -> MutableStorage)
  -> CLMExpr
  -> LType
  -> LowerM MutableStorage
mutableElementStorage expectedFamily expression fallback = do
  storage <- mutableStorageForExpression expression
  let fallbackStorage = expectedFamily fallback (fallbackElementOwnership fallback)
        (fallbackCycleCapability fallback)
  case (fallbackStorage, storage) of
    (RefStorage _ _ _, Just found@RefStorage{}) -> return found
    (ArrayStorage _ _ _, Just found@ArrayStorage{}) -> return found
    (RefStorage _ _ _, Just ArrayStorage{}) ->
      throwL "mutable-array storage used as a mutable reference"
    (ArrayStorage _ _ _, Just RefStorage{}) ->
      throwL "mutable-reference storage used as a mutable array"
    (_, Nothing) -> return fallbackStorage

mutableStorageType :: MutableStorage -> LType
mutableStorageType (RefStorage elementType _ _) = elementType
mutableStorageType (ArrayStorage elementType _ _) = elementType

mutableStorageOwnership :: MutableStorage -> ElementOwnership
mutableStorageOwnership (RefStorage _ ownership _) = ownership
mutableStorageOwnership (ArrayStorage _ ownership _) = ownership

mutableStorageCycleCapability :: MutableStorage -> ElementCycleCapability
mutableStorageCycleCapability (RefStorage _ _ capability) = capability
mutableStorageCycleCapability (ArrayStorage _ _ capability) = capability

fallbackElementOwnership :: LType -> ElementOwnership
fallbackElementOwnership LTPtr = CheckedElement
fallbackElementOwnership _ = ImmediateElement

fallbackCycleCapability :: LType -> ElementCycleCapability
fallbackCycleCapability LTPtr = CycleCapableElement
fallbackCycleCapability _ = AcyclicElement

combineElementOwnership :: ElementOwnership -> ElementOwnership
                        -> ElementOwnership
combineElementOwnership CheckedElement _ = CheckedElement
combineElementOwnership _ CheckedElement = CheckedElement
combineElementOwnership StrongElement _ = StrongElement
combineElementOwnership _ StrongElement = StrongElement
combineElementOwnership _ _ = ImmediateElement

combineCycleCapability
  :: ElementCycleCapability
  -> ElementCycleCapability
  -> ElementCycleCapability
combineCycleCapability CycleCapableElement _ = CycleCapableElement
combineCycleCapability _ CycleCapableElement = CycleCapableElement
combineCycleCapability _ _ = AcyclicElement

storageForCLMType
  :: (LType -> ElementOwnership -> ElementCycleCapability -> MutableStorage)
  -> CLMExpr
  -> LowerM MutableStorage
storageForCLMType family valueType = do
  typeStorage <- getsS lsTypeStorage
  typeOwnership <- getsS lsTypeOwnership
  let elementType = clmBinderTypeToLType typeStorage valueType
      ownership
        | elementType /= LTPtr = ImmediateElement
        | otherwise = clmTypeElementOwnership typeOwnership valueType
  acyclicNames <- getsS lsAcyclicTypes
  let capability
        | elementType /= LTPtr = AcyclicElement
        | acyclicCLMType acyclicNames valueType = AcyclicElement
        | otherwise = CycleCapableElement
  return (family elementType ownership capability)
  where
    acyclicCLMType names expression = case expression of
      CLMID typeName -> HSet.member typeName names
      CLMTYPED _ nestedType -> acyclicCLMType names nestedType
      CLMAPP (CLMID typeName) arguments -> HSet.member typeName names
        && all (acyclicCLMType names) arguments
      _ -> False

clmTypeElementOwnership :: TypeOwnershipMap -> CLMExpr -> ElementOwnership
clmTypeElementOwnership ownerships valueType = case valueType of
  CLMID typeName -> Map.lookupDefault unknown typeName ownerships
    where
      unknown = case typeName of
        first:_ | isLower first || take 2 typeName == "#$" -> CheckedElement
        _ -> StrongElement
  CLMTYPED _ nestedType -> clmTypeElementOwnership ownerships nestedType
  CLMAPP (CLMID typeName) _ -> Map.lookupDefault unknown typeName ownerships
    where
      unknown = case typeName of
        first:_ | isLower first || take 2 typeName == "#$" -> CheckedElement
        _ -> StrongElement
  _ -> CheckedElement

expressionElementOwnership :: CLMExpr -> LOperand -> LowerM ElementOwnership
expressionElementOwnership expression operand
  | operandType operand /= LTPtr = return ImmediateElement
expressionElementOwnership expression _ = case expression of
  CLMTYPED _ valueType -> mutableStorageOwnership <$>
    storageForCLMType ArrayStorage valueType
  CLMLIT (LString _) -> do
    ownerships <- getsS lsTypeOwnership
    return (Map.lookupDefault CheckedElement "String" ownerships)
  CLMCON{} -> return StrongElement
  CLMTUPLE{} -> return StrongElement
  CLMLAM{} -> return StrongElement
  CLMARRAY{} -> return StrongElement
  CLMVECTOR{} -> return StrongElement
  _ -> return CheckedElement

expressionCycleCapability
  :: CLMExpr -> LOperand -> LowerM ElementCycleCapability
expressionCycleCapability _ operand
  | operandType operand /= LTPtr = return AcyclicElement
expressionCycleCapability expression _ = do
  acyclicNames <- getsS lsAcyclicTypes
  return $ if provenAcyclic acyclicNames expression
    then AcyclicElement else CycleCapableElement
  where
    provenAcyclic names value = case value of
      CLMTYPED _ valueType -> acyclicType names valueType
      CLMLIT (LString _) -> True
      CLMCON (ConsTag constructorName _) _ -> HSet.member constructorName names
      CLMTUPLE fields -> all (provenAcyclic names . snd) fields
      CLMARRAY values -> all (provenAcyclic names) values
      CLMVECTOR values -> all (provenAcyclic names) values
      _ -> False

    acyclicType names valueType = case valueType of
      CLMID typeName -> HSet.member typeName names
      CLMTYPED _ nestedType -> acyclicType names nestedType
      CLMAPP (CLMID typeName) arguments -> HSet.member typeName names
        && all (acyclicType names) arguments
      _ -> False

expressionArrayStorage :: CLMExpr -> LOperand -> LowerM MutableStorage
expressionArrayStorage expression operand = do
  ownership <- expressionElementOwnership expression operand
  capability <- expressionCycleCapability expression operand
  return (ArrayStorage (operandType operand) ownership capability)

lowerArrayRead :: Name -> LOperand -> LOperand -> MutableStorage
               -> LowerM LOperand
lowerArrayRead prefix array index storage = case mutableStorageOwnership storage of
  StrongElement -> emitFresh prefix LTPtr
    (LCall "tlm_array_get_owned_known" [array, index] LTPtr)
  CheckedElement -> emitFresh prefix LTPtr
    (LCall "tlm_array_get_owned" [array, index] LTPtr)
  ImmediateElement -> emitFresh prefix elementType
    (LGepLoad array index elementType)
  where
    elementType = mutableStorageType storage

lowerArrayWrite :: Name -> LOperand -> LOperand -> MutableStorage -> LOperand
                -> LowerM LOperand
lowerArrayWrite prefix array index storage value =
  case mutableStorageOwnership storage of
    StrongElement -> owned $ case mutableStorageCycleCapability storage of
      AcyclicElement -> "tlm_array_replace_acyclic_known"
      CycleCapableElement -> "tlm_array_replace_known"
    CheckedElement -> owned "tlm_array_replace"
    ImmediateElement -> emitFresh prefix LTVoid
      (LGepStore value array index (mutableStorageType storage))
  where
    owned functionName = do
      storedValue <- packStorageWord value
      emitFresh prefix LTVoid
        (LCall functionName [array, index, storedValue] LTVoid)

lowerArrayInitialize :: Name -> LOperand -> LOperand -> MutableStorage
                     -> LOperand -> LowerM LOperand
lowerArrayInitialize prefix array index storage value =
  case mutableStorageOwnership storage of
    StrongElement -> owned "tlm_array_initialize_known"
    CheckedElement -> owned "tlm_array_replace"
    ImmediateElement -> emitFresh prefix LTVoid
      (LGepStore value array index (mutableStorageType storage))
  where
    owned functionName = do
      storedValue <- packStorageWord value
      emitFresh prefix LTVoid
        (LCall functionName [array, index, storedValue] LTVoid)

-- | Pack one provider-selected scalar storage value into the runtime's
-- transport word without changing its bits. The element width is carried
-- separately, so narrow array storage remains compact.
packStorageWord :: LOperand -> LowerM LOperand
packStorageWord operand = case operandType operand of
  LTInt64 -> return operand
  LTWord64 -> return operand
  LTPtr -> emitFresh "storage_ptr_" LTInt64 (LPtrToInt operand LTInt64)
  LTFunPtr _ _ -> emitFresh "storage_fn_" LTInt64
    (LPtrToInt operand LTInt64)
  LTFloat64 -> emitFresh "storage_f64_" LTInt64
    (LBitcast operand LTInt64)
  LTFloat32 -> do
    bits <- emitFresh "storage_f32_bits_" LTInt32
      (LBitcast operand LTInt32)
    emitFresh "storage_f32_" LTInt64 (LZext bits LTInt64)
  LTBool -> emitFresh "storage_bool_" LTInt64 (LZext operand LTInt64)
  LTChar -> emitFresh "storage_char_" LTInt64 (LZext operand LTInt64)
  LTInt32 -> emitFresh "storage_i32_" LTInt64 (LZext operand LTInt64)
  LTInt16 -> emitFresh "storage_i16_" LTInt64 (LZext operand LTInt64)
  LTInt8 -> emitFresh "storage_i8_" LTInt64 (LZext operand LTInt64)
  LTWord32 -> emitFresh "storage_u32_" LTInt64 (LZext operand LTInt64)
  LTWord16 -> emitFresh "storage_u16_" LTInt64 (LZext operand LTInt64)
  LTWord8 -> emitFresh "storage_u8_" LTInt64 (LZext operand LTInt64)
  LTVoid -> return (LLitInt 0 LTInt64)

-- | Restore the uniform closure ABI word to the provider-selected value type.
-- Float32 closure values intentionally travel as widened Float64 values; this
-- mirrors 'adaptClosureArgument' and 'packClosureResult'.
unpackClosureWord :: LOperand -> LType -> LowerM LOperand
unpackClosureWord word targetType = case targetType of
  LTInt64 -> return word
  LTWord64 -> emitFresh "closure_u64_" LTWord64 (LCopy word)
  LTPtr -> emitFresh "closure_ptr_" LTPtr (LIntToPtr word)
  LTFunPtr parameters result -> emitFresh "closure_fn_"
    (LTFunPtr parameters result) (LIntToPtr word)
  LTFloat64 -> emitFresh "closure_f64_" LTFloat64
    (LBitcast word LTFloat64)
  LTFloat32 -> do
    wide <- emitFresh "closure_f64_" LTFloat64 (LBitcast word LTFloat64)
    emitFresh "closure_f32_" LTFloat32 (LFPTrunc wide LTFloat32)
  LTBool -> emitFresh "closure_bool_" LTBool (LTrunc word LTBool)
  LTChar -> emitFresh "closure_char_" LTChar (LTrunc word LTChar)
  LTInt32 -> emitFresh "closure_i32_" LTInt32 (LTrunc word LTInt32)
  LTInt16 -> emitFresh "closure_i16_" LTInt16 (LTrunc word LTInt16)
  LTInt8 -> emitFresh "closure_i8_" LTInt8 (LTrunc word LTInt8)
  LTWord32 -> emitFresh "closure_u32_" LTWord32 (LTrunc word LTWord32)
  LTWord16 -> emitFresh "closure_u16_" LTWord16 (LTrunc word LTWord16)
  LTWord8 -> emitFresh "closure_u8_" LTWord8 (LTrunc word LTWord8)
  LTVoid -> return LLitNull

unpackStorageWord :: LOperand -> LType -> LowerM LOperand
unpackStorageWord word targetType = case targetType of
  LTFloat32 -> do
    bits <- emitFresh "storage_f32_bits_" LTInt32 (LTrunc word LTInt32)
    emitFresh "storage_f32_value_" LTFloat32 (LBitcast bits LTFloat32)
  _ -> unpackClosureWord word targetType

-- ============================================================================
-- Pattern check lowering
-- ============================================================================

lowerPatternChecks :: [CLMPatternCheck] -> LowerM LOperand
lowerPatternChecks []  = return $ LLitBool True
lowerPatternChecks [c] = lowerOneCheck c
lowerPatternChecks (c:cs) = do
  first <- lowerOneCheck c
  rest  <- lowerPatternChecks cs
  emitFresh "chk_" LTBool (LAnd first rest)

lowerOneCheck :: CLMPatternCheck -> LowerM LOperand
lowerOneCheck (CLMCheckTag (ConsTag consName tagVal) scrutExpr) = do
  scrut <- lowerExpr scrutExpr
  case operandType scrut of
    -- Bool is unboxed i1: True=tag0 maps to i1=1, False=tag1 maps to i1=0
    LTBool ->
      if tagVal == 0  -- True constructor
        then return scrut
        else emitFresh "not_" LTBool (LXor scrut (LLitBool True))
    -- Normal ADT: check nullary-as-null before accessing tag
    _ -> do
      nullSet <- getsS lsNullaryAsNull
      scrutPtr <- coerceArg scrut LTPtr
      if HSet.member consName nullSet
        then
          -- Phase N3: This tag is represented as null — check with icmp eq null
          emitFresh "eq_" LTBool (LIsNull scrutPtr)
        else do
          -- Non-null tag: need null guard if ANY nullary tag exists in the set
          -- to prevent LGetTag on null values that could reach here
          if HSet.null nullSet
            then emitFresh "tag_eq_" LTBool (LTagEquals tagVal scrutPtr)
            else do
              -- A semantic tag predicate needs a non-null object header. Keep
              -- the guard explicit so the provider can lower the safe branch
              -- to one or more direct physical-layout comparisons.
              isNotNull <- emitFresh "nn_" LTBool (LIsNotNull scrutPtr)
              safeLabel <- freshBlock "safe_tag_"
              nullTagLabel <- freshBlock "null_tag_"
              mergeLabel <- freshBlock "tag_merge_"
              sealBlock (LCondBr isNotNull safeLabel nullTagLabel) safeLabel
              matches <- emitFresh "tag_eq_" LTBool
                (LTagEquals tagVal scrutPtr)
              sealBlock (LBr mergeLabel) nullTagLabel
              sealBlock (LBr mergeLabel) mergeLabel
              emitFresh "tag_phi_" LTBool
                (LPhi [(matches, safeLabel), (LLitBool False, nullTagLabel)] LTBool)

lowerOneCheck (CLMCheckLit lit scrutExpr) = do
  scrut <- lowerExpr scrutExpr
  litOp <- lowerExpr (CLMLIT lit)
  externMap <- getsS lsExternMap
  case litTypeName lit of
    Just typeName ->
      let operationName = unProviderOperationId
            (literalEqualityOperationId (SemanticTypeId typeName))
      in case Map.lookup operationName externMap of
          Just info
            | [leftType, rightType] <- eiParamTypes info
            , Just buildOperation <- resolveExtern externMap operationName -> do
                left <- coerceArg scrut leftType
                right <- coerceArg litOp rightType
                emitFresh "literal_eq_" (eiRetType info)
                  (buildOperation [left, right])
          _ -> lowerPrimitiveLiteralEquality typeName scrut litOp
    Nothing -> lowerPrimitiveLiteralEquality "<unknown>" scrut litOp
  where
    lowerPrimitiveLiteralEquality typeName scrut litOp = do
      let literalType = operandType litOp
      comparable <- coerceArg scrut literalType
      if operandType comparable /= literalType
        then throwL ("literal pattern for " ++ typeName
          ++ " has no declarative equality operation and incompatible "
          ++ "storage operands " ++ show (operandType scrut) ++ " and "
          ++ show literalType)
        else if isFloatType literalType
          then emitFresh "eq_" LTBool (LFCmpEq comparable litOp)
          else emitFresh "eq_" LTBool (LICmpEq comparable litOp)

-- ============================================================================
-- Function lowering
-- ============================================================================

-- | Lower a named CLMLam to LFunctions + any generated globals.
-- Returns a list of functions (main + any lambda-lifted helpers) and globals.
-- The ExternMap provides declarative extern specs from Native.tl.
lowerFunction :: TypeStorageMap -> Name -> CLMLam
              -> HashMap Name (Name, [LType], LType)
              -> ExternMap
              -> HSet.HashSet Name   -- ^ Constructor names represented as null (from compilation plan)
              -> HashMap Name (Int, Int)  -- ^ Phase N8: className -> (tag, fieldCount)
              -> IO (Either LowerError ([LFunction], [LGlobal]))
lowerFunction typeStorage = lowerFunctionWithEscapes typeStorage Map.empty

lowerFunctionWithEscapes
              :: TypeStorageMap
              -> NonEscapingParams
              -> Name
              -> CLMLam
              -> HashMap Name (Name, [LType], LType)
              -> ExternMap
              -> HSet.HashSet Name
              -> HashMap Name (Int, Int)
              -> IO (Either LowerError ([LFunction], [LGlobal]))
lowerFunctionWithEscapes typeStorage nonEscapingParams =
  lowerFunctionWithStorage typeStorage nonEscapingParams Map.empty

lowerFunctionWithStorage
              :: TypeStorageMap
              -> NonEscapingParams
              -> MutableFunctionStorage
              -> Name
              -> CLMLam
              -> HashMap Name (Name, [LType], LType)
              -> ExternMap
              -> HSet.HashSet Name
              -> HashMap Name (Int, Int)
              -> IO (Either LowerError ([LFunction], [LGlobal]))
lowerFunctionWithStorage typeStorage nonEscapingParams mutableFunctions name clmLam funcMap extMap
    nullaryTags classMeta = lowerFunctionWithLayouts typeStorage nonEscapingParams
      mutableFunctions emptyObjectLayoutIds name clmLam funcMap extMap
      nullaryTags classMeta

lowerFunctionWithLayouts
              :: TypeStorageMap
              -> NonEscapingParams
              -> MutableFunctionStorage
              -> ObjectLayoutIds
              -> Name
              -> CLMLam
              -> HashMap Name (Name, [LType], LType)
              -> ExternMap
              -> HSet.HashSet Name
              -> HashMap Name (Int, Int)
              -> IO (Either LowerError ([LFunction], [LGlobal]))
lowerFunctionWithLayouts typeStorage nonEscapingParams mutableFunctions objectLayouts
    = lowerFunctionWithOwnershipLayouts typeStorage
        (Map.map defaultElementOwnership typeStorage)
        HSet.empty
        nonEscapingParams mutableFunctions objectLayouts

lowerFunctionWithOwnershipLayouts
              :: TypeStorageMap
              -> TypeOwnershipMap
              -> AcyclicTypeNames
              -> NonEscapingParams
              -> MutableFunctionStorage
              -> ObjectLayoutIds
              -> Name
              -> CLMLam
              -> HashMap Name (Name, [LType], LType)
              -> ExternMap
              -> HSet.HashSet Name
              -> HashMap Name (Int, Int)
              -> IO (Either LowerError ([LFunction], [LGlobal]))
lowerFunctionWithOwnershipLayouts typeStorage typeOwnership acyclicTypes
    nonEscapingParams
    mutableFunctions objectLayouts
    name clmLam funcMap extMap nullaryTags classMeta = do
  case Map.lookup name funcMap of
    Nothing -> return $ Left $ LowerError
      ("missing checked runtime signature for function '" ++ name ++ "'")
    Just (_, paramTypes, retTy)
      | length paramTypes /= length vars -> return $ Left $ LowerError
          ("runtime signature arity mismatch for function '" ++ name
            ++ "': signature=" ++ show (length paramTypes)
            ++ ", core=" ++ show (length vars))
      | otherwise -> lowerChecked paramTypes retTy
  where
    llvmName = "tulam_" ++ sanitizeName name
    vars = clmLamParams clmLam

    lowerChecked paramTypes retTy = do
      let params = zipWith (\(n, _) ty -> (sanitizeName n, ty)) vars paramTypes
          initEnv = Map.fromList [(n, LVar (sanitizeName n) ty) | (n, ty) <- params]
          parameterStorage = case Map.lookup name mutableFunctions of
            Just (entries, _) -> entries ++ repeat Nothing
            Nothing -> repeat Nothing
          initMutableEnv = Map.fromList
            [ (variableName, storage)
            | ((variableName, _), Just storage) <- zip vars parameterStorage
            ]
      -- Phase N1: Analyze which Ref variables can be stack-allocated
          clmBody = case clmLam of
                      CLMLam _ body -> body
                      CLMLamCases _ cases -> CLMPROG cases
          allocaRefs = analyzeNonEscapingRefs nonEscapingParams clmBody
      -- Phase N5: Compute whole-body variable use counts for last-use deallocation
          bodyUseCounts = countVarUses clmBody
          funcParamNames = HSet.fromList (map fst vars)
          initState = emptyLowerState
            { lsEnv = initEnv
            , lsFuncMap = funcMap
            , lsExternMap = extMap
            , lsCurrentBlock = "entry"
            , lsGlobalPrefix = sanitizeName name ++ "_"
            , lsNullaryAsNull = nullaryTags
            , lsAllocaRefs = allocaRefs
            , lsHeapRefs = HSet.empty
            , lsBodyUseCounts = bodyUseCounts
            , lsFuncParams = funcParamNames
            , lsClassMeta = classMeta
            , lsMutableEnv = initMutableEnv
            , lsMutableFunctions = mutableFunctions
            , lsTypeStorage = typeStorage
            , lsTypeOwnership = typeOwnership
            , lsAcyclicTypes = acyclicTypes
            , lsObjectLayouts = objectLayouts
            }
      result <- runLowerM initState $ case clmLam of
        CLMLam _vars body -> do
          resultOp <- lowerExpr body
          finalOp <- if retTy == LTVoid || operandType resultOp == LTVoid
                      then return resultOp
                      else coerceArg resultOp retTy
          st <- getS
          let instrs = reverse (lsCurrentInstrs st)
              (instrs', terminator) = optimizeTailCall instrs finalOp retTy
              finalBlock = LBlock (lsCurrentBlock st) instrs' terminator
              allBlocks = optimizeTailCalls (reverse (finalBlock : lsBlocks st))
          return (allBlocks, reverse (lsGlobals st))

        CLMLamCases _vars cases -> lowerCaseChain cases retTy

      case result of
        Left err -> return (Left err)
        Right ((blocks, globals), finalSt) ->
          let attrs = computeFuncAttrs blocks
              mainFunc = LFunction llvmName params retTy blocks False attrs
              lifted = lsLiftedFuncs finalSt
          in return $ Right (mainFunc : lifted, globals)

-- | Try to extract a simple tag-switch pattern from case arms.
-- Returns (scrutinee name, [((tag, consName), body)], Maybe defaultBody) if all arms
-- are single CLMCheckTag checks on the same CLMID scrutinee.
extractTagSwitch :: [CLMExpr] -> Maybe (Name, [((Int, Name), CLMExpr)], Maybe CLMExpr)
extractTagSwitch cases = go cases [] Nothing
  where
    go [] tagBodies defBody = case tagBodies of
      [] -> Nothing
      _  -> Just (scrutName (head tagBodies), map snd (reverse tagBodies), defBody)
    go (CLMCASE [] body : rest) tagBodies _ =
      -- Default arm (no checks) — must be last or near-last
      go rest tagBodies (Just body)
    go (CLMCASE [CLMCheckTag (ConsTag cn tag) (CLMID scrut)] body : rest) tagBodies defBody =
      case tagBodies of
        [] -> go rest ((scrut, ((tag, cn), body)) : tagBodies) defBody
        ((s, _) : _) | s == scrut -> go rest ((scrut, ((tag, cn), body)) : tagBodies) defBody
        _ -> Nothing  -- different scrutinees
    go _ _ _ = Nothing  -- non-simple pattern

    scrutName (n, _) = n

-- | Lower a chain of CLMCASE alternatives into a linear check chain.
lowerCaseChain :: [CLMExpr] -> LType -> LowerM ([LBlock], [LGlobal])
lowerCaseChain cases retTy' =
  -- Try switch optimization first (skip for boolean scrutinees — they're unboxed i1)
  case extractTagSwitch cases of
    Just (scrutName, tagCases, mDefault) -> do
      mOp <- lookupVar scrutName
      let isBool = maybe False (\op -> operandType op == LTBool) mOp
      if isBool
        then lowerCaseChainLinear cases retTy'
        else lowerTagSwitchRet scrutName tagCases mDefault retTy' cases
    Nothing -> lowerCaseChainLinear cases retTy'

-- | Switch-based case chain (return version: each arm returns).
lowerTagSwitchRet :: Name -> [((Int, Name), CLMExpr)] -> Maybe CLMExpr -> LType -> [CLMExpr] -> LowerM ([LBlock], [LGlobal])
lowerTagSwitchRet scrutName tagCases mDefault retTy' originalCases = do
  -- Lower the scrutinee
  mScrutOp <- lookupVar scrutName
  scrutOp <- case mScrutOp of
    Just op -> return op
    Nothing -> throwL $ "switch: unbound scrutinee " ++ scrutName
  scrutPtr <- coerceArg scrutOp LTPtr

  -- Generate body labels
  bodyLabels <- forM (zip [0..] tagCases) $ \(i, _) ->
    freshBlock ("sw_body_" ++ show (i :: Int) ++ "_")
  defLabel <- freshBlock "sw_default_"
  failLabel <- freshBlock "match_fail_"

  -- When there's no default body, the switch default goes directly to the
  -- failure block. The failure block will be emitted on `defLabel` (the current
  -- block after all case bodies), so use that as the default target.
  let defTarget = case mDefault of { Just _ -> defLabel; Nothing -> defLabel }

  -- Phase N3: Null guard — if any case matches a nullary-as-null constructor,
  -- emit null check before LGetTag (which would segfault on null).
  nullSet <- getsS lsNullaryAsNull
  let nullCases = [(tag, lbl) | (((tag, cn), _), lbl) <- zip tagCases bodyLabels
                               , HSet.member cn nullSet]
  case nullCases of
    [] -> do
      -- No nullary-as-null tags: emit LGetTag + switch directly
      tagOp <- emitFresh "sw_tag_" LTInt16 (LGetTag scrutPtr)
      let switchCases = [ (fromIntegral tag, lbl) | (((tag, _), _), lbl) <- zip tagCases bodyLabels ]
      sealBlock (LSwitch tagOp defTarget switchCases) (head bodyLabels)
    ((nullTag, nullLabel):_) -> do
      -- Emit: if (scrut == null) goto nullBody else goto tagSwitch
      isNull <- emitFresh "isnull_" LTBool (LIsNull scrutPtr)
      tagSwitchLabel <- freshBlock "swtag_"
      sealBlock (LCondBr isNull nullLabel tagSwitchLabel) tagSwitchLabel
      -- Now emit the tag switch for non-null cases
      tagOp <- emitFresh "sw_tag_" LTInt16 (LGetTag scrutPtr)
      let switchCases = [ (fromIntegral tag, lbl) | (((tag, cn), _), lbl) <- zip tagCases bodyLabels
                                                   , not (HSet.member cn nullSet) ]
      sealBlock (LSwitch tagOp defTarget switchCases) (head bodyLabels)

  -- Emit each body
  let nextTargets = tail bodyLabels ++ [defLabel]
  forM_ (zip3 tagCases bodyLabels nextTargets) $ \(((_tag, _cn), body), _bodyLabel, nextLabel) -> do
    savedEnv <- getsS lsEnv
    resultOp <- lowerExpr body
    coercedOp <- coerceArg resultOp retTy'
    modifyS $ \s -> s { lsEnv = savedEnv }
    sealBlock (LRet coercedOp) nextLabel

  -- Default body or failure
  case mDefault of
    Just defBody -> do
      savedEnv <- getsS lsEnv
      resultOp <- lowerExpr defBody
      coercedOp <- coerceArg resultOp retTy'
      modifyS $ \s -> s { lsEnv = savedEnv }
      sealBlock (LRet coercedOp) failLabel
    Nothing -> return ()

  -- Failure block
  errStr <- getOrCreateCString "pattern match failure"
  _ <- emitFresh "_err_" LTVoid
    (LCall "tlm_error" [LLitCString errStr "pattern match failure"] LTVoid)
  st <- getS
  let failBlock = LBlock (lsCurrentBlock st)
                    (reverse (lsCurrentInstrs st))
                    LUnreachable
      allBlocks = reverse (failBlock : lsBlocks st)
  return (allBlocks, reverse (lsGlobals st))

-- | Linear case chain fallback (original implementation).
lowerCaseChainLinear :: [CLMExpr] -> LType -> LowerM ([LBlock], [LGlobal])
lowerCaseChainLinear cases retTy' = do
  -- Generate labels for each case
  labels <- forM (zip [0..] cases) $ \(i, _) -> do
    chk  <- freshBlock ("case" ++ show (i :: Int) ++ "_check_")
    body <- freshBlock ("case" ++ show (i :: Int) ++ "_body_")
    return (chk, body)

  failLabel <- freshBlock "match_fail_"

  -- Branch from entry to first case check
  let firstCheck = fst (head labels)
  sealBlock (LBr firstCheck) firstCheck

  -- For each case: check guards → body or next
  -- IMPORTANT: save/restore env to prevent nested matches from clobbering bindings.
  let nextChecks = map fst (tail labels) ++ [failLabel]
  forM_ (zip3 cases labels nextChecks) $ \(caseExpr, (_chkLabel, bodyLabel), nextCheck) -> do
    savedEnv <- getsS lsEnv
    case caseExpr of
      CLMCASE checks body -> do
        if null checks
          then sealBlock (LBr bodyLabel) bodyLabel
          else do
            cond <- lowerPatternChecks checks
            sealBlock (LCondBr cond bodyLabel nextCheck) bodyLabel
        resultOp <- lowerExpr body
        coercedOp <- coerceArg resultOp retTy'
        modifyS $ \s -> s { lsEnv = savedEnv }
        sealBlock (LRet coercedOp) nextCheck
      _ -> do
        resultOp <- lowerExpr caseExpr
        coercedOp <- coerceArg resultOp retTy'
        modifyS $ \s -> s { lsEnv = savedEnv }
        sealBlock (LRet coercedOp) nextCheck

  -- Failure block
  errStr <- getOrCreateCString "pattern match failure"
  _ <- emitFresh "_err_" LTVoid
    (LCall "tlm_error" [LLitCString errStr "pattern match failure"] LTVoid)
  st <- getS
  let failBlock = LBlock (lsCurrentBlock st)
                    (reverse (lsCurrentInstrs st))
                    LUnreachable
      allBlocks = reverse (failBlock : lsBlocks st)
  return (allBlocks, reverse (lsGlobals st))

-- | Lower an inline case chain (from immediately-applied CLMLamCases).
-- Unlike lowerCaseChain (which uses LRet for each branch), this produces
-- a phi node to merge results — for use inside expressions.
--
-- Uses trampoline blocks to handle mixed-type results: each case body
-- branches to its own trampoline block where type coercion happens,
-- then all trampolines branch to the merge block with uniform types.
lowerCaseExprChain :: [CLMExpr] -> LowerM LOperand
lowerCaseExprChain [] = return LLitNull
lowerCaseExprChain cases =
  -- Try switch optimization first
  case extractTagSwitch cases of
    Just (scrutName, tagCases, mDefault) -> do
      mOp <- lookupVar scrutName
      let isBool = maybe False (\op -> operandType op == LTBool) mOp
      if isBool
        then lowerCaseExprChainLinear cases
        else lowerTagSwitchExpr scrutName tagCases mDefault cases
    Nothing -> lowerCaseExprChainLinear cases

-- | Switch-based case chain (expression version: produces phi).
lowerTagSwitchExpr :: Name -> [((Int, Name), CLMExpr)] -> Maybe CLMExpr -> [CLMExpr] -> LowerM LOperand
lowerTagSwitchExpr scrutName tagCases mDefault originalCases = do
  mergeLabel <- freshBlock "sw_merge_"
  failLabel  <- freshBlock "sw_fail_"

  -- Lower scrutinee
  mScrutOp <- lookupVar scrutName
  scrutOp <- case mScrutOp of
    Just op -> return op
    Nothing -> throwL $ "switch: unbound scrutinee " ++ scrutName
  scrutPtr <- coerceArg scrutOp LTPtr

  -- Generate body + trampoline labels
  labels <- forM (zip [0..] tagCases) $ \(i, _) -> do
    bd   <- freshBlock ("swb_" ++ show (i :: Int) ++ "_")
    trmp <- freshBlock ("swt_" ++ show (i :: Int) ++ "_")
    return (bd, trmp)
  defLabel <- freshBlock "sw_def_"

  -- Phase N3: Null guard for nullary-as-null constructors
  nullSet <- getsS lsNullaryAsNull
  let nullCases = [(tag, fst lbl) | (((tag, cn), _), lbl) <- zip tagCases labels
                                   , HSet.member cn nullSet]
  case nullCases of
    [] -> do
      tagOp <- emitFresh "sw_tag_" LTInt16 (LGetTag scrutPtr)
      let switchCases = [ (fromIntegral tag, fst lbl) | (((tag, _), _), lbl) <- zip tagCases labels ]
          defTarget = case mDefault of { Just _ -> defLabel; Nothing -> failLabel }
      sealBlock (LSwitch tagOp defTarget switchCases) (fst (head labels))
    ((_, nullLabel):_) -> do
      isNull <- emitFresh "isnull_" LTBool (LIsNull scrutPtr)
      tagSwitchLabel <- freshBlock "swtag_"
      sealBlock (LCondBr isNull nullLabel tagSwitchLabel) tagSwitchLabel
      tagOp <- emitFresh "sw_tag_" LTInt16 (LGetTag scrutPtr)
      let switchCases = [ (fromIntegral tag, fst lbl) | (((tag, cn), _), lbl) <- zip tagCases labels
                                                       , not (HSet.member cn nullSet) ]
          defTarget = case mDefault of { Just _ -> defLabel; Nothing -> failLabel }
      sealBlock (LSwitch tagOp defTarget switchCases) (fst (head labels))

  -- Emit each body → trampoline
  let nextBlocks = map fst (tail labels) ++ [defLabel]
  bodyResults <- forM (zip3 tagCases labels nextBlocks) $
    \(((_tag, _cn), body), (_bdLabel, trmpLabel), nextBlock) -> do
      savedEnv <- getsS lsEnv
      resultOp <- lowerExpr body
      modifyS $ \s -> s { lsEnv = savedEnv }
      sealBlock (LBr trmpLabel) nextBlock
      return (resultOp, trmpLabel)

  -- Default body
  defResult <- case mDefault of
    Just defBody -> do
      defTrmp <- freshBlock "swt_def_"
      savedEnv <- getsS lsEnv
      resultOp <- lowerExpr defBody
      modifyS $ \s -> s { lsEnv = savedEnv }
      sealBlock (LBr defTrmp) failLabel
      return [(resultOp, defTrmp)]
    Nothing -> do
      sealBlock (LBr failLabel) failLabel
      return []

  -- Failure block
  errStr <- getOrCreateCString "pattern match failure"
  _ <- emitFresh "_err_" LTVoid
    (LCall "tlm_error" [LLitCString errStr "pattern match failure"] LTVoid)
  let allResults = bodyResults ++ defResult
      allTrmps = map snd allResults
  sealBlock LUnreachable (head allTrmps)

  -- Determine common type
  let commonTy = case allResults of
        [] -> LTInt64
        _  -> if any (\(op, _) -> operandType op == LTVoid) allResults
              then LTVoid
              else if any (\(op, _) -> operandType op == LTPtr) allResults
              then LTPtr
              else operandType (fst (head allResults))

  -- Process trampolines: coerce, branch to merge
  let nextTrmps = tail allTrmps ++ [mergeLabel]
  coercedResults <- forM (zip allResults nextTrmps) $
    \((resultOp, _trmpLabel), nextTrmp) -> do
      coercedOp <- if commonTy == LTVoid
                   then return resultOp
                   else coerceArg resultOp commonTy
      curBlock <- getsS lsCurrentBlock
      sealBlock (LBr mergeLabel) nextTrmp
      return (coercedOp, curBlock)

  -- Merge with phi
  if commonTy == LTVoid
    then return LLitNull
    else emitFresh "phi_" commonTy (LPhi coercedResults commonTy)

-- | Linear case chain fallback for expressions.
lowerCaseExprChainLinear :: [CLMExpr] -> LowerM LOperand
lowerCaseExprChainLinear cases = do
  mergeLabel <- freshBlock "match_merge_"
  failLabel  <- freshBlock "match_fail_"

  -- Generate labels for each case: check + body + trampoline
  labels <- forM (zip [0..] cases) $ \(i, _) -> do
    chk  <- freshBlock ("mc" ++ show (i :: Int) ++ "_chk_")
    bd   <- freshBlock ("mc" ++ show (i :: Int) ++ "_bd_")
    trmp <- freshBlock ("mc" ++ show (i :: Int) ++ "_trmp_")
    return (chk, bd, trmp)

  -- Branch from current block to first case check
  let firstCheck = (\(c,_,_) -> c) (head labels)
  sealBlock (LBr firstCheck) firstCheck

  -- For each case: check guards → body or next, body → trampoline
  -- IMPORTANT: save/restore env around each case body to prevent
  -- nested pattern matches from clobbering outer scrutinee bindings.
  let nextChecks = map (\(c,_,_) -> c) (tail labels) ++ [failLabel]
  bodyResults <- forM (zip3 cases labels nextChecks) $
    \(caseExpr, (_chkLabel, bodyLabel, trmpLabel), nextCheck) -> do
    savedEnv <- getsS lsEnv
    case caseExpr of
      CLMCASE checks caseBody -> do
        if null checks
          then sealBlock (LBr bodyLabel) bodyLabel
          else do
            cond <- lowerPatternChecks checks
            sealBlock (LCondBr cond bodyLabel nextCheck) bodyLabel
        resultOp <- lowerExpr caseBody
        modifyS $ \s -> s { lsEnv = savedEnv }
        -- Seal body → trampoline, then start next check block
        sealBlock (LBr trmpLabel) nextCheck
        return (resultOp, trmpLabel)
      _ -> do
        resultOp <- lowerExpr caseExpr
        modifyS $ \s -> s { lsEnv = savedEnv }
        sealBlock (LBr trmpLabel) nextCheck
        return (resultOp, trmpLabel)

  -- Failure block: error + unreachable, then start first trampoline
  errStr <- getOrCreateCString "pattern match failure"
  _ <- emitFresh "_err_" LTVoid
    (LCall "tlm_error" [LLitCString errStr "pattern match failure"] LTVoid)
  let trmpLabels = map (\(_,_,t) -> t) labels
  sealBlock LUnreachable (head trmpLabels)

  -- Determine common type: void takes priority (can't coerce void), then ptr
  let commonTy = case bodyResults of
        [] -> LTInt64
        _  -> if any (\(op, _) -> operandType op == LTVoid) bodyResults
              then LTVoid
              else if any (\(op, _) -> operandType op == LTPtr) bodyResults
              then LTPtr
              else operandType (fst (head bodyResults))

  -- Process trampolines: coerce each result to commonTy, branch to merge
  -- Each trampoline block is visited sequentially via sealBlock chaining.
  let nextTrmps = tail trmpLabels ++ [mergeLabel]
  coercedResults <- forM (zip bodyResults nextTrmps) $
    \((resultOp, trmpLabel), nextTrmp) -> do
      coercedOp <- if commonTy == LTVoid
                   then return resultOp
                   else coerceArg resultOp commonTy
      sealBlock (LBr mergeLabel) nextTrmp
      return (coercedOp, trmpLabel)

  -- Merge with phi
  if commonTy == LTVoid
    then return LLitNull
    else emitFresh "phi_" commonTy (LPhi coercedResults commonTy)

-- ============================================================================
-- Helpers
-- ============================================================================

emptyLowerState :: LowerState
emptyLowerState = LowerState
  { lsNextVar = 0
  , lsNextBlock = 0
  , lsBlocks = []
  , lsCurrentInstrs = []
  , lsCurrentBlock = "entry"
  , lsGlobals = []
  , lsStringMap = Map.empty
  , lsCStringMap = Map.empty
  , lsEnv = Map.empty
  , lsFuncMap = Map.empty
  , lsExternMap = Map.empty
  , lsGlobalPrefix = ""
  , lsLiftedFuncs = []
  , lsLiftedCount = 0
  , lsSingletonMap = Map.empty
  , lsNullaryAsNull = HSet.empty
  , lsAllocaRefs = HSet.empty
  , lsHeapRefs = HSet.empty
  , lsBodyUseCounts = Map.empty
  , lsFuncParams = HSet.empty
  , lsClassMeta = Map.empty
  , lsMutableEnv = Map.empty
  , lsMutableFunctions = Map.empty
  , lsTypeStorage = Map.empty
  , lsTypeOwnership = Map.empty
  , lsAcyclicTypes = HSet.empty
  , lsObjectLayouts = emptyObjectLayoutIds
  }

clmLamParams :: CLMLam -> [CLMVar]
clmLamParams (CLMLam vars _)      = vars
clmLamParams (CLMLamCases vars _) = vars

-- | Sanitize a tulam name to be a valid LLVM IR identifier.
sanitizeName :: Name -> Name
sanitizeName = concatMap go
  where
    go c | c `elem` (['a'..'z'] ++ ['A'..'Z'] ++ ['0'..'9'] ++ "_") = [c]
    go '\0' = "_"
    go '+' = "_plus_"
    go '-' = "_minus_"
    go '*' = "_star_"
    go '/' = "_slash_"
    go '=' = "_eq_"
    go '<' = "_lt_"
    go '>' = "_gt_"
    go '!' = "_bang_"
    go '&' = "_amp_"
    go '|' = "_pipe_"
    go '^' = "_caret_"
    go '~' = "_tilde_"
    go '#' = "_hash_"
    go '.' = "_dot_"
    go _   = "_"

-- | Coerce an operand to match an expected type at a call site.
-- Inserts inttoptr/ptrtoint/zext/trunc as needed.
coerceArg :: LOperand -> LType -> LowerM LOperand
coerceArg op expected
  | operandType op == expected = return op
  -- ptr ↔ i64
  | (operandType op == LTInt64 || operandType op == LTWord64) && expected == LTPtr =
      emitFresh "i2p_" LTPtr (LIntToPtr op)
  | operandType op == LTPtr && (expected == LTInt64 || expected == LTWord64) =
      emitFresh "p2i_" expected (LPtrToInt op expected)
  -- ptr → narrower int (ptrtoint to i64, then trunc if needed)
  | operandType op == LTPtr && isIntType expected && expected /= LTInt64 && expected /= LTWord64 =
      do wide <- emitFresh "p2i_" LTInt64 (LPtrToInt op LTInt64)
         emitFresh "trunc_" expected (LTrunc wide expected)
  -- narrow int → ptr (widen to i64, then inttoptr)
  | isIntType (operandType op) && expected == LTPtr =
      do wide <- emitFresh "widen_" LTInt64 (if isSignedType (operandType op)
                                               then LSext op LTInt64
                                               else LZext op LTInt64)
         emitFresh "i2p_" LTPtr (LIntToPtr wide)
  -- bool ↔ int
  | operandType op == LTBool && isIntType expected =
      emitFresh "zext_" expected (LZext op expected)
  | isIntType (operandType op) && expected == LTBool =
      emitFresh "trunc_" LTBool (LTrunc op LTBool)
  -- int width conversions
  | isIntType (operandType op) && isIntType expected =
      let srcSize = typeSize (operandType op)
          dstSize = typeSize expected
      in if srcSize < dstSize
         then emitFresh "widen_" expected (if isSignedType (operandType op)
                                            then LSext op expected
                                            else LZext op expected)
         else if srcSize > dstSize
         then emitFresh "narrow_" expected (LTrunc op expected)
         else return op  -- same size, different signedness
  -- float ↔ i64
  | operandType op == LTInt64 && expected == LTFloat64 =
      emitFresh "i2f_" LTFloat64 (LBitcast op LTFloat64)
  | operandType op == LTFloat64 && expected == LTInt64 =
      emitFresh "f2i_" LTInt64 (LBitcast op LTInt64)
  -- float ↔ ptr (via i64 bitcast)
  | isFloatType (operandType op) && expected == LTPtr =
      do bc <- emitFresh "f2i_" LTInt64 (LBitcast op LTInt64)
         emitFresh "i2p_" LTPtr (LIntToPtr bc)
  | operandType op == LTPtr && expected == LTFloat64 =
      do bc <- emitFresh "p2i_" LTInt64 (LPtrToInt op LTInt64)
         emitFresh "i2f_" LTFloat64 (LBitcast bc LTFloat64)
  | operandType op == LTPtr && expected == LTFloat32 =
      do bc <- emitFresh "p2i_" LTInt64 (LPtrToInt op LTInt64)
         f64 <- emitFresh "i2f_" LTFloat64 (LBitcast bc LTFloat64)
         emitFresh "ftrunc_" LTFloat32 (LFPTrunc f64 LTFloat32)
  -- float width conversions
  | operandType op == LTFloat32 && expected == LTFloat64 =
      emitFresh "fext_" LTFloat64 (LFPExt op LTFloat64)
  | operandType op == LTFloat64 && expected == LTFloat32 =
      emitFresh "ftrunc_" LTFloat32 (LFPTrunc op LTFloat32)
  -- int ↔ float (sitofp/fptosi)
  | isIntType (operandType op) && isFloatType expected =
      emitFresh "i2f_" expected (LSIToFP op expected)
  | isFloatType (operandType op) && isIntType expected =
      emitFresh "f2i_" expected (LFPToSI op expected)
  | otherwise = throwL $
      "cannot coerce operand from " ++ show (operandType op)
        ++ " to " ++ show expected

-- | Coerce an operand to i64 for storing in a heap object field.
coerceToI64ForStore :: LOperand -> LowerM LOperand
coerceToI64ForStore op = case operandType op of
  LTInt64   -> return op
  LTWord64  -> return op
  LTPtr     -> emitFresh "ptoi_" LTInt64 (LPtrToInt op LTInt64)
  LTInt32   -> emitFresh "sext_" LTInt64 (LSext op LTInt64)
  LTInt16   -> emitFresh "sext_" LTInt64 (LSext op LTInt64)
  LTInt8    -> emitFresh "sext_" LTInt64 (LSext op LTInt64)
  LTWord32  -> emitFresh "zext_" LTInt64 (LZext op LTInt64)
  LTWord16  -> emitFresh "zext_" LTInt64 (LZext op LTInt64)
  LTWord8   -> emitFresh "zext_" LTInt64 (LZext op LTInt64)
  LTBool    -> emitFresh "zext_" LTInt64 (LZext op LTInt64)
  LTChar    -> emitFresh "sext_" LTInt64 (LSext op LTInt64)
  LTFloat64 -> emitFresh "f2i_"  LTInt64 (LBitcast op LTInt64)
  LTFloat32 -> do
    ext <- emitFresh "fext_" LTFloat64 (LFPExt op LTFloat64)
    emitFresh "f2i_" LTInt64 (LBitcast ext LTInt64)
  LTFunPtr _ _ -> emitFresh "fptoi_" LTInt64 (LPtrToInt op LTInt64)
  -- Unit has no LLVM SSA value, but closure arguments and captures always use
  -- one transport word. Materialize the unique erased Unit payload as zero.
  LTVoid    -> return (LLitInt 0 LTInt64)

-- ============================================================================
-- Top-level function → closure wrapper
-- ============================================================================

-- | Wrap a top-level function as a closure-compatible function.
-- Closure calls use one uniform machine-word ABI. The wrapper restores the
-- original parameter types before the direct call and packs the result back
-- into a word, including bit-preserving Float32/Float64 conversions.
-- Returns the wrapper's name.
wrapTopLevelAsClosure :: Name -> [LType] -> LType -> LowerM Name
wrapTopLevelAsClosure llvmName paramTys retTy = do
  cnt <- getsS lsLiftedCount
  prefix <- getsS lsGlobalPrefix
  modifyS $ \s -> s { lsLiftedCount = cnt + 1 }
  let wrapperName = "tulam_" ++ prefix ++ "wrap_" ++ show cnt
      indexedTypes = zip [(0 :: Int)..] paramTys
      -- Dispatch always passes machine words after the closure pointer.
      wrapParams = ("_cls", LTPtr) :
        [("a" ++ show i, LTInt64) | (i, _) <- indexedTypes]
      adaptedArgs = Prelude.map adaptClosureArgument indexedTypes
      argInstrs = Prelude.concatMap fst adaptedArgs
      callArgs = Prelude.map snd adaptedArgs
      callInstr = ("_wr", LCall llvmName callArgs retTy)
      (resultInstrs, resultOp) = packClosureResult "_wr" retTy
      wrapFunc = LFunction wrapperName wrapParams LTInt64
        [LBlock "entry" (argInstrs ++ [callInstr] ++ resultInstrs)
          (LRet resultOp)] False ["alwaysinline"]
  modifyS $ \s -> s { lsLiftedFuncs = wrapFunc : lsLiftedFuncs s }
  return wrapperName

-- | Wrap a declarative target extern as a first-class closure. This is needed
-- when specialization exposes an extern implementation as a higher-order
-- value (for example, an equality or display function passed to an assertion).
-- Inline operations are emitted in the wrapper; runtime calls and LLVM
-- intrinsics use the same ExternInfo that direct calls consume.
wrapExternAsClosure :: Name -> ExternInfo -> LowerM Name
wrapExternAsClosure externName externInfo = do
  extMap <- getsS lsExternMap
  mkInstruction <- case resolveExtern extMap externName of
    Just builder -> return builder
    Nothing -> throwL $ "declarative extern '" ++ externName
      ++ "' has no valid lowering strategy"
  cnt <- getsS lsLiftedCount
  prefix <- getsS lsGlobalPrefix
  modifyS $ \s -> s { lsLiftedCount = cnt + 1 }
  let paramTys = eiParamTypes externInfo
      retTy = eiRetType externInfo
      wrapperName = "tulam_" ++ prefix ++ "extern_wrap_" ++ show cnt
      indexedTypes = zip [(0 :: Int)..] paramTys
      wrapParams = ("_cls", LTPtr) :
        [("a" ++ show i, LTInt64) | (i, _) <- indexedTypes]
      adaptedArgs = Prelude.map adaptClosureArgument indexedTypes
      argInstrs = Prelude.concatMap fst adaptedArgs
      callArgs = Prelude.map snd adaptedArgs
      externInstr = mkInstruction callArgs
      resultName = "_wr"
      resultInstr = (resultName, externInstr)
      (resultInstrs, resultOp) = packClosureResult resultName retTy
      wrapFunc = LFunction wrapperName wrapParams LTInt64
        [LBlock "entry" (argInstrs ++ [resultInstr] ++ resultInstrs)
          (LRet resultOp)] False ["alwaysinline"]
  modifyS $ \s -> s { lsLiftedFuncs = wrapFunc : lsLiftedFuncs s }
  return wrapperName

allocateFunctionClosure :: Name -> LowerM LOperand
allocateFunctionClosure wrapperName = do
  layoutId <- closureLayoutId 1
  clsObj <- emitFresh "fncls_" LTPtr (LAllocInline layoutId 1)
  fpAsI64 <- emitFresh "fnfp_" LTInt64
    (LPtrToInt (LFuncRef wrapperName) LTInt64)
  void $ emitFresh "_sfnfp_" LTVoid (LStore fpAsI64 clsObj 0)
  return clsObj

adaptClosureArgument :: (Int, LType) -> ([(Name, LInstr)], LOperand)
adaptClosureArgument (index, targetType) =
  let rawName = "a" ++ show index
      raw = LVar rawName LTInt64
      converted suffix ty instruction =
        let convertedName = rawName ++ suffix
        in ([(convertedName, instruction)], LVar convertedName ty)
  in case targetType of
      LTInt64 -> ([], raw)
      LTWord64 -> ([], LVar rawName LTWord64)
      LTPtr -> converted "_ptr" LTPtr (LIntToPtr raw)
      LTFunPtr _ _ -> converted "_fn" targetType (LIntToPtr raw)
      LTFloat64 -> converted "_f64" LTFloat64 (LBitcast raw LTFloat64)
      LTFloat32 ->
        let wideName = rawName ++ "_f64"
            narrowName = rawName ++ "_f32"
        in ( [ (wideName, LBitcast raw LTFloat64)
             , (narrowName, LFPTrunc (LVar wideName LTFloat64) LTFloat32)
             ]
           , LVar narrowName LTFloat32
           )
      LTBool -> converted "_i1" LTBool (LTrunc raw LTBool)
      LTChar -> converted "_i32" LTChar (LTrunc raw LTChar)
      LTInt32 -> converted "_i32" LTInt32 (LTrunc raw LTInt32)
      LTInt16 -> converted "_i16" LTInt16 (LTrunc raw LTInt16)
      LTInt8 -> converted "_i8" LTInt8 (LTrunc raw LTInt8)
      LTWord32 -> converted "_u32" LTWord32 (LTrunc raw LTWord32)
      LTWord16 -> converted "_u16" LTWord16 (LTrunc raw LTWord16)
      LTWord8 -> converted "_u8" LTWord8 (LTrunc raw LTWord8)
      LTVoid -> ([], raw)

packClosureResult :: Name -> LType -> ([(Name, LInstr)], LOperand)
packClosureResult resultName resultType =
  let result = LVar resultName resultType
      packedName = resultName ++ "_i64"
      packed instruction =
        ([(packedName, instruction)], LVar packedName LTInt64)
  in case resultType of
      LTVoid -> ([], LLitInt 0 LTInt64)
      LTInt64 -> ([], result)
      LTWord64 -> ([], LVar resultName LTInt64)
      LTPtr -> packed (LPtrToInt result LTInt64)
      LTFunPtr _ _ -> packed (LPtrToInt result LTInt64)
      LTFloat64 -> packed (LBitcast result LTInt64)
      LTFloat32 ->
        let wideName = resultName ++ "_f64"
        in ( [ (wideName, LFPExt result LTFloat64)
             , (packedName, LBitcast (LVar wideName LTFloat64) LTInt64)
             ]
           , LVar packedName LTInt64
           )
      LTBool -> packed (LZext result LTInt64)
      LTChar -> packed (LSext result LTInt64)
      LTInt32 -> packed (LSext result LTInt64)
      LTInt16 -> packed (LSext result LTInt64)
      LTInt8 -> packed (LSext result LTInt64)
      LTWord32 -> packed (LZext result LTInt64)
      LTWord16 -> packed (LZext result LTInt64)
      LTWord8 -> packed (LZext result LTInt64)

-- ============================================================================
-- Closure dispatch
-- ============================================================================

-- | Dispatch a call through a closure object.
-- Closure layout: field 0 = funcptr (i64), fields 1..N = captures (loaded by callee).
-- Convention: call funcptr(closure, arg1, arg2, ...)
dispatchClosure :: LOperand -> [LOperand] -> LowerM LOperand
dispatchClosure closureOp argOps = do
  -- Coerce closure to ptr first (may be i64 if loaded from a field)
  closurePtr <- coerceArg closureOp LTPtr
  -- Load function pointer from field 0
  fpRaw <- emitFresh "fp_raw_" LTInt64
    (LLoadUnmanaged closurePtr 0 LTInt64)
  -- Convert i64 → ptr (function pointer)
  fpPtr <- emitFresh "fp_" LTPtr (LIntToPtr fpRaw)
  -- Coerce all args to i64 for uniform calling convention
  coercedArgs <- mapM coerceToI64ForStore argOps
  -- Call: funcptr(closure, arg1, arg2, ...)
  let allArgs = closurePtr : coercedArgs
  emitFresh "r_cls_" LTInt64 (LCallPtr fpPtr allArgs LTInt64)

-- ============================================================================
-- Nullary-as-null detection (Phase 2)
-- ============================================================================

-- | Detect nullary constructors that can be represented as null pointers.
-- A tag is null-eligible if it appears as a nullary constructor AND never
-- appears as a non-nullary constructor (same tag with fields).
-- Bool constructors are excluded (already unboxed as i1).
detectNullaryAsNull :: CLMLam -> HSet.HashSet Int
detectNullaryAsNull clmLam =
  let body = case clmLam of
        CLMLam _ b      -> b
        CLMLamCases _ cs -> CLMPROG cs
      (nullary, nonNullary) = collectConTags body
  in HSet.difference nullary nonNullary

-- | Collect (nullary tags, non-nullary tags) from all CLMCON nodes in a CLM expr.
collectConTags :: CLMExpr -> (HSet.HashSet Int, HSet.HashSet Int)
collectConTags (CLMCON (ConsTag _ tag) [])     = (HSet.singleton tag, HSet.empty)
collectConTags (CLMCON (ConsTag "True" _) _)   = (HSet.empty, HSet.empty)  -- Bool: unboxed
collectConTags (CLMCON (ConsTag "False" _) _)  = (HSet.empty, HSet.empty)
collectConTags (CLMCON (ConsTag _ tag) (_:_))  = (HSet.empty, HSet.singleton tag)
collectConTags (CLMTUPLE fields) = foldMap (collectConTags . snd) fields
collectConTags (CLMAPP f args) = mconcat (map collectConTags (f : args))
collectConTags (CLMPROG es)    = mconcat (map collectConTags es)
collectConTags (CLMBIND _ e)   = collectConTags e
collectConTags (CLMCASE _ b)   = collectConTags b
collectConTags (CLMTYPED e _)  = collectConTags e
collectConTags (CLMFieldAccess _ e) = collectConTags e
collectConTags (CLMLAM (CLMLam _ b))       = collectConTags b
collectConTags (CLMLAM (CLMLamCases _ cs)) = mconcat (map collectConTags cs)
collectConTags (CLMIAP f args) = mconcat (map collectConTags (f : args))
collectConTags _ = (HSet.empty, HSet.empty)

-- ============================================================================
-- Last-use analysis (Phase N5)
-- ============================================================================

-- | Count references to each variable name in a CLM expression.
-- Used to determine if a scrutinee can be freed after destructuring.
countVarUses :: CLMExpr -> HashMap Name Int
countVarUses = go
  where
    unionsWith f = foldl' (Map.unionWith f) Map.empty
    go (CLMID nm) = Map.singleton nm 1
    go (CLMAPP f args) = unionsWith (+) (map go (f : args))
    go (CLMIAP f args) = unionsWith (+) (map go (f : args))
    go (CLMPROG es) = unionsWith (+) (map go es)
    go (CLMBIND _ e) = go e
    go (CLMCASE checks body) =
      unionsWith (+) (map goCheck checks ++ [go body])
    go (CLMTYPED e _) = go e
    go (CLMFieldAccess _ e) = go e
    go (CLMCON _ fields) = unionsWith (+) (map go fields)
    go (CLMTUPLE fields) = unionsWith (+) (map (go . snd) fields)
    go (CLMLAM (CLMLam _ b)) = go b
    go (CLMLAM (CLMLamCases _ cs)) = unionsWith (+) (map go cs)
    go (CLMARRAY es) = unionsWith (+) (map go es)
    go (CLMVECTOR es) = unionsWith (+) (map go es)
    go (CLMMCALL obj _ args) = unionsWith (+) (map go (obj : args))
    go (CLMSCALL obj _ args) = unionsWith (+) (map go (obj : args))
    go (CLMNEW _ args) = unionsWith (+) (map go args)
    go (CLMEFFECT _ args) = unionsWith (+) (map go args)
    go (CLMREQUEST _ args continuation) = unionsWith (+)
      (map go args ++ [goLam continuation])
    go (CLMRESUME value) = go value
    go (CLMHANDLE body handler) = unionsWith (+)
      (go body
        : map (go . snd) (clmHandlerLets handler)
        ++ map (go . snd) (clmHandlerOperations handler)
        ++ maybe [] (\(_, value) -> [go value]) (clmHandlerReturn handler)
        ++ maybe [] (\value -> [go value]) (clmHandlerFinally handler))
    go (CLMENSURE body finalizer) = unionsWith (+) [go body, go finalizer]
    go (CLMPAP f args) = unionsWith (+) (map go (f : args))
    go _ = Map.empty

    goCheck (CLMCheckTag _ e) = go e
    goCheck (CLMCheckLit _ e) = go e
    goLam (CLMLam _ body) = go body
    goLam (CLMLamCases _ bodies) = unionsWith (+) (map go bodies)

-- | Check if a variable is only used for tag checks and field accesses
-- in a list of cases (safe to free after destructuring).
isOnlyScrutineeUse :: Name -> [CLMExpr] -> Bool
isOnlyScrutineeUse scrutName cases = all checkCase cases
  where
    checkCase (CLMCASE checks body) =
      -- In checks: scrutinee must only appear as direct CLMID in CLMCheckTag
      all checkGuard checks &&
      -- In body: scrutinee must only appear under CLMFieldAccess
      onlyFieldAccess scrutName body
    checkCase _ = True  -- default body: no scrutinee use

    checkGuard (CLMCheckTag _ (CLMID nm)) | nm == scrutName = True
    checkGuard (CLMCheckTag _ _) = False
    checkGuard (CLMCheckLit _ _) = True  -- literal checks don't use scrutinee

    -- Check that a name is only used under CLMFieldAccess, not directly
    onlyFieldAccess nm (CLMFieldAccess _ (CLMID n)) | n == nm = True
    onlyFieldAccess nm (CLMFieldAccess _ e) = onlyFieldAccess nm e
    onlyFieldAccess nm (CLMID n) | n == nm = False  -- direct use = escaping
    onlyFieldAccess _ (CLMID _) = True
    onlyFieldAccess nm (CLMAPP f args) = all (onlyFieldAccess nm) (f : args)
    onlyFieldAccess nm (CLMIAP f args) = all (onlyFieldAccess nm) (f : args)
    onlyFieldAccess nm (CLMPROG es) = all (onlyFieldAccess nm) es
    onlyFieldAccess nm (CLMBIND _ e) = onlyFieldAccess nm e
    onlyFieldAccess nm (CLMCASE checks body) =
      all (onlyFieldAccessCheck nm) checks && onlyFieldAccess nm body
    onlyFieldAccess nm (CLMTYPED e _) = onlyFieldAccess nm e
    onlyFieldAccess nm (CLMCON _ fields) = all (onlyFieldAccess nm) fields
    onlyFieldAccess nm (CLMTUPLE fields) = all (onlyFieldAccess nm . snd) fields
    onlyFieldAccess nm (CLMLAM (CLMLam _ b)) = onlyFieldAccess nm b
    onlyFieldAccess nm (CLMLAM (CLMLamCases _ cs)) = all (onlyFieldAccess nm) cs
    onlyFieldAccess _ _ = True  -- literals, etc.

    onlyFieldAccessCheck nm (CLMCheckTag _ e) = onlyFieldAccess nm e
    onlyFieldAccessCheck nm (CLMCheckLit _ e) = onlyFieldAccess nm e

-- | Count uses of a variable within a list of CLM case expressions.
-- Counts occurrences in guards (CLMCheckTag) and bodies.
localCaseUseCount :: Name -> [CLMExpr] -> Int
localCaseUseCount nm cases = sum (map countInCase cases)
  where
    countInCase (CLMCASE checks body) =
      sum (map countInCheck checks) + countInExpr body
    countInCase e = countInExpr e

    countInCheck (CLMCheckTag _ (CLMID n)) | n == nm = 1
    countInCheck (CLMCheckTag _ e) = countInExpr e
    countInCheck (CLMCheckLit _ e) = countInExpr e

    countInExpr (CLMID n) | n == nm = 1
    countInExpr (CLMID _) = 0
    countInExpr (CLMFieldAccess _ e) = countInExpr e
    countInExpr (CLMAPP f args) = sum (map countInExpr (f : args))
    countInExpr (CLMIAP f args) = sum (map countInExpr (f : args))
    countInExpr (CLMPROG es) = sum (map countInExpr es)
    countInExpr (CLMBIND _ e) = countInExpr e
    countInExpr (CLMCASE checks body) =
      sum (map countInCheck checks) + countInExpr body
    countInExpr (CLMTYPED e _) = countInExpr e
    countInExpr (CLMCON _ fields) = sum (map countInExpr fields)
    countInExpr (CLMTUPLE fields) = sum (map (countInExpr . snd) fields)
    countInExpr (CLMLAM (CLMLam _ b)) = countInExpr b
    countInExpr (CLMLAM (CLMLamCases _ cs)) = sum (map countInExpr cs)
    countInExpr (CLMARRAY es) = sum (map countInExpr es)
    countInExpr (CLMVECTOR es) = sum (map countInExpr es)
    countInExpr (CLMMCALL obj _ args) = sum (map countInExpr (obj : args))
    countInExpr (CLMSCALL obj _ args) = sum (map countInExpr (obj : args))
    countInExpr (CLMNEW _ args) = sum (map countInExpr args)
    countInExpr (CLMEFFECT _ args) = sum (map countInExpr args)
    countInExpr (CLMREQUEST _ args continuation) =
      sum (map countInExpr args) + case continuation of
        CLMLam _ body -> countInExpr body
        CLMLamCases _ bodies -> sum (map countInExpr bodies)
    countInExpr (CLMRESUME value) = countInExpr value
    countInExpr (CLMHANDLE body handler) =
      countInExpr body
        + sum (map (countInExpr . snd) (clmHandlerLets handler))
        + sum (map (countInExpr . snd) (clmHandlerOperations handler))
        + maybe 0 (countInExpr . snd) (clmHandlerReturn handler)
        + maybe 0 countInExpr (clmHandlerFinally handler)
    countInExpr (CLMENSURE body finalizer) =
      countInExpr body + countInExpr finalizer
    countInExpr (CLMPAP f args) = sum (map countInExpr (f : args))
    countInExpr _ = 0

-- | Determine if it is safe to free a scrutinee after pattern matching.
-- Requires: (1) scrutinee only used for tag checks + field access in cases,
-- (2) whole-body use count == local case use count (no outside uses),
-- (3) scrutinee is not captured in a closure (lambda body),
-- (4) scrutinee is NOT a function parameter (caller owns the reference).
canFreeAfterMatch :: Name -> [CLMExpr] -> HashMap Name Int -> HSet.HashSet Name -> Bool
canFreeAfterMatch scrutName cases globalUseCounts funcParams =
  let localCount = localCaseUseCount scrutName cases
      globalCount = Map.lookupDefault 0 scrutName globalUseCounts
  in localCount > 0
     && localCount == globalCount
     && not (HSet.member scrutName funcParams)
     && isOnlyScrutineeUse scrutName cases

-- ============================================================================
-- Ref-to-Alloca escape analysis (Phase N1)
-- ============================================================================

-- | Compute the greatest fixed point of non-capturing parameter positions for
-- a closed set of functions.  Starting optimistic is important for recursive
-- SCCs: a reference threaded through a recursive parameter remains local when
-- every other use in the cycle is local as well.
analyzeNonEscapingParameters :: HashMap Name CLMLam -> NonEscapingParams
analyzeNonEscapingParameters functions = converge initial
  where
    initial = Map.map (HSet.fromList . parameterIndexes) functions
    parameterIndexes lambda = [0 .. length (clmLamParams lambda) - 1]

    converge summaries =
      let next = Map.mapWithKey (safePositions summaries) functions
      in if next == summaries then next else converge next

    safePositions summaries _ lambda = HSet.fromList
      [ index
      | (index, (parameter, _)) <- zip [0..] (clmLamParams lambda)
      , parameterIsNonEscaping summaries parameter lambda
      ]

parameterIsNonEscaping :: NonEscapingParams -> Name -> CLMLam -> Bool
parameterIsNonEscaping summaries parameter lambda = case lambda of
  CLMLam _ body -> expressionKeepsLocal summaries parameter body
  CLMLamCases _ bodies -> all (expressionKeepsLocal summaries parameter) bodies

expressionKeepsLocal :: NonEscapingParams -> Name -> CLMExpr -> Bool
expressionKeepsLocal summaries parameter expression = case expression of
  CLMID name -> name /= parameter
  CLMAPP (CLMLAM local@(CLMLam variables body)) arguments ->
    expressionKeepsLocal summaries parameter body
      && localArgumentsKeepLocal local variables arguments
  CLMAPP (CLMLAM local@(CLMLamCases variables cases)) arguments ->
    all (expressionKeepsLocal summaries parameter) cases
      && localArgumentsKeepLocal local variables arguments
  CLMAPP (CLMID functionName) arguments ->
    all (argumentKeepsLocal functionName) (zip [0..] arguments)
  CLMAPP callee arguments ->
    not (containsName parameter callee)
      && all (not . containsName parameter) arguments
  CLMPAP callee arguments ->
    not (containsName parameter callee)
      && all (not . containsName parameter) arguments
  CLMIAP callee arguments ->
    not (containsName parameter callee)
      && all (not . containsName parameter) arguments
  CLMBIND _ value -> expressionKeepsLocal summaries parameter value
  CLMPROG values -> all (expressionKeepsLocal summaries parameter) values
  CLMCASE checks body ->
    all (patternCheckKeepsLocal parameter) checks
      && expressionKeepsLocal summaries parameter body
  CLMTYPED value _ -> expressionKeepsLocal summaries parameter value
  CLMFieldAccess _ value -> fieldBaseKeepsLocal value
  CLMLAM nested -> not (lambdaContainsName parameter nested)
  CLMCON _ fields -> all (not . containsName parameter) fields
  CLMTUPLE fields -> all (not . containsName parameter . snd) fields
  CLMARRAY values -> all (not . containsName parameter) values
  CLMVECTOR values -> all (not . containsName parameter) values
  CLMMCALL receiver _ arguments ->
    not (containsName parameter receiver)
      && all (not . containsName parameter) arguments
  CLMSCALL receiver _ arguments ->
    not (containsName parameter receiver)
      && all (not . containsName parameter) arguments
  CLMNEW _ fields -> all (not . containsName parameter) fields
  CLMEFFECT _ arguments -> all (not . containsName parameter) arguments
  CLMREQUEST _ arguments continuation ->
    all (not . containsName parameter) arguments
      && not (lambdaContainsName parameter continuation)
  CLMRESUME value -> not (containsName parameter value)
  CLMHANDLE body handler ->
    not (containsName parameter body)
      && all (not . containsName parameter . snd) (clmHandlerLets handler)
      && all (not . containsName parameter . snd)
           (clmHandlerOperations handler)
      && maybe True (not . containsName parameter . snd)
           (clmHandlerReturn handler)
      && maybe True (not . containsName parameter)
           (clmHandlerFinally handler)
  CLMENSURE body finalizer ->
    expressionKeepsLocal summaries parameter body
      && expressionKeepsLocal summaries parameter finalizer
  _ -> True
  where
    argumentKeepsLocal functionName (index, argument)
      | not (containsName parameter argument) = True
      | simpleVariable argument == Just parameter =
          localNonEscapingPosition functionName index
            || HSet.member index
                 (Map.lookupDefault HSet.empty functionName summaries)
      | otherwise = expressionKeepsLocal summaries parameter argument

    fieldBaseKeepsLocal value
      | containsName parameter value = simpleVariable value == Just parameter
      | otherwise = True

    localArgumentsKeepLocal local variables arguments = and
      [ if not (containsName parameter argument)
          then expressionKeepsLocal summaries parameter argument
          else simpleVariable argument == Just parameter
            && parameterIsNonEscaping summaries binder local
      | ((binder, _), argument) <- zip variables arguments
      ]

patternCheckKeepsLocal :: Name -> CLMPatternCheck -> Bool
patternCheckKeepsLocal parameter check = case check of
  CLMCheckTag _ value -> localObservation value
  CLMCheckLit _ value -> localObservation value
  where
    localObservation value
      | containsName parameter value = simpleVariable value == Just parameter
          || fieldRootIs parameter value
      | otherwise = True

fieldRootIs :: Name -> CLMExpr -> Bool
fieldRootIs parameter (CLMFieldAccess _ value) =
  simpleVariable value == Just parameter || fieldRootIs parameter value
fieldRootIs _ _ = False

simpleVariable :: CLMExpr -> Maybe Name
simpleVariable (CLMID name) = Just name
simpleVariable (CLMTYPED value _) = simpleVariable value
simpleVariable _ = Nothing

localNonEscapingPosition :: Name -> Int -> Bool
localNonEscapingPosition functionName index = index == 0 && functionName `elem`
  [ "__readref", "readRef"
  , "__writeref", "writeRef"
  , "__modifyref", "modifyRef"
  , "__mutread", "mutRead"
  , "__mutwrite", "mutWrite"
  , "__mutlength", "mutLength"
  ]

containsName :: Name -> CLMExpr -> Bool
containsName sought expression = case expression of
  CLMID name -> name == sought
  CLMLAM lambda -> lambdaContainsName sought lambda
  CLMBIND bound value -> bound /= sought && containsName sought value
  CLMAPP callee arguments -> any (containsName sought) (callee : arguments)
  CLMPAP callee arguments -> any (containsName sought) (callee : arguments)
  CLMIAP callee arguments -> any (containsName sought) (callee : arguments)
  CLMCON _ fields -> any (containsName sought) fields
  CLMTUPLE fields -> any (containsName sought . snd) fields
  CLMFieldAccess _ value -> containsName sought value
  CLMCASE checks body -> any checkContains checks || containsName sought body
  CLMPROG values -> any (containsName sought) values
  CLMTYPED value _ -> containsName sought value
  CLMARRAY values -> any (containsName sought) values
  CLMVECTOR values -> any (containsName sought) values
  CLMMCALL receiver _ arguments ->
    any (containsName sought) (receiver : arguments)
  CLMSCALL receiver _ arguments ->
    any (containsName sought) (receiver : arguments)
  CLMNEW _ fields -> any (containsName sought) fields
  CLMEFFECT _ arguments -> any (containsName sought) arguments
  CLMREQUEST _ arguments continuation ->
    any (containsName sought) arguments || lambdaContainsName sought continuation
  CLMRESUME value -> containsName sought value
  CLMHANDLE body handler ->
    containsName sought body
      || any (containsName sought . snd) (clmHandlerLets handler)
      || any (containsName sought . snd) (clmHandlerOperations handler)
      || maybe False (containsName sought . snd) (clmHandlerReturn handler)
      || maybe False (containsName sought) (clmHandlerFinally handler)
  CLMENSURE body finalizer ->
    containsName sought body || containsName sought finalizer
  _ -> False
  where
    checkContains (CLMCheckTag _ value) = containsName sought value
    checkContains (CLMCheckLit _ value) = containsName sought value

lambdaContainsName :: Name -> CLMLam -> Bool
lambdaContainsName sought lambda =
  let (parameters, bodies) = case lambda of
        CLMLam vars body -> (map fst vars, [body])
        CLMLamCases vars cases -> (map fst vars, cases)
  in sought `notElem` parameters && any (containsName sought) bodies

-- | Analyze a CLM expression to find function-local Ref variables.
-- A raw alloca has a different ABI from a managed Ref object, so merely
-- proving that a helper borrows its parameter is not enough to pass the raw
-- address through that helper. Interprocedural stack promotion requires a
-- representation-specialized worker on both sides of the call.
analyzeNonEscapingRefs :: NonEscapingParams -> CLMExpr -> HSet.HashSet Name
analyzeNonEscapingRefs summaries expr =
  let refBinds = collectRefBinds expr           -- names bound to __newref results
      allUses  = collectRefUses summaries expr   -- (name, isSafeUse) pairs
      -- A ref escapes if it has ANY unsafe use
      escapingRefs = HSet.fromList
        [ n | (n, safe) <- allUses, not safe ]
  in HSet.difference refBinds escapingRefs

-- | Names that create a new ref.
isNewRefName :: Name -> Bool
isNewRefName "__newref" = True
isNewRefName "newRef"   = True
isNewRefName _          = False

isNewMutArrayName :: Name -> Bool
isNewMutArrayName "__newmutarray" = True
isNewMutArrayName "newMutArray" = True
isNewMutArrayName _ = False

-- | Names that are safe ref operations (read/write/modify).
isSafeRefOp :: Name -> Bool
isSafeRefOp "__readref"   = True
isSafeRefOp "__writeref"  = True
isSafeRefOp "__modifyref" = True
isSafeRefOp "readRef"     = True
isSafeRefOp "writeRef"    = True
isSafeRefOp "modifyRef"   = True
isSafeRefOp _             = False

-- | Names that are ref read operations.
isReadRefName :: Name -> Bool
isReadRefName "__readref" = True
isReadRefName "readRef"   = True
isReadRefName _           = False

-- | Names that are ref write operations.
isWriteRefName :: Name -> Bool
isWriteRefName "__writeref" = True
isWriteRefName "writeRef"   = True
isWriteRefName _            = False

-- | Names that are ref modify operations.
isModifyRefName :: Name -> Bool
isModifyRefName "__modifyref" = True
isModifyRefName "modifyRef"   = True
isModifyRefName _             = False

-- Checked RuntimeCore retains type wrappers around higher-order arguments.
-- They do not make a syntactic lambda escape, so the existing non-escaping
-- modifyRef specialization must inspect the wrapped value.
stripCheckedCLM :: CLMExpr -> CLMExpr
stripCheckedCLM (CLMTYPED value _) = stripCheckedCLM value
stripCheckedCLM value = value

inlineUnaryLambda :: CLMExpr -> Maybe (Name, CLMExpr)
inlineUnaryLambda expression = case stripCheckedCLM expression of
  CLMLAM (CLMLam [(name, _)] body) -> Just (name, body)
  _ -> Nothing

-- | Collect names bound to newRef/_ _newref results.
collectRefBinds :: CLMExpr -> HSet.HashSet Name
collectRefBinds (CLMBIND name (CLMAPP (CLMID fn_) _))
  | isNewRefName fn_ = HSet.singleton name
collectRefBinds (CLMAPP (CLMLAM (CLMLam vars body)) arguments) =
  HSet.unions
    [ HSet.fromList
        [ binder
        | ((binder, _), argument) <- zip vars arguments
        , Just _ <- [newRefInitializer argument]
        ]
    , collectRefBinds body
    , HSet.unions (map collectRefBinds arguments)
    ]
collectRefBinds (CLMAPP (CLMLAM (CLMLamCases vars cases)) arguments) =
  HSet.unions
    [ HSet.fromList
        [ binder
        | ((binder, _), argument) <- zip vars arguments
        , Just _ <- [newRefInitializer argument]
        ]
    , HSet.unions (map collectRefBinds cases)
    , HSet.unions (map collectRefBinds arguments)
    ]
collectRefBinds (CLMPROG es) = mconcat (map collectRefBinds es)
collectRefBinds (CLMBIND _ e) = collectRefBinds e
collectRefBinds (CLMCASE _ body) = collectRefBinds body
collectRefBinds (CLMTYPED e _) = collectRefBinds e
collectRefBinds (CLMAPP f args) = mconcat (map collectRefBinds (f : args))
collectRefBinds (CLMLAM (CLMLam _ b)) = collectRefBinds b
collectRefBinds (CLMLAM (CLMLamCases _ cs)) = mconcat (map collectRefBinds cs)
collectRefBinds _ = HSet.empty

-- | Collect (name, isSafeUse) pairs for all variable references.
-- A "safe" use is one where the ref is only used as the first argument to
-- readRef/writeRef/modifyRef. All other uses are "unsafe" (escaping).
collectRefUses :: NonEscapingParams -> CLMExpr -> [(Name, Bool)]
collectRefUses summaries (CLMAPP (CLMID fn_) [ref])
  | isReadRefName fn_, Just n <- simpleVariable ref = [(n, True)]
collectRefUses summaries (CLMAPP (CLMID fn_) [ref, val])
  | isWriteRefName fn_, Just n <- simpleVariable ref =
      (n, True) : collectRefUses summaries val
collectRefUses summaries (CLMAPP (CLMID fn_) [ref, updater])
  | isModifyRefName fn_, Just n <- simpleVariable ref =
      (n, True) : collectRefUses summaries updater
collectRefUses summaries
    (CLMAPP (CLMLAM (CLMLam _ body)) arguments) =
  collectRefUses summaries body
    ++ concatMap (collectRefUses summaries) arguments
collectRefUses summaries
    (CLMAPP (CLMLAM (CLMLamCases _ cases)) arguments) =
  concatMap (collectRefUses summaries) cases
    ++ concatMap (collectRefUses summaries) arguments
-- Any other use of a variable is potentially escaping
collectRefUses summaries (CLMAPP (CLMID fn_) args)
  | isSafeRefOp fn_ =
    -- ref arg is not a simple CLMID, so it might be computed — mark all refs in args
    concatMap collectRefUsesUnsafe args
  | otherwise = concatMap collectRefUsesUnsafe args
collectRefUses _ (CLMAPP f args) =
  concatMap collectRefUsesUnsafe (f : args)
collectRefUses summaries (CLMBIND _ e) = collectRefUses summaries e
collectRefUses summaries (CLMPROG es) = concatMap (collectRefUses summaries) es
collectRefUses summaries (CLMCASE _ body) = collectRefUses summaries body
collectRefUses summaries (CLMTYPED e _) = collectRefUses summaries e
collectRefUses _ (CLMCON _ fields) = concatMap collectRefUsesUnsafe fields
collectRefUses _ (CLMTUPLE fields) = concatMap (collectRefUsesUnsafe . snd) fields
collectRefUses summaries (CLMFieldAccess _ e) = collectRefUses summaries e
collectRefUses _ (CLMLAM (CLMLam _ b)) = collectRefUsesUnsafe b
collectRefUses _ (CLMLAM (CLMLamCases _ cs)) = concatMap collectRefUsesUnsafe cs
collectRefUses _ (CLMIAP f args) = concatMap collectRefUsesUnsafe (f : args)
collectRefUses _ _ = []

-- | Mark all variable references as unsafe (escaping).
collectRefUsesUnsafe :: CLMExpr -> [(Name, Bool)]
collectRefUsesUnsafe (CLMID n) = [(n, False)]
collectRefUsesUnsafe (CLMAPP f args) = concatMap collectRefUsesUnsafe (f : args)
collectRefUsesUnsafe (CLMBIND _ e) = collectRefUsesUnsafe e
collectRefUsesUnsafe (CLMPROG es) = concatMap collectRefUsesUnsafe es
collectRefUsesUnsafe (CLMCASE _ b) = collectRefUsesUnsafe b
collectRefUsesUnsafe (CLMTYPED e _) = collectRefUsesUnsafe e
collectRefUsesUnsafe (CLMCON _ fs) = concatMap collectRefUsesUnsafe fs
collectRefUsesUnsafe (CLMTUPLE fields) = concatMap (collectRefUsesUnsafe . snd) fields
collectRefUsesUnsafe (CLMFieldAccess _ e) = collectRefUsesUnsafe e
collectRefUsesUnsafe (CLMLAM (CLMLam _ b)) = collectRefUsesUnsafe b
collectRefUsesUnsafe (CLMLAM (CLMLamCases _ cs)) = concatMap collectRefUsesUnsafe cs
collectRefUsesUnsafe (CLMIAP f args) = concatMap collectRefUsesUnsafe (f : args)
collectRefUsesUnsafe _ = []

-- ============================================================================
-- Function attributes (Phase 3)
-- ============================================================================

-- | Compute LLVM function attributes based on function body.
-- Phase N2: Three-tier inlining strategy.
-- Tier 1 (alwaysinline): ≤15 instrs, no non-trivial calls — leaf functions
-- Tier 2 (alwaysinline): ≤30 instrs, may have calls — small helpers
-- Tier 3 (inlinehint):   ≤50 instrs — medium functions, let LLVM decide
computeFuncAttrs :: [LBlock] -> [String]
computeFuncAttrs blocks =
  let instrCount = sum [length (lblockInstrs b) | b <- blocks]
      hasAlloc = any blockHasAlloc blocks
      hasStore = any blockHasStore blocks
      hasCall = any blockHasCall blocks
      base = ["nounwind"]
      inline
        | instrCount <= 15 && not hasCall  = ["alwaysinline"]  -- Tier 1: leaf (no calls)
        | instrCount <= 25 && not hasAlloc = ["alwaysinline"]  -- Tier 2: small, no alloc
        | instrCount <= 40                 = ["inlinehint"]    -- Tier 3: medium, suggest
        | otherwise                        = []                -- LLVM's own heuristics
      -- readonly: only truly leaf functions (no stores, no alloc, no calls)
      readonly = if not hasAlloc && not hasStore && not hasCall then ["readonly"] else []
  in base ++ inline ++ readonly
  where
    blockHasAlloc b = any isAllocInstr (map snd (lblockInstrs b))
    blockHasStore b = any isStoreInstr (map snd (lblockInstrs b))
    isAllocInstr (LAlloc _ _)        = True
    isAllocInstr (LAllocInline _ _)  = True
    isAllocInstr (LCall "tlm_alloc" _ _) = True
    isAllocInstr (LCall "tlm_alloc_slow" _ _) = True
    isAllocInstr _ = False
    isStoreInstr (LStore _ _ _) = True
    isStoreInstr (LReplaceField _ _ _) = True
    isStoreInstr (LStoreRaw _ _ _) = True
    isStoreInstr (LGepStore _ _ _ _) = True
    isStoreInstr _ = False
    -- Check both instructions AND terminators (tail calls are terminators)
    blockHasCall b = any isCallInstr (map snd (lblockInstrs b))
                  || isTerminatorCall (lblockTerm b)
    isCallInstr (LCall "tlm_error" _ _) = False  -- always in unreachable blocks
    isCallInstr (LCall _ _ _) = True
    isCallInstr (LCallPtr _ _ _) = True
    isCallInstr _ = False
    isTerminatorCall (LTailCall _ _ _)   = True
    isTerminatorCall (LTailCallVoid _ _) = True
    isTerminatorCall _ = False

-- ============================================================================
-- Lambda lifting (non-capturing lambdas → top-level functions)
-- ============================================================================

-- | Collect free variables from a CLM expression (names not bound locally).
freeVarsCLM :: CLMExpr -> HSet.HashSet Name
freeVarsCLM (CLMID n)           = HSet.singleton n
freeVarsCLM (CLMLIT _)          = HSet.empty
freeVarsCLM CLMEMPTY            = HSet.empty
freeVarsCLM (CLMU _)            = HSet.empty
freeVarsCLM CLMPRIMCALL         = HSet.empty
freeVarsCLM (CLMERR _ _)        = HSet.empty
freeVarsCLM (CLMAPP f args)     = HSet.unions (freeVarsCLM f : map freeVarsCLM args)
freeVarsCLM (CLMPAP f args)     = HSet.unions (freeVarsCLM f : map freeVarsCLM args)
freeVarsCLM (CLMCON _ fields)   = HSet.unions (map freeVarsCLM fields)
freeVarsCLM (CLMTUPLE fields)   = HSet.unions (map (freeVarsCLM . snd) fields)
freeVarsCLM (CLMFieldAccess _ e)= freeVarsCLM e
freeVarsCLM (CLMTYPED e _)     = freeVarsCLM e
freeVarsCLM (CLMPROG es)        = freeVarsSequence es
freeVarsCLM (CLMBIND _ e)       = freeVarsCLM e
freeVarsCLM (CLMCASE checks body) = HSet.unions
  (freeVarsCLM body : map freeVarsCheck checks)
freeVarsCLM (CLMIAP f args)     = HSet.unions (freeVarsCLM f : map freeVarsCLM args)
freeVarsCLM (CLMLAM lambda) = freeVarsLambda lambda
freeVarsCLM (CLMARRAY values) = HSet.unions (map freeVarsCLM values)
freeVarsCLM (CLMVECTOR values) = HSet.unions (map freeVarsCLM values)
freeVarsCLM (CLMMCALL receiver _ arguments) = HSet.unions
  (freeVarsCLM receiver : map freeVarsCLM arguments)
freeVarsCLM (CLMSCALL receiver _ arguments) = HSet.unions
  (freeVarsCLM receiver : map freeVarsCLM arguments)
freeVarsCLM (CLMNEW _ arguments) = HSet.unions (map freeVarsCLM arguments)
freeVarsCLM (CLMEFFECT _ arguments) = HSet.unions (map freeVarsCLM arguments)
freeVarsCLM (CLMREQUEST _ arguments continuation) = HSet.unions
  (freeVarsLambda continuation : map freeVarsCLM arguments)
freeVarsCLM (CLMRESUME value) = freeVarsCLM value
freeVarsCLM (CLMHANDLE body handler) = HSet.union (freeVarsCLM body)
  (freeVarsHandler handler)
freeVarsCLM (CLMENSURE body finalizer) = HSet.union
  (freeVarsCLM body) (freeVarsCLM finalizer)
freeVarsCLM CLMREF{} = HSet.empty
freeVarsCLM CLMMUTARRAY{} = HSet.empty

freeVarsLambda :: CLMLam -> HSet.HashSet Name
freeVarsLambda (CLMLam vars body) =
  HSet.difference (freeVarsCLM body) (HSet.fromList (map fst vars))
freeVarsLambda (CLMLamCases vars cases) =
  HSet.difference (HSet.unions (map freeVarsCLM cases))
    (HSet.fromList (map fst vars))

freeVarsSequence :: [CLMExpr] -> HSet.HashSet Name
freeVarsSequence [] = HSet.empty
freeVarsSequence (CLMBIND binder value : rest) = HSet.union
  (freeVarsCLM value) (HSet.delete binder (freeVarsSequence rest))
freeVarsSequence (value : rest) = HSet.union
  (freeVarsCLM value) (freeVarsSequence rest)

freeVarsCheck :: CLMPatternCheck -> HSet.HashSet Name
freeVarsCheck (CLMCheckTag _ value) = freeVarsCLM value
freeVarsCheck (CLMCheckLit _ value) = freeVarsCLM value

freeVarsHandler :: CLMHandler -> HSet.HashSet Name
freeVarsHandler handler = HSet.unions
  ( map (freeVarsCLM . snd) (clmHandlerLets handler)
  ++ map (freeVarsCLM . snd) (clmHandlerOperations handler)
  ++ maybe [] (pure . freeVarsCLM . snd) (clmHandlerReturn handler)
  ++ maybe [] (pure . freeVarsCLM) (clmHandlerFinally handler)
  )

-- | Closure tag: reserved tag for closure heap objects.
closureTag :: Int
closureTag = 65535

constructorLayoutId :: Name -> Int -> Int -> LowerM Int
constructorLayoutId name semanticTag fields = getsS $ \state ->
  Map.lookupDefault semanticTag (name, fields)
    (constructorLayoutIds (lsObjectLayouts state))

tupleLayoutId :: Int -> LowerM Int
tupleLayoutId fields = getsS $ \state ->
  Map.lookupDefault 65534 fields (tupleLayoutIds (lsObjectLayouts state))

classLayoutId :: Name -> Int -> Int -> LowerM Int
classLayoutId name semanticTag fields = getsS $ \state ->
  Map.lookupDefault semanticTag (name, fields)
    (classLayoutIds (lsObjectLayouts state))

closureLayoutId :: Int -> LowerM Int
closureLayoutId fields = getsS $ \state ->
  Map.lookupDefault closureTag fields (closureLayoutIds (lsObjectLayouts state))

referenceLayoutId :: ElementOwnership -> ElementCycleCapability -> LowerM Int
referenceLayoutId ownership cycleCapability = getsS $ \state ->
  Map.lookupDefault 0 (ownership, effectiveCycleCapability ownership cycleCapability)
    (referenceLayoutIds (lsObjectLayouts state))

mutableArrayLayoutId
  :: ElementOwnership -> ElementCycleCapability -> LowerM Int
mutableArrayLayoutId ownership cycleCapability = getsS $ \state ->
  Map.lookupDefault 0 (ownership, effectiveCycleCapability ownership cycleCapability)
    (mutableArrayLayoutIds (lsObjectLayouts state))

effectiveCycleCapability
  :: ElementOwnership -> ElementCycleCapability -> ElementCycleCapability
effectiveCycleCapability ImmediateElement _ = AcyclicElement
effectiveCycleCapability CheckedElement _ = CycleCapableElement
effectiveCycleCapability StrongElement capability = capability

immutableArrayLayoutId :: ElementOwnership -> LowerM Int
immutableArrayLayoutId ownership = getsS $ \state ->
  Map.lookupDefault 0 ownership (immutableArrayLayoutIds (lsObjectLayouts state))

-- | Lift a lambda to a top-level function and return a closure object.
-- ALL lambda values use the closure convention:
--   - Lifted function has _cls:ptr as first param (self-passing)
--   - Captures are loaded from _cls fields 1..N inside the body
--   - Closure object: tag=65535, field 0=funcptr, fields 1..N=captures
-- At call sites, closure dispatch loads funcptr and calls with (closure, args...).
liftLambda :: [CLMVar] -> CLMExpr -> LowerM LOperand
liftLambda vars body = do
  typeStorage <- getsS lsTypeStorage
  -- Determine free variables (captures)
  let paramNames = HSet.fromList (map fst vars)
      bodyFVs = freeVarsCLM body
      -- Free vars that aren't lambda params and aren't known functions/externs
  funcMap <- getsS lsFuncMap
  extMap <- getsS lsExternMap
  outerEnv <- getsS lsEnv
  let isKnownFunc n = Map.member n funcMap || Map.member n extMap
                       || "__" `isPrefixOfStr` n  -- runtime/extern functions
      isGeneratedSelf n = "#$effect_worker_self_" `isPrefixOfStr` n
      -- An unbound generated self-name belongs to the closure currently being
      -- lifted. If an outer scope already binds it, this is a nested
      -- continuation and must capture the owning worker closure normally.
      selfReferences = HSet.filter
        (\n -> isGeneratedSelf n && not (Map.member n outerEnv)) bodyFVs
      captures = HSet.toList $ HSet.filter
        (\n -> not (HSet.member n paramNames)
            && not (isKnownFunc n)
            && not (HSet.member n selfReferences)) bodyFVs

  -- Look up types of captured variables from current env
  let captureOps = [(n, case Map.lookup n outerEnv of
                          Just op -> op
                          Nothing -> LVar n LTInt64  -- fallback
                       ) | n <- captures]

  -- Generate unique name for lifted function
  cnt <- getsS lsLiftedCount
  prefix <- getsS lsGlobalPrefix
  modifyS $ \s -> s { lsLiftedCount = cnt + 1 }
  let liftedName = "tulam_" ++ prefix ++ "lambda_" ++ show cnt

  -- Build the uniform closure ABI: _cls first, then one machine word per
  -- source parameter. The CLM binder type is restored in the lifted entry
  -- block before lowering its body.
  let clsParam = ("_cls", LTPtr)
      lamParamBindings =
        [(sourceName, sanitizeName sourceName,
            clmBinderTypeToLType typeStorage binderType)
        | (sourceName, binderType) <- vars]
      lamParams = [(targetName, LTInt64)
        | (_, targetName, _) <- lamParamBindings]
      allParams = clsParam : lamParams

  -- Lower the body in a fresh sub-lowering context
  -- _cls and lambda params are in the initial env; captures will be loaded dynamically
  let bodyEnv = Map.fromList $
        ("_cls", LVar "_cls" LTPtr) :
        [(selfName, LVar "_cls" LTPtr) | selfName <- HSet.toList selfReferences]
  savedState <- getS
  let subState = emptyLowerState
        { lsEnv = bodyEnv
        , lsFuncMap = lsFuncMap savedState
        , lsExternMap = lsExternMap savedState
        , lsCurrentBlock = "entry"
        , lsGlobalPrefix = prefix ++ "lam" ++ show cnt ++ "_"
        , lsLiftedCount = lsLiftedCount savedState  -- share counter
        , lsNullaryAsNull = lsNullaryAsNull savedState
        , lsClassMeta = lsClassMeta savedState
        , lsMutableFunctions = lsMutableFunctions savedState
        , lsTypeStorage = lsTypeStorage savedState
        , lsObjectLayouts = lsObjectLayouts savedState
        }

  result <- liftIO $ runLowerM subState $ do
    forM_ lamParamBindings $ \(sourceName, targetName, valueType) -> do
      let rawValue = LVar targetName LTInt64
      restored <- case valueType of
        LTInt64 -> return rawValue
        LTWord64 -> return (LVar targetName LTWord64)
        _ -> coerceArg rawValue valueType
      bindVar sourceName restored

    -- Load captures from _cls (self) parameter: fields 1..N
    forM_ (zip [1..] captureOps) $ \(i, (capName, capOp)) -> do
      let capTy = operandType capOp
      rawVal <- emitFresh ("cap_" ++ sanitizeName capName ++ "_")
                  LTInt64 (LLoad (LVar "_cls" LTPtr) i LTInt64)
      -- Coerce from i64 to the capture's original type
      capVal <- if capTy == LTInt64 || capTy == LTWord64
                then return rawVal
                else coerceArg rawVal capTy
      bindVar capName capVal

    resultOp <- lowerExpr body
    closureResult <- if operandType resultOp == LTVoid
      then return (LLitInt 0 LTInt64)
      else coerceToI64ForStore resultOp
    st <- getS
    let terminator = LRet closureResult
        finalBlock = LBlock (lsCurrentBlock st) (reverse (lsCurrentInstrs st)) terminator
        allBlocks = reverse (finalBlock : lsBlocks st)
    return (allBlocks, reverse (lsGlobals st), lsLiftedFuncs st, lsLiftedCount st)

  case result of
    Left (LowerError err) -> throwL $ "in lifted lambda: " ++ err
    Right ((blocks, globals, subLifted, newCount), _) -> do
      let liftedAttrs = computeFuncAttrs blocks
          liftedFunc = LFunction liftedName allParams LTInt64 blocks False liftedAttrs
      -- Add lifted function and any sub-lifted functions + globals to state
      modifyS $ \s -> s
        { lsLiftedFuncs = liftedFunc : subLifted ++ lsLiftedFuncs s
        , lsGlobals = globals ++ lsGlobals s
        , lsLiftedCount = newCount
        }

      -- Allocate closure object: field 0 = funcptr, fields 1..N = captures
      let nFields = 1 + length captureOps  -- funcptr + captures
      when (nFields > 255) $ throwL $
        "closure retains " ++ show (length captureOps)
          ++ " captures; native object layout supports at most 254 captures"
      layoutId <- closureLayoutId nFields
      clsObj <- emitFresh "cls_" LTPtr (LAllocInline layoutId nFields)

      -- Store function pointer in field 0 (ptrtoint @liftedName to i64)
      fpAsI64 <- emitFresh "fp_" LTInt64 (LPtrToInt (LFuncRef liftedName) LTInt64)
      void $ emitFresh "_sfp_" LTVoid (LStore fpAsI64 clsObj 0)

      -- Store captured values in fields 1..N
      forM_ (zip [1..] captureOps) $ \(i, (_capName, capOp)) -> do
        val64 <- coerceToI64ForStore capOp
        void $ emitFresh "_sc_" LTVoid (LStore val64 clsObj i)

      return clsObj
  where
    isPrefixOfStr prefix' str = take (length prefix') str == prefix'

clmBinderTypeToLType :: TypeStorageMap -> CLMExpr -> LType
clmBinderTypeToLType typeStorage binderType = case binderType of
  CLMID typeName -> Map.lookupDefault LTPtr typeName typeStorage
  CLMTYPED _ valueType -> clmBinderTypeToLType typeStorage valueType
  -- Parameterized carriers, Pi values, and aggregates use the provider's
  -- pointer default unless a target operation specializes their payload.
  _ -> LTPtr

-- ============================================================================
-- Tail Call Optimization
-- ============================================================================

-- | Check if the last instruction in a block is a call whose result is
-- directly returned. If so, replace call+ret with musttail call terminator.
-- This converts O(n) stack recursive functions to O(1) stack.
optimizeTailCall :: [(Name, LInstr)] -> LOperand -> LType
                 -> ([(Name, LInstr)], LTerminator)
optimizeTailCall instrs retOp retTy =
    case (reverse instrs, retOp) of
        ((callName, LCall fn args callRetTy) : restRev, LVar varName _)
            | callName == varName && callRetTy == retTy ->
                if callRetTy == LTVoid || retTy == LTVoid
                then (reverse restRev, LTailCallVoid fn args)
                else (reverse restRev, LTailCall fn args callRetTy)
        _ -> (instrs, if retTy == LTVoid || operandType retOp == LTVoid
                       then LRetVoid
                       else LRet retOp)

-- | Optimize tail calls across all blocks in a function.
-- Handles both simple cases (call immediately before ret) and
-- complex cases (call → trampoline chain → merge block with phi+ret).
--
-- After converting calls to tail calls, cleans up dead phi sources and
-- removes unreachable blocks.
optimizeTailCalls :: [LBlock] -> [LBlock]
optimizeTailCalls blocks =
    let -- Phase 1: Find variables that flow to return via phi nodes
        tailVars = findTailReturnVars blocks
        -- Phase 2: Convert eligible calls to tail calls
        optimized = map (optimizeBlock tailVars) blocks
        -- Phase 3: Find blocks that now end with tail calls (no longer branch out)
        tailCallBlocks = HSet.fromList [lblockName b | b <- optimized, isTailCallTerm (lblockTerm b)]
        -- Phase 4: Clean up phi nodes and remove dead blocks
        cleaned = removeDeadPhiSources tailCallBlocks optimized
    in cleaned
  where
    isTailCallTerm (LTailCall _ _ _) = True
    isTailCallTerm (LTailCallVoid _ _) = True
    isTailCallTerm _ = False

    -- Find variables that flow directly to a return (possibly through phi nodes).
    findTailReturnVars :: [LBlock] -> HSet.HashSet Name
    findTailReturnVars bs =
        HSet.fromList $ concatMap findInBlock bs
      where
        findInBlock (LBlock _ instrs (LRet (LVar retName _))) =
            case [sources | (n, LPhi sources _) <- instrs, n == retName] of
                [sources] -> [vn | (LVar vn _, _) <- sources]
                _ -> [retName]
        findInBlock _ = []

    -- Find the function-level return type from the first ret in any block
    funcRetTy = case [ty | LBlock _ _ (LRet (LVar _ ty)) <- blocks] ++
                     [ty | LBlock _ _ (LRet op) <- blocks, let ty = operandType op] of
                  (ty:_) -> Just ty
                  []     -> Nothing

    -- Only promote to tail call if the call return type matches the function return type
    typeMatches crt = case funcRetTy of
      Nothing -> True
      Just frt -> crt == frt

    -- Optimize a single block
    optimizeBlock :: HSet.HashSet Name -> LBlock -> LBlock
    optimizeBlock _ block@(LBlock bname instrs (LRet (LVar retName _retTy'))) =
        case reverse instrs of
            (cn, LCall fn args crt) : restRev | cn == retName && typeMatches crt ->
                LBlock bname (reverse restRev) (LTailCall fn args crt)
            _ -> block
    optimizeBlock _ (LBlock bname instrs LRetVoid) =
        case reverse instrs of
            (_, LCall fn args LTVoid) : restRev ->
                LBlock bname (reverse restRev) (LTailCallVoid fn args)
            _ -> LBlock bname instrs LRetVoid
    optimizeBlock tailVars (LBlock bname instrs (LBr target)) =
        case reverse instrs of
            -- Non-void call whose result flows to return — check type compatibility
            (cn, LCall fn args crt) : restRev
              | HSet.member cn tailVars
              , typeMatches crt
              , flowsDirectlyToReturn cn target ->
                LBlock bname (reverse restRev) (LTailCall fn args crt)
            -- Void call as last instruction before branch to merge/trampoline
            (_, LCall fn args LTVoid) : restRev | mergesIntoVoidRet target ->
                LBlock bname (reverse restRev) (LTailCallVoid fn args)
            _ -> LBlock bname instrs (LBr target)
    optimizeBlock _ block = block

    -- A value being returned somewhere downstream is not enough to make its
    -- producer a tail call: the intervening CFG may still use it (for example,
    -- as the storage allocated before a generated-array loop). Only cross
    -- work-free trampoline and merge blocks here. Phi/copy nodes merely route
    -- SSA values and therefore preserve tail position.
    flowsDirectlyToReturn :: Name -> Name -> Bool
    flowsDirectlyToReturn callName = go HSet.empty (HSet.singleton callName)
      where
        go visited routedNames target
          | HSet.member target visited = False
          | otherwise = case find ((== target) . lblockName) blocks of
              Nothing -> False
              Just (LBlock _ instrs term)
                | all isRoutingInstruction instrs ->
                  let routedNames' = foldl' routeInstruction routedNames instrs
                  in case term of
                    LBr next -> go (HSet.insert target visited) routedNames' next
                    LRet (LVar resultName _) -> HSet.member resultName routedNames'
                    _ -> False
                | otherwise -> False

        isRoutingInstruction (_, LPhi _ _) = True
        isRoutingInstruction (_, LCopy _) = True
        isRoutingInstruction _ = False

        routeInstruction names (resultName, LPhi sources _)
          | any (isRoutedOperand names . fst) sources = HSet.insert resultName names
        routeInstruction names (resultName, LCopy source)
          | isRoutedOperand names source = HSet.insert resultName names
        routeInstruction names _ = names

        isRoutedOperand names (LVar sourceName _) = HSet.member sourceName names
        isRoutedOperand _ _ = False

    -- Check if a target label ultimately reaches ret void (through trampoline chains)
    mergesIntoVoidRet :: Name -> Bool
    mergesIntoVoidRet = go HSet.empty
      where
        go visited target
          | HSet.member target visited = False
          | otherwise =
              any (\b -> lblockName b == target &&
                    null (lblockInstrs b) &&
                    case lblockTerm b of
                      LBr next -> go (HSet.insert target visited) next
                      LRetVoid -> True
                      _ -> False) blocks

    -- Remove phi sources that come from blocks that now do tail calls
    -- (since those blocks no longer branch to the merge block).
    -- Also remove trampoline blocks that are now unreachable.
    removeDeadPhiSources :: HSet.HashSet Name -> [LBlock] -> [LBlock]
    removeDeadPhiSources tcBlocks bs =
        let -- Trampoline blocks whose predecessors are now tail-calling
            -- A trampoline is: empty instrs + unconditional branch
            deadTrampolines = HSet.fromList
                [lblockName b | b <- bs
                , null (lblockInstrs b)
                , case lblockTerm b of LBr _ -> True; _ -> False
                -- Trampoline is dead if it has no live predecessors
                -- (predecessors either became tail calls or don't exist)
                , let preds = findPredecessors (lblockName b) bs
                , all (\p -> HSet.member p tcBlocks) preds
                ]
            allDead = HSet.union tcBlocks deadTrampolines
            -- Clean phi nodes: remove sources from dead blocks
            cleanedBlocks = map (cleanPhis allDead) bs
            -- Remove dead trampoline blocks (but keep tail-call blocks!)
            filtered = filter (\b -> not (HSet.member (lblockName b) deadTrampolines)) cleanedBlocks
        in filtered

    -- Find predecessor block names that branch to a given label
    findPredecessors :: Name -> [LBlock] -> [Name]
    findPredecessors target = concatMap (\b ->
        if branchesTo (lblockTerm b) target then [lblockName b] else [])
      where
        branchesTo (LBr t) tgt = t == tgt
        branchesTo (LCondBr _ t f) tgt = t == tgt || f == tgt
        branchesTo (LSwitch _ def cases) tgt = def == tgt || any (\(_, l) -> l == tgt) cases
        branchesTo _ _ = False

    -- Remove phi sources from dead/tail-calling blocks
    cleanPhis :: HSet.HashSet Name -> LBlock -> LBlock
    cleanPhis deadBlocks (LBlock bname instrs term) =
        LBlock bname (map cleanInstr instrs) term
      where
        cleanInstr (n, LPhi sources ty) =
            let sources' = filter (\(_, fromLabel) -> not (HSet.member fromLabel deadBlocks)) sources
            in case sources' of
                [(op, _)] -> (n, LCopy op)  -- Single source: degenerate phi → copy
                _         -> (n, LPhi sources' ty)
        cleanInstr x = x
