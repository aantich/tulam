-- | Give every definition in an LIR module an artifact-local symbol name.
--
-- A persistent native loader may retain several generations of the same
-- Tulam declaration.  Namespacing definitions keeps those generations
-- independent without changing semantic identities or provider lookup.
module Backends.LLVM.LIRNamespace
  ( namespaceLIRModule
  , namespacedSymbol
  ) where

import Backends.LLVM.LIR
import Surface (Name)

import qualified Data.Set as Set

namespacedSymbol :: String -> Name -> Name
namespacedSymbol prefix name = prefix ++ name

namespaceLIRModule :: String -> LModule -> LModule
namespaceLIRModule prefix lirModule = lirModule
  { lmodName = namespacedSymbol prefix (lmodName lirModule)
  , lmodGlobals = map renameGlobal (lmodGlobals lirModule)
  , lmodFuncs = map renameFunction (lmodFuncs lirModule)
  }
  where
    functionNames = Set.fromList (map lfuncName (lmodFuncs lirModule))
    globalNames = Set.fromList (map globalName (lmodGlobals lirModule))

    renameDefinition name
      | name `Set.member` functionNames = namespacedSymbol prefix name
      | otherwise = name

    renameGlobalReference name
      | name `Set.member` globalNames = namespacedSymbol prefix name
      | otherwise = name

    renameGlobal global = case global of
      LGlobalString name value ->
        LGlobalString (namespacedSymbol prefix name) value
      LGlobalCString name value ->
        LGlobalCString (namespacedSymbol prefix name) value
      LGlobalInt name value valueType ->
        LGlobalInt (namespacedSymbol prefix name) value valueType

    renameFunction function = function
      { lfuncName = namespacedSymbol prefix (lfuncName function)
      , lfuncBlocks = map renameBlock (lfuncBlocks function)
      }

    renameBlock block = block
      { lblockInstrs =
          [(name, renameInstruction instruction)
          | (name, instruction) <- lblockInstrs block]
      , lblockTerm = renameTerminator (lblockTerm block)
      }

    renameInstruction instruction = case instruction of
      LAdd left right -> LAdd (renameOperand left) (renameOperand right)
      LSub left right -> LSub (renameOperand left) (renameOperand right)
      LMul left right -> LMul (renameOperand left) (renameOperand right)
      LDiv left right -> LDiv (renameOperand left) (renameOperand right)
      LRem left right -> LRem (renameOperand left) (renameOperand right)
      LUDiv left right -> LUDiv (renameOperand left) (renameOperand right)
      LURem left right -> LURem (renameOperand left) (renameOperand right)
      LNeg value -> LNeg (renameOperand value)
      LFAdd left right -> LFAdd (renameOperand left) (renameOperand right)
      LFSub left right -> LFSub (renameOperand left) (renameOperand right)
      LFMul left right -> LFMul (renameOperand left) (renameOperand right)
      LFDiv left right -> LFDiv (renameOperand left) (renameOperand right)
      LFNeg value -> LFNeg (renameOperand value)
      LICmpEq left right -> LICmpEq (renameOperand left) (renameOperand right)
      LICmpNe left right -> LICmpNe (renameOperand left) (renameOperand right)
      LICmpLt left right -> LICmpLt (renameOperand left) (renameOperand right)
      LICmpLe left right -> LICmpLe (renameOperand left) (renameOperand right)
      LICmpGt left right -> LICmpGt (renameOperand left) (renameOperand right)
      LICmpGe left right -> LICmpGe (renameOperand left) (renameOperand right)
      LICmpULt left right -> LICmpULt (renameOperand left) (renameOperand right)
      LICmpULe left right -> LICmpULe (renameOperand left) (renameOperand right)
      LICmpUGt left right -> LICmpUGt (renameOperand left) (renameOperand right)
      LICmpUGe left right -> LICmpUGe (renameOperand left) (renameOperand right)
      LFCmpEq left right -> LFCmpEq (renameOperand left) (renameOperand right)
      LFCmpNe left right -> LFCmpNe (renameOperand left) (renameOperand right)
      LFCmpLt left right -> LFCmpLt (renameOperand left) (renameOperand right)
      LFCmpLe left right -> LFCmpLe (renameOperand left) (renameOperand right)
      LFCmpGt left right -> LFCmpGt (renameOperand left) (renameOperand right)
      LFCmpGe left right -> LFCmpGe (renameOperand left) (renameOperand right)
      LAnd left right -> LAnd (renameOperand left) (renameOperand right)
      LOr left right -> LOr (renameOperand left) (renameOperand right)
      LXor left right -> LXor (renameOperand left) (renameOperand right)
      LShl left right -> LShl (renameOperand left) (renameOperand right)
      LAShr left right -> LAShr (renameOperand left) (renameOperand right)
      LLShr left right -> LLShr (renameOperand left) (renameOperand right)
      LReuseOrAlloc candidate layout fields ->
        LReuseOrAlloc (renameOperand candidate) layout fields
      LStore object value index ->
        LStore (renameOperand object) (renameOperand value) index
      LReplaceField object value index ->
        LReplaceField (renameOperand object) (renameOperand value) index
      LLoad object index valueType ->
        LLoad (renameOperand object) index valueType
      LLoadOwned object index ->
        LLoadOwned (renameOperand object) index
      LLoadUnmanaged object index valueType ->
        LLoadUnmanaged (renameOperand object) index valueType
      LGetTag object -> LGetTag (renameOperand object)
      LTagEquals tag object -> LTagEquals tag (renameOperand object)
      LLayoutEquals layouts object ->
        LLayoutEquals layouts (renameOperand object)
      LFree object -> LFree (renameOperand object)
      LRetain object -> LRetain (renameOperand object)
      LRelease object -> LRelease (renameOperand object)
      LRetainChecked object -> LRetainChecked (renameOperand object)
      LReleaseChecked object -> LReleaseChecked (renameOperand object)
      LPromoteShared object -> LPromoteShared (renameOperand object)
      LStoreRaw pointer value valueType ->
        LStoreRaw (renameOperand pointer) (renameOperand value) valueType
      LLoadRaw pointer valueType -> LLoadRaw (renameOperand pointer) valueType
      LGepLoad pointer index valueType ->
        LGepLoad (renameOperand pointer) (renameOperand index) valueType
      LGepStore pointer index value valueType ->
        LGepStore (renameOperand pointer) (renameOperand index)
          (renameOperand value) valueType
      LIsNull value -> LIsNull (renameOperand value)
      LIsNotNull value -> LIsNotNull (renameOperand value)
      LCall name arguments resultType ->
        LCall (renameDefinition name) (map renameOperand arguments) resultType
      LCallPtr function arguments resultType ->
        LCallPtr (renameOperand function) (map renameOperand arguments) resultType
      LSext value resultType -> LSext (renameOperand value) resultType
      LZext value resultType -> LZext (renameOperand value) resultType
      LTrunc value resultType -> LTrunc (renameOperand value) resultType
      LSIToFP value resultType -> LSIToFP (renameOperand value) resultType
      LFPToSI value resultType -> LFPToSI (renameOperand value) resultType
      LFPExt value resultType -> LFPExt (renameOperand value) resultType
      LFPTrunc value resultType -> LFPTrunc (renameOperand value) resultType
      LBitcast value resultType -> LBitcast (renameOperand value) resultType
      LIntToPtr value -> LIntToPtr (renameOperand value)
      LPtrToInt value resultType -> LPtrToInt (renameOperand value) resultType
      LPhi incoming resultType ->
        LPhi [(renameOperand value, label) | (value, label) <- incoming] resultType
      LCopy value -> LCopy (renameOperand value)
      unchanged -> unchanged

    renameTerminator terminator = case terminator of
      LRet value -> LRet (renameOperand value)
      LCondBr condition trueLabel falseLabel ->
        LCondBr (renameOperand condition) trueLabel falseLabel
      LSwitch value defaultLabel alternatives ->
        LSwitch (renameOperand value) defaultLabel alternatives
      LTailCall name arguments resultType ->
        LTailCall (renameDefinition name) (map renameOperand arguments) resultType
      LTailCallVoid name arguments ->
        LTailCallVoid (renameDefinition name) (map renameOperand arguments)
      unchanged -> unchanged

    renameOperand operand = case operand of
      LLitString name value -> LLitString (renameGlobalReference name) value
      LLitCString name value -> LLitCString (renameGlobalReference name) value
      LFuncRef name -> LFuncRef (renameDefinition name)
      unchanged -> unchanged
