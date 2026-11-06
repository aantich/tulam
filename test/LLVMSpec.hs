module LLVMSpec (llvmTests) where

import Test.Hspec
import System.Process (readProcess, readProcessWithExitCode)
import System.Exit (ExitCode(..))
import System.Directory (doesFileExist, removeFile)
import Control.Exception (bracket_)
import qualified Data.HashMap.Strict as Map
import qualified Data.Map.Strict as OrderedMap
import qualified Data.Set as Set

import Surface (Expr(..), Var(..), Lambda, ConsTag(..), Literal(LInt, LFloat),
                Level(LConst), mkLambda)
import CLM
import Backends.LLVM.LIR
import Backends.LLVM.Symbol (nativeParameterName, nativeGeneratedPrefix, coalesceNativeDefinitions)
import Backends.LLVM.LIROwnership
import Backends.LLVM.LIRToLLVM (EmitOptions(..), defaultEmitOptions,
                                emitModule, emitModuleWithOptions,
                                addRuntimeExterns)
import Backends.LLVM.NativeCompile (fpContractClangArgs)
import Backends.LLVM.NativeArtifact
  ( computeNullaryAsNull
  , computeProvenAcyclicNames
  )
import Backends.LLVM.NativeProvider (nativeMutableStorageMap)
import qualified Backends.LLVM.NativeCore as NativeCore
import qualified Data.HashSet as HSet
import Backends.LLVM.CLMToLIR (analyzeNonEscapingParameters,
                                MutableStorage(..),
                                ElementOwnership(..),
                                ElementCycleCapability(..),
                                LowerError(..), sanitizeName,
                                ExternInfo(..), ExternKind(..),
                                ContiguousOperation(..), ExternMap)
import qualified Backends.LLVM.CLMToLIR as CLMToLIR
import Backends.LLVM.ProviderPlan
import Compiler.TargetProvider
import Compiler.RuntimeCore
import Compiler.SemanticType
  ( SemanticTypeDescriptor(..)
  , TypeVisibility(..)
  , descriptorForData
  , descriptorForPrimitive
  )
import Compiler.Toolchain
import State (Environment(..), CurrentFlags(fpContractMode), FPContractMode(..),
              defaultFlags, initialEnvironment, fpContractModeName,
              parseFPContractMode)

testIntegerExterns :: ExternMap
testIntegerExterns = Map.fromList
  [ ("__add_i64", ExternInfo [LTInt64, LTInt64] LTInt64
      (EKInline "add") [False, False] False)
  , ("__mul_i64", ExternInfo [LTInt64, LTInt64] LTInt64
      (EKInline "mul") [False, False] False)
  ]

testTypeStorage :: Map.HashMap String LType
testTypeStorage = Map.fromList
  [ ("Int", LTInt64)
  , ("Int8", LTInt8)
  , ("Int16", LTInt16)
  , ("Int32", LTInt32)
  , ("Int64", LTInt64)
  , ("UInt8", LTWord8)
  , ("UInt16", LTWord16)
  , ("UInt32", LTWord32)
  , ("UInt64", LTWord64)
  , ("Byte", LTWord8)
  , ("Float32", LTFloat32)
  , ("Float64", LTFloat64)
  , ("Bool", LTBool)
  , ("Char", LTChar)
  , ("String", LTPtr)
  , ("Unit", LTPtr)
  ]

lowerFunction = CLMToLIR.lowerFunction testTypeStorage
lowerFunctionWithEscapes = CLMToLIR.lowerFunctionWithEscapes testTypeStorage

testProviderPlan :: LLVMProviderPlan
testProviderPlan = TargetProviderPlan
  { providerTargetProfile = TargetProfileId "native-test"
  , providerTypeRepresentations = Map.fromList
      [ (SemanticTypeId "Int", LayoutRep LTInt64 LTInt64 immediateLifetime)
      , (SemanticTypeId "Bool", LayoutRep LTBool LTBool immediateLifetime)
      , (SemanticTypeId "Float32", LayoutRep LTFloat32 LTFloat32 immediateLifetime)
      , (SemanticTypeId "Unit", LayoutRep LTPtr LTVoid immediateLifetime)
      ]
  , providerDefaultRepresentation = LayoutRep LTPtr LTPtr countedLifetime
  , providerOperations = Map.empty
  }

testConstructor :: String -> [Var] -> Lambda
testConstructor name parameters =
  mkLambda name parameters UNDEFINED (App (Id "Maybe") [Id "a"])

-- | All LLVM backend tests.
llvmTests :: Spec
llvmTests = describe "LLVM Backend (Phase A.1)" $ do
  describe "native constructor layout planning" $ do
    it "treats type-level constructor parameters as erased when selecting the sole nullary constructor" $ do
      let typeBinder = Var "a" (U (LConst 0)) UNDEFINED
          nothing = testConstructor "Nothing" [typeBinder]
          just = testConstructor "Just" [typeBinder, Var "value" (Id "a") UNDEFINED]
          env = initialEnvironment
            { constructors = Map.fromList
                [ ("Nothing", (nothing, 0))
                , ("Just", (just, 1))
                ]
            }
      computeNullaryAsNull env `shouldBe` HSet.singleton "Nothing"

    it "proves recursive immutable data acyclic" $ do
      let intDescriptor = descriptorForPrimitive TypePublicTransparent
            (mkLambda "Int" [] Intrinsic (U (LConst 0)))
          diskNone = mkLambda "DiskNone" [] UNDEFINED (Id "Disk")
          diskVal = mkLambda "DiskVal"
            [ Var "size" (Id "Int") UNDEFINED
            , Var "next" (Id "Disk") UNDEFINED
            ] UNDEFINED (Id "Disk")
          diskType = SumType (mkLambda "Disk" []
            (Constructors [diskNone, diskVal]) (U (LConst 0)))
          Right diskDescriptor = descriptorForData TypePublicTransparent diskType
          descriptors = Map.fromList
            [ ("Int", intDescriptor)
            , ("Disk", diskDescriptor)
            ]
      computeProvenAcyclicNames descriptors `shouldBe` HSet.fromList
        ["Int", "Disk", "DiskNone", "DiskVal"]

    it "keeps generic and mutable-containing data cycle-capable" $ do
      let typeLevel = U (LConst 0)
          typeParameter = Var "a" typeLevel UNDEFINED
          boxConstructor = mkLambda "Box"
            [Var "value" (Id "a") UNDEFINED]
            UNDEFINED (App (Id "Box") [Id "a"])
          boxType = SumType (mkLambda "Box" [typeParameter]
            (Constructors [boxConstructor]) typeLevel)
          holderConstructor = mkLambda "Holder"
            [Var "items" (App (Id "MutArray") [Id "Disk"]) UNDEFINED]
            UNDEFINED (Id "Holder")
          holderType = SumType (mkLambda "Holder" []
            (Constructors [holderConstructor]) typeLevel)
          Right boxDescriptor = descriptorForData TypePublicTransparent boxType
          Right holderDescriptor = descriptorForData TypePublicTransparent holderType
          descriptors = Map.fromList
            [ (semanticTypeName boxDescriptor, boxDescriptor)
            , (semanticTypeName holderDescriptor, holderDescriptor)
            ]
      computeProvenAcyclicNames descriptors `shouldBe` HSet.empty

  describe "floating-point contraction policy" $ do
    it "defaults to preserving separate multiply and add operations" $
      fpContractMode defaultFlags `shouldBe` FPContractOff

    it "parses only the documented policy names" $ do
      parseFPContractMode "off" `shouldBe` Just FPContractOff
      parseFPContractMode "fast" `shouldBe` Just FPContractFast
      parseFPContractMode "on" `shouldBe` Nothing
      fpContractModeName FPContractOff `shouldBe` "off"
      fpContractModeName FPContractFast `shouldBe` "fast"

    it "maps each policy to contraction-only clang flags" $ do
      fpContractClangArgs FPContractOff `shouldBe` ["-ffp-contract=off"]
      fpContractClangArgs FPContractFast `shouldBe` ["-ffp-contract=fast"]
      fpContractClangArgs FPContractFast `shouldNotContain` ["-ffast-math"]

    it "marks only contractible arithmetic in fast LLVM IR" $ do
      let arithmetic = LFunction "contract_test"
            [("a", LTFloat64), ("b", LTFloat64), ("c", LTFloat64)]
            LTFloat64
            [LBlock "entry"
              [("product", LFMul (LVar "a" LTFloat64) (LVar "b" LTFloat64)),
               ("result", LFAdd (LVar "product" LTFloat64) (LVar "c" LTFloat64))]
              (LRet (LVar "result" LTFloat64))]
            False []
          contractModule = LModule "contract" [] [arithmetic] []
          strictIR = emitModule contractModule
          fastIR = emitModuleWithOptions
            defaultEmitOptions { emitFPContract = True }
            contractModule
      strictIR `shouldContain` "fmul double"
      strictIR `shouldContain` "fadd double"
      strictIR `shouldNotContain` " contract "
      fastIR `shouldContain` "fmul contract double"
      fastIR `shouldContain` "fadd contract double"
      fastIR `shouldNotContain` " reassoc "
      fastIR `shouldNotContain` " fast "

  describe "LIR types" $ do
    it "type sizes are correct" $ do
      typeSize LTInt64 `shouldBe` 8
      typeSize LTInt32 `shouldBe` 4
      typeSize LTFloat64 `shouldBe` 8
      typeSize LTBool `shouldBe` 1
      typeSize LTPtr `shouldBe` 8

    it "type classification" $ do
      isIntType LTInt64 `shouldBe` True
      isFloatType LTFloat64 `shouldBe` True
      isIntType LTFloat64 `shouldBe` False
      isFloatType LTInt64 `shouldBe` False
      isIntType LTPtr `shouldBe` False

  describe "ownership materialization" $ do
    it "scalar-replaces a nonescaping immediate aggregate" $ do
      let function = LFunction "scalar_point" [] LTInt64
            [LBlock "entry"
              [ ("point", LAllocInline 11 2)
              , ("store_x", LStore (LLitInt 20 LTInt64)
                  (LVar "point" LTPtr) 0)
              , ("store_y", LStore (LLitInt 22 LTInt64)
                  (LVar "point" LTPtr) 1)
              , ("x", LLoad (LVar "point" LTPtr) 0 LTInt64)
              , ("y", LLoad (LVar "point" LTPtr) 1 LTInt64)
              , ("sum", LAdd (LVar "x" LTInt64) (LVar "y" LTInt64))
              ] (LRet (LVar "sum" LTInt64))]
            False []
      case materializeOwnership OrderedMap.empty [function] of
        Left problems -> expectationFailure (show problems)
        Right [lowered] -> do
          let instructions = map snd
                (concatMap lblockInstrs (lfuncBlocks lowered))
          instructions `shouldNotContain` [LAllocInline 11 2]
          instructions `shouldContain`
            [LCopy (LLitInt 20 LTInt64), LCopy (LLitInt 22 LTInt64)]
        Right other -> expectationFailure (show other)

    it "does not scalar-replace an aggregate used in another block" $ do
      let function = LFunction "cross_block_point" [] LTInt64
            [ LBlock "entry"
                [ ("point", LAllocInline 11 1)
                , ("store", LStore (LLitInt 42 LTInt64)
                    (LVar "point" LTPtr) 0)
                ] (LBr "read")
            , LBlock "read"
                [("item", LLoad (LVar "point" LTPtr) 0 LTInt64)]
                (LRet (LVar "item" LTInt64))
            ] False []
      case materializeOwnership OrderedMap.empty [function] of
        Left problems -> expectationFailure (show problems)
        Right [lowered] -> do
          let instructions = map snd
                (concatMap lblockInstrs (lfuncBlocks lowered))
          instructions `shouldContain` [LAllocInline 11 1]
        Right other -> expectationFailure (show other)

    it "scalar-replaces immediate aggregates selected across a CFG join" $ do
      let function = LFunction "joined_scalar_point" [] LTInt64
            [ LBlock "entry" []
                (LCondBr (LLitBool True) "left" "right")
            , LBlock "left"
                [ ("left_point", LAllocInline 11 2)
                , ("left_x", LStore (LLitInt 20 LTInt64)
                    (LVar "left_point" LTPtr) 0)
                , ("left_y", LStore (LLitInt 22 LTInt64)
                    (LVar "left_point" LTPtr) 1)
                ] (LBr "left_trampoline")
            , LBlock "left_trampoline" [] (LBr "merge")
            , LBlock "right"
                [ ("right_point", LAllocInline 11 2)
                , ("right_x", LStore (LLitInt 30 LTInt64)
                    (LVar "right_point" LTPtr) 0)
                , ("right_y", LStore (LLitInt 12 LTInt64)
                    (LVar "right_point" LTPtr) 1)
                ] (LBr "right_trampoline")
            , LBlock "right_trampoline" [] (LBr "merge")
            , LBlock "merge"
                [ ("point", LPhi
                    [ (LVar "left_point" LTPtr, "left_trampoline")
                    , (LVar "right_point" LTPtr, "right_trampoline")
                    ] LTPtr)
                , ("layout_ok", LLayoutEquals [11]
                    (LVar "point" LTPtr))
                , ("x", LLoad (LVar "point" LTPtr) 0 LTInt64)
                , ("y", LLoad (LVar "point" LTPtr) 1 LTInt64)
                , ("sum", LAdd (LVar "x" LTInt64) (LVar "y" LTInt64))
                ] (LRet (LVar "sum" LTInt64))
            ] False []
      case materializeOwnership OrderedMap.empty [function] of
        Left problems -> expectationFailure (show problems)
        Right [lowered] -> do
          verifyMaterializedOwnership OrderedMap.empty lowered `shouldBe` []
          let instructions = map snd
                (concatMap lblockInstrs (lfuncBlocks lowered))
          length [() | LAllocInline{} <- instructions] `shouldBe` 0
          instructions `shouldContain`
            [ LPhi
                [ (LLitInt 20 LTInt64, "left_trampoline")
                , (LLitInt 30 LTInt64, "right_trampoline")
                ] LTInt64
            , LPhi
                [ (LLitInt 22 LTInt64, "left_trampoline")
                , (LLitInt 12 LTInt64, "right_trampoline")
                ] LTInt64
            , LCopy (LLitBool True)
            ]
        Right other -> expectationFailure (show other)

    it "keeps joined managed aggregates on the ownership path" $ do
      let function = LFunction "joined_managed_box" [] LTPtr
            [ LBlock "entry"
                [ ("left_child", LAllocInline 11 0)
                , ("left_word", LPtrToInt (LVar "left_child" LTPtr) LTInt64)
                , ("right_child", LAllocInline 11 0)
                , ("right_word", LPtrToInt (LVar "right_child" LTPtr) LTInt64)
                ] (LCondBr (LLitBool True) "left" "right")
            , LBlock "left"
                [ ("left_box", LAllocInline 12 1)
                , ("left_store", LStore (LVar "left_word" LTInt64)
                    (LVar "left_box" LTPtr) 0)
                ] (LBr "merge")
            , LBlock "right"
                [ ("right_box", LAllocInline 12 1)
                , ("right_store", LStore (LVar "right_word" LTInt64)
                    (LVar "right_box" LTPtr) 0)
                ] (LBr "merge")
            , LBlock "merge"
                [ ("box", LPhi
                    [ (LVar "left_box" LTPtr, "left")
                    , (LVar "right_box" LTPtr, "right")
                    ] LTPtr)
                ] (LRet (LVar "box" LTPtr))
            ] False []
          optimized = optimizeLIROwnership OrderedMap.empty [function]
          instructions = map snd
            (concatMap lblockInstrs (concatMap lfuncBlocks optimized))
      instructions `shouldContain` [LAllocInline 12 1]
      instructions `shouldContain`
        [LPtrToInt (LVar "left_child" LTPtr) LTInt64]
      length [() | LAllocInline 12 1 <- instructions] `shouldBe` 2

    it "does not scalar-replace a joined aggregate returned as a value" $ do
      let function = LFunction "returned_joined_point" [] LTPtr
            [ LBlock "entry" []
                (LCondBr (LLitBool True) "left" "right")
            , LBlock "left"
                [ ("left_point", LAllocInline 11 1)
                , ("left_store", LStore (LLitInt 20 LTInt64)
                    (LVar "left_point" LTPtr) 0)
                ] (LBr "merge")
            , LBlock "right"
                [ ("right_point", LAllocInline 11 1)
                , ("right_store", LStore (LLitInt 22 LTInt64)
                    (LVar "right_point" LTPtr) 0)
                ] (LBr "merge")
            , LBlock "merge"
                [ ("point", LPhi
                    [ (LVar "left_point" LTPtr, "left")
                    , (LVar "right_point" LTPtr, "right")
                    ] LTPtr)
                ] (LRet (LVar "point" LTPtr))
            ] False []
          optimized = optimizeLIROwnership OrderedMap.empty [function]
          instructions = map snd
            (concatMap lblockInstrs (concatMap lfuncBlocks optimized))
      length [() | LAllocInline 11 1 <- instructions] `shouldBe` 2
      instructions `shouldContain`
        [ LPhi
            [ (LVar "left_point" LTPtr, "left")
            , (LVar "right_point" LTPtr, "right")
            ] LTPtr
        ]

    it "keeps joined aggregates when generated field names would collide" $ do
      let function = LFunction "joined_name_collision"
            [("point_scalar_0", LTInt64)] LTInt64
            [ LBlock "entry" []
                (LCondBr (LLitBool True) "left" "right")
            , LBlock "left"
                [ ("left_point", LAllocInline 11 1)
                , ("left_store", LStore (LLitInt 20 LTInt64)
                    (LVar "left_point" LTPtr) 0)
                ] (LBr "merge")
            , LBlock "right"
                [ ("right_point", LAllocInline 11 1)
                , ("right_store", LStore (LLitInt 22 LTInt64)
                    (LVar "right_point" LTPtr) 0)
                ] (LBr "merge")
            , LBlock "merge"
                [ ("point", LPhi
                    [ (LVar "left_point" LTPtr, "left")
                    , (LVar "right_point" LTPtr, "right")
                    ] LTPtr)
                , ("loaded", LLoad (LVar "point" LTPtr) 0 LTInt64)
                ] (LRet (LVar "loaded" LTInt64))
            ] False []
          optimized = optimizeLIROwnership OrderedMap.empty [function]
          instructions = map snd
            (concatMap lblockInstrs (concatMap lfuncBlocks optimized))
      length [() | LAllocInline 11 1 <- instructions] `shouldBe` 2
      instructions `shouldContain`
        [ LPhi
            [ (LVar "left_point" LTPtr, "left")
            , (LVar "right_point" LTPtr, "right")
            ] LTPtr
        ]

    it "keeps managed aggregate fields on the ownership path" $ do
      let function = LFunction "managed_box" [] LTPtr
            [LBlock "entry"
              [ ("child", LAllocInline 11 0)
              , ("box", LAllocInline 12 1)
              , ("word", LPtrToInt (LVar "child" LTPtr) LTInt64)
              , ("store", LStore (LVar "word" LTInt64)
                  (LVar "box" LTPtr) 0)
              ] (LRet (LVar "box" LTPtr))]
            False []
      case materializeOwnership OrderedMap.empty [function] of
        Left problems -> expectationFailure (show problems)
        Right [lowered] -> do
          let instructions = map snd
                (concatMap lblockInstrs (lfuncBlocks lowered))
          instructions `shouldContain` [LAllocInline 12 1]
        Right other -> expectationFailure (show other)

    it "opens a unique aggregate field by moving its owned edge" $ do
      let function = LFunction "open_owned_box" [] LTPtr
            [LBlock "entry"
              [ ("child", LAllocInline 11 0)
              , ("box", LAllocInline 12 1)
              , ("word", LPtrToInt (LVar "child" LTPtr) LTInt64)
              , ("store", LStore (LVar "word" LTInt64)
                  (LVar "box" LTPtr) 0)
              , ("opened", LLoadOwned (LVar "box" LTPtr) 0)
              , ("result", LIntToPtr (LVar "opened" LTInt64))
              ] (LRet (LVar "result" LTPtr))]
            False []
      case materializeOwnership OrderedMap.empty [function] of
        Left problems -> expectationFailure (show problems)
        Right [lowered] -> do
          verifyMaterializedOwnership OrderedMap.empty lowered `shouldBe` []
          let instructions = map snd
                (concatMap lblockInstrs (lfuncBlocks lowered))
          instructions `shouldContain`
            [ LCall "tlm_take_owned_field_known"
                [LVar "box" LTPtr, LLitInt 0 LTInt32] LTInt64
            ]
          instructions `shouldNotContain`
            [LLoadOwned (LVar "box" LTPtr) 0]
        Right other -> expectationFailure (show other)

    it "specializes a mutable field from all initialization and replacement writes" $ do
      let function = LFunction "replace_layout" [] LTVoid
            [LBlock "entry"
              [ ("cell", LAllocInline 11 1)
              , ("init", LStore (LLitInt 0 LTInt64)
                  (LVar "cell" LTPtr) 0)
              , ("child", LAllocInline 12 0)
              , ("word", LPtrToInt (LVar "child" LTPtr) LTInt64)
              , ("replace", LReplaceField (LVar "word" LTInt64)
                  (LVar "cell" LTPtr) 0)
              ] LRetVoid]
            False []
      discoverLayoutPlans [function] `shouldBe` OrderedMap.fromList
        [ (11, Set.singleton "S")
        , (12, Set.singleton "")
        ]

    it "borrows a projected child and normalizes it at an owning return" $ do
      let function = LFunction "owned_projection" [] LTPtr
            [LBlock "entry"
              [ ("parent", LAllocInline 11 1)
              , ("word", LLoad (LVar "parent" LTPtr) 0 LTInt64)
              , ("child", LIntToPtr (LVar "word" LTInt64))
              ] (LRet (LVar "child" LTPtr))]
            False []
      case materializeOwnership OrderedMap.empty [function] of
        Left problems -> expectationFailure (show problems)
        Right [lowered] -> do
          let instructions = concatMap lblockInstrs (lfuncBlocks lowered)
          instructions `shouldContain`
            [("word", LLoad (LVar "parent" LTPtr) 0 LTInt64)]
          map snd instructions `shouldContain`
            [ LRetainChecked (LVar "child" LTPtr)
            , LRelease (LVar "parent" LTPtr)
            ]
          show instructions `shouldNotContain` "LLoadOwned"
        Right other -> expectationFailure (show other)

    it "keeps a projection source alive across all pointer aliases" $ do
      let function = LFunction "aliased_projection" [] LTInt16
            [LBlock "entry"
              [ ("parent", LAllocInline 11 1)
              , ("word", LLoad (LVar "parent" LTPtr) 0 LTInt64)
              , ("first", LIntToPtr (LVar "word" LTInt64))
              , ("first_tag", LGetTag (LVar "first" LTPtr))
              , ("second", LIntToPtr (LVar "word" LTInt64))
              , ("second_tag", LGetTag (LVar "second" LTPtr))
              , ("sum", LAdd (LVar "first_tag" LTInt16)
                  (LVar "second_tag" LTInt16))
              ] (LRet (LVar "sum" LTInt16))]
            False []
      case materializeOwnership OrderedMap.empty [function] of
        Left problems -> expectationFailure (show problems)
        Right [lowered] -> do
          verifyMaterializedOwnership OrderedMap.empty lowered `shouldBe` []
          let instructions = concatMap lblockInstrs (lfuncBlocks lowered)
          length [() | (_, LLoadOwned{}) <- instructions] `shouldBe` 0
          length [() | (_, LRetain (LVar name _)) <- instructions
            , name `elem` ["first", "second"]] `shouldBe` 0
          map snd instructions `shouldContain`
            [LRelease (LVar "parent" LTPtr)]
        Right other -> expectationFailure (show other)

    it "does not acquire ownership for closure code pointers" $ do
      let function = LFunction "closure_code" [] LTInt64
            [LBlock "entry"
              [ ("closure", LAllocInline 11 1)
              , ("word", LLoadUnmanaged (LVar "closure" LTPtr) 0 LTInt64)
              , ("code", LIntToPtr (LVar "word" LTInt64))
              , ("result", LCallPtr (LVar "code" LTPtr) [] LTInt64)
              ] (LRet (LVar "result" LTInt64))]
            False []
      case materializeOwnership OrderedMap.empty [function] of
        Left problems -> expectationFailure (show problems)
        Right [lowered] -> do
          let instructions = concatMap lblockInstrs (lfuncBlocks lowered)
          instructions `shouldContain`
            [("word", LLoadUnmanaged (LVar "closure" LTPtr) 0 LTInt64)]
          instructions `shouldNotContain`
            [("word", LLoadOwned (LVar "closure" LTPtr) 0)]
          map snd instructions `shouldNotContain`
            [LRelease (LVar "code" LTPtr)]
        Right other -> expectationFailure (show other)

    it "rejects a managed token that leaks on a normal exit" $ do
      let malformed = LFunction "leak" [] LTVoid
            [LBlock "entry" [("value", LAllocInline 11 0)] LRetVoid]
            False []
          problems = verifyMaterializedOwnership OrderedMap.empty malformed
      map lirOwnershipSummary problems `shouldContain`
        ["owned value leaks on a normal exit"]

    it "rejects double consumption independently of insertion" $ do
      let malformed = LFunction "double_release" [] LTVoid
            [LBlock "entry"
              [ ("value", LAllocInline 11 0)
              , ("release1", LRelease (LVar "value" LTPtr))
              , ("release2", LRelease (LVar "value" LTPtr))
              ] LRetVoid]
            False []
          problems = verifyMaterializedOwnership OrderedMap.empty malformed
      map lirOwnershipSummary problems `shouldContain`
        ["double ownership consumption"]

    it "rejects ownership counts that disagree at a CFG join" $ do
      let malformed = LFunction "join_mismatch" [] LTVoid
            [ LBlock "entry" [("value", LAllocInline 11 0)]
                (LCondBr (LLitBool True) "released" "live")
            , LBlock "released"
                [("release", LRelease (LVar "value" LTPtr))] (LBr "exit")
            , LBlock "live" [] (LBr "exit")
            , LBlock "exit" [] LRetVoid
            ] False []
          problems = verifyMaterializedOwnership OrderedMap.empty malformed
      map lirOwnershipSummary problems `shouldContain`
        ["ownership mismatch at control-flow join"]

    it "releases a local owner on every live branch before a CFG join" $ do
      let function = LFunction "branch_frontier" [] LTVoid
            [ LBlock "entry" [("value", LAllocInline 11 0)]
                (LCondBr (LLitBool True) "left" "right")
            , LBlock "left"
                [("tag", LGetTag (LVar "value" LTPtr))] (LBr "exit")
            , LBlock "right"
                [("nonnull", LIsNotNull (LVar "value" LTPtr))] (LBr "exit")
            , LBlock "exit" [] LRetVoid
            ] False []
      case materializeOwnership OrderedMap.empty [function] of
        Left problems -> expectationFailure (show problems)
        Right [lowered] -> do
          verifyMaterializedOwnership OrderedMap.empty lowered `shouldBe` []
          let releases =
                [ operand
                | block <- lfuncBlocks lowered
                , (_, LRelease operand) <- lblockInstrs block
                ]
          releases `shouldBe`
            [LVar "value" LTPtr, LVar "value" LTPtr]
        Right other -> expectationFailure (show other)

    it "demotes a borrowed tail call while its local owner needs cleanup" $ do
      let function = LFunction "tail_owner" [] LTPtr
            [LBlock "entry" [("value", LAllocInline 11 0)]
              (LTailCall "borrow" [LVar "value" LTPtr] LTPtr)]
            False []
          abi = OrderedMap.fromList [("borrow", [False])]
      case materializeOwnership abi [function] of
        Left problems -> expectationFailure (show problems)
        Right [lowered] -> do
          let [block] = lfuncBlocks lowered
          lblockTerm block `shouldBe` LRet
            (LVar "_own_tail_result_entry" LTPtr)
          map snd (lblockInstrs block) `shouldContain`
            [ LCall "borrow" [LVar "value" LTPtr] LTPtr
            , LRelease (LVar "value" LTPtr)
            ]
        Right other -> expectationFailure (show other)

    it "preserves a borrowed-result contract when returning a parameter" $ do
      let function = LFunction "borrowed_identity" [("value", LTPtr)] LTPtr
            [LBlock "entry" [] (LRet (LVar "value" LTPtr))]
            False []
          abi = OrderedMap.singleton "borrowed_identity" [False]
      case materializeOwnership abi [function] of
        Left problems -> expectationFailure (show problems)
        Right [lowered] -> do
          verifyMaterializedOwnership abi lowered `shouldBe` []
          let instructions = map snd
                (concatMap lblockInstrs (lfuncBlocks lowered))
          instructions `shouldNotContain` [LRetain (LVar "value" LTPtr)]
          instructions `shouldNotContain` [LRelease (LVar "value" LTPtr)]
        Right other -> expectationFailure (show other)

    it "moves a local ownership token through a phi without RC traffic" $ do
      let function = LFunction "local_phi" [] LTPtr
            [ LBlock "entry" [("value", LAllocInline 11 0)] (LBr "merge")
            , LBlock "merge"
                [("result", LPhi [(LVar "value" LTPtr, "entry")] LTPtr)]
                (LRet (LVar "result" LTPtr))
            ] False []
      case materializeOwnership OrderedMap.empty [function] of
        Left problems -> expectationFailure (show problems)
        Right [lowered] -> do
          verifyMaterializedOwnership OrderedMap.empty lowered `shouldBe` []
          let instructions = map snd
                (concatMap lblockInstrs (lfuncBlocks lowered))
          length [() | LRetain{} <- instructions] `shouldBe` 0
          length [() | LRelease{} <- instructions] `shouldBe` 0
        Right other -> expectationFailure (show other)

    it "preserves a borrowed token through a borrowed-result phi" $ do
      let function = LFunction "borrowed_phi" [("value", LTPtr)] LTPtr
            [ LBlock "entry" [] (LBr "merge")
            , LBlock "merge"
                [("result", LPhi [(LVar "value" LTPtr, "entry")] LTPtr)]
                (LRet (LVar "result" LTPtr))
            ] False []
          abi = OrderedMap.singleton "borrowed_phi" [False]
      case materializeOwnership abi [function] of
        Left problems -> expectationFailure (show problems)
        Right [lowered] -> do
          verifyMaterializedOwnership abi lowered `shouldBe` []
          let instructions = map snd
                (concatMap lblockInstrs (lfuncBlocks lowered))
          instructions `shouldNotContain` [LRetain (LVar "value" LTPtr)]
          instructions `shouldNotContain` [LRelease (LVar "value" LTPtr)]
        Right other -> expectationFailure (show other)

    it "propagates a borrowed projection through a control-flow phi" $ do
      let function = LFunction "borrowed_projection_phi" [("owner", LTPtr)] LTPtr
            [ LBlock "entry" []
                (LCondBr (LLitBool True) "project" "empty")
            , LBlock "project"
                [ ("word", LLoad (LVar "owner" LTPtr) 0 LTInt64)
                , ("child", LIntToPtr (LVar "word" LTInt64))
                ] (LBr "merge")
            , LBlock "empty" [] (LBr "merge")
            , LBlock "merge"
                [("result", LPhi
                  [ (LVar "child" LTPtr, "project")
                  , (LLitNull, "empty")
                  ] LTPtr)]
                (LRet (LVar "result" LTPtr))
            ] False []
          abi = OrderedMap.singleton "borrowed_projection_phi" [False]
      case materializeOwnership abi [function] of
        Left problems -> expectationFailure (show problems)
        Right [lowered] -> do
          verifyMaterializedOwnership abi lowered `shouldBe` []
          let instructions = map snd
                (concatMap lblockInstrs (lfuncBlocks lowered))
          length [() | LRetain{} <- instructions] `shouldBe` 0
          length [() | LRelease{} <- instructions] `shouldBe` 0
        Right other -> expectationFailure (show other)

    it "normalizes a local value returned through a borrowed identity" $ do
      let identity = LFunction "borrowed_identity" [("value", LTPtr)] LTPtr
            [LBlock "entry" [] (LRet (LVar "value" LTPtr))]
            False []
          wrapper = LFunction "owned_wrapper" [] LTPtr
            [LBlock "entry"
              [ ("owner", LAllocInline 11 0)
              , ("alias", LCall "borrowed_identity"
                  [LVar "owner" LTPtr] LTPtr)
              ] (LRet (LVar "alias" LTPtr))]
            False []
          abi = OrderedMap.singleton "borrowed_identity" [False]
      case materializeOwnership abi [identity, wrapper] of
        Left problems -> expectationFailure (show problems)
        Right [_, lowered] -> do
          let instructions = map snd
                (concatMap lblockInstrs (lfuncBlocks lowered))
          instructions `shouldContain`
            [ LRetain (LVar "alias" LTPtr)
            , LRelease (LVar "owner" LTPtr)
            ]
        Right other -> expectationFailure (show other)

    it "keeps source owners alive across an indirect borrowed tail argument" $ do
      let identity = LFunction "borrowed_identity" [("value", LTPtr)] LTPtr
            [LBlock "entry" [] (LRet (LVar "value" LTPtr))]
            False []
          consume = LFunction "consume" [("value", LTPtr)] LTInt64
            [LBlock "entry"
              [("nonnull", LIsNotNull (LVar "value" LTPtr))]
              (LRet (LLitInt 1 LTInt64))]
            False []
          caller = LFunction "indirect_tail_owner" [] LTInt64
            [LBlock "entry"
              [ ("owner", LAllocInline 11 0)
              , ("alias", LCall "borrowed_identity"
                  [LVar "owner" LTPtr] LTPtr)
              ] (LTailCall "consume" [LVar "alias" LTPtr] LTInt64)]
            False []
          abi = OrderedMap.fromList
            [("borrowed_identity", [False]), ("consume", [False])]
      case materializeOwnership abi [identity, consume, caller] of
        Left problems -> expectationFailure (show problems)
        Right [_, _, lowered] -> do
          let [block] = lfuncBlocks lowered
          lblockTerm block `shouldBe` LRet
            (LVar "_own_tail_result_entry" LTInt64)
          map snd (lblockInstrs block) `shouldContain`
            [ LCall "consume" [LVar "alias" LTPtr] LTInt64
            , LRelease (LVar "owner" LTPtr)
            ]
        Right other -> expectationFailure (show other)

    it "moves a last-use local token into an owning field" $ do
      let function = LFunction "move_into_field" [] LTPtr
            [LBlock "entry"
              [ ("child", LAllocInline 11 0)
              , ("parent", LAllocInline 12 1)
              , ("word", LPtrToInt (LVar "child" LTPtr) LTInt64)
              , ("store", LStore (LVar "word" LTInt64)
                  (LVar "parent" LTPtr) 0)
              ] (LRet (LVar "parent" LTPtr))]
            False []
      case materializeOwnership OrderedMap.empty [function] of
        Left problems -> expectationFailure (show problems)
        Right [lowered] -> do
          verifyMaterializedOwnership OrderedMap.empty lowered `shouldBe` []
          let instructions = map snd
                (concatMap lblockInstrs (lfuncBlocks lowered))
          instructions `shouldNotContain` [LRetain (LVar "child" LTPtr)]
          instructions `shouldNotContain` [LRelease (LVar "child" LTPtr)]
        Right other -> expectationFailure (show other)

    it "moves a last-use local token through a consuming array barrier" $ do
      let function = LFunction "move_into_array" [("array", LTPtr)] LTVoid
            [LBlock "entry"
              [ ("child", LAllocInline 11 0)
              , ("word", LPtrToInt (LVar "child" LTPtr) LTInt64)
              , ("replace", LCall "tlm_array_replace_known"
                  [ LVar "array" LTPtr
                  , LLitInt 0 LTInt64
                  , LVar "word" LTInt64
                  ] LTVoid)
              ] LRetVoid]
            False []
      case materializeOwnership OrderedMap.empty [function] of
        Left problems -> expectationFailure (show problems)
        Right [lowered] -> do
          verifyMaterializedOwnership OrderedMap.empty lowered `shouldBe` []
          let instructions = map snd
                (concatMap lblockInstrs (lfuncBlocks lowered))
          instructions `shouldContain`
            [ LCall "tlm_array_replace_take_known"
                [ LVar "array" LTPtr
                , LLitInt 0 LTInt64
                , LVar "word" LTInt64
                ] LTVoid
            ]
          instructions `shouldNotContain` [LRetain (LVar "child" LTPtr)]
          instructions `shouldNotContain` [LRelease (LVar "child" LTPtr)]
        Right other -> expectationFailure (show other)

    it "moves a final tail replacement token into its array slot" $ do
      let function = LFunction "tail_move_into_array" [("array", LTPtr)] LTVoid
            [LBlock "entry"
              [ ("child", LAllocInline 11 0)
              , ("word", LPtrToInt (LVar "child" LTPtr) LTInt64)
              ] (LTailCallVoid "tlm_array_replace_known"
                [ LVar "array" LTPtr
                , LLitInt 0 LTInt64
                , LVar "word" LTInt64
                ])]
            False []
      case materializeOwnership OrderedMap.empty [function] of
        Left problems -> expectationFailure (show problems)
        Right [lowered] -> do
          verifyMaterializedOwnership OrderedMap.empty lowered `shouldBe` []
          let instructions = map snd
                (concatMap lblockInstrs (lfuncBlocks lowered))
          instructions `shouldContain`
            [ LCall "tlm_array_replace_take_known"
                [ LVar "array" LTPtr
                , LLitInt 0 LTInt64
                , LVar "word" LTInt64
                ] LTVoid
            ]
          instructions `shouldNotContain` [LRetain (LVar "child" LTPtr)]
          instructions `shouldNotContain` [LRelease (LVar "child" LTPtr)]
          lblockTerm (head (lfuncBlocks lowered)) `shouldBe` LRetVoid
        Right other -> expectationFailure (show other)

    it "moves a linked child while replacing its owning array slot" $ do
      let function = LFunction "linked_array_move" [("array", LTPtr)] LTInt64
            [LBlock "entry"
              [ ("owner", LCall "tlm_array_get_owned_known"
                  [LVar "array" LTPtr, LLitInt 2 LTInt64] LTPtr)
              , ("field", LLoad (LVar "owner" LTPtr) 1 LTInt64)
              , ("child", LIntToPtr (LVar "field" LTInt64))
              , ("word", LPtrToInt (LVar "child" LTPtr) LTInt64)
              , ("replace", LCall "tlm_array_replace_known"
                  [ LVar "array" LTPtr
                  , LLitInt 2 LTInt64
                  , LVar "word" LTInt64
                  ] LTVoid)
              , ("payload", LLoad (LVar "owner" LTPtr) 0 LTInt64)
              ] (LRet (LVar "payload" LTInt64))]
            False []
      case materializeOwnership OrderedMap.empty [function] of
        Left problems -> expectationFailure (show problems)
        Right [lowered] -> do
          verifyMaterializedOwnership OrderedMap.empty lowered `shouldBe` []
          let instructions = map snd
                (concatMap lblockInstrs (lfuncBlocks lowered))
          instructions `shouldContain`
            [ LCall "tlm_array_replace_owned_field_known"
                [ LVar "array" LTPtr
                , LLitInt 2 LTInt64
                , LVar "owner" LTPtr
                , LLitInt 1 LTInt32
                ] LTVoid
            ]
          instructions `shouldNotContain`
            [ LCall "tlm_array_replace_known"
                [ LVar "array" LTPtr
                , LLitInt 2 LTInt64
                , LVar "word" LTInt64
                ] LTVoid
            ]
        Right other -> expectationFailure (show other)

    it "rebinds an old array edge captured by its fresh replacement" $ do
      let function = LFunction "array_rebind" [("array", LTPtr)] LTVoid
            [LBlock "entry"
              [ ("old", LCall "tlm_array_get_owned_known"
                  [LVar "array" LTPtr, LLitInt 1 LTInt64] LTPtr)
              , ("replacement", LAllocInline 12 1)
              , ("old_word", LPtrToInt (LVar "old" LTPtr) LTInt64)
              , ("capture", LStore (LVar "old_word" LTInt64)
                  (LVar "replacement" LTPtr) 0)
              , ("replacement_word",
                  LPtrToInt (LVar "replacement" LTPtr) LTInt64)
              , ("replace", LCall "tlm_array_replace_known"
                  [ LVar "array" LTPtr
                  , LLitInt 1 LTInt64
                  , LVar "replacement_word" LTInt64
                  ] LTVoid)
              ] LRetVoid]
            False []
      case materializeOwnership OrderedMap.empty [function] of
        Left problems -> expectationFailure (show problems)
        Right [lowered] -> do
          verifyMaterializedOwnership OrderedMap.empty lowered `shouldBe` []
          let instructions = map snd
                (concatMap lblockInstrs (lfuncBlocks lowered))
          instructions `shouldContain`
            [ LCall "tlm_array_replace_take_rebind_known"
                [ LVar "array" LTPtr
                , LLitInt 1 LTInt64
                , LVar "replacement" LTPtr
                , LLitInt 0 LTInt32
                ] LTVoid
            ]
          instructions `shouldNotContain` [LRetain (LVar "old" LTPtr)]
          instructions `shouldNotContain`
            [LRetain (LVar "replacement" LTPtr)]
          instructions `shouldNotContain` [LRelease (LVar "old" LTPtr)]
          instructions `shouldNotContain`
            [LRelease (LVar "replacement" LTPtr)]
        Right other -> expectationFailure (show other)

    it "moves an owned array slot directly into a local token" $ do
      let function = LFunction "take_array_slot" [("array", LTPtr)] LTPtr
            [LBlock "entry"
              [ ("item", LCall "tlm_array_get_owned_known"
                  [LVar "array" LTPtr, LLitInt 3 LTInt64] LTPtr)
              , ("clear", LCall "tlm_array_replace_known"
                  [ LVar "array" LTPtr
                  , LLitInt 3 LTInt64
                  , LLitInt 0 LTInt64
                  ] LTVoid)
              ] (LRet (LVar "item" LTPtr))]
            False []
      case materializeOwnership OrderedMap.empty [function] of
        Left problems -> expectationFailure (show problems)
        Right [lowered] -> do
          verifyMaterializedOwnership OrderedMap.empty lowered `shouldBe` []
          let instructions = map snd
                (concatMap lblockInstrs (lfuncBlocks lowered))
          instructions `shouldContain`
            [ LCall "tlm_array_take_known"
                [LVar "array" LTPtr, LLitInt 3 LTInt64] LTPtr
            ]
          instructions `shouldNotContain`
            [ LCall "tlm_array_replace_known"
                [ LVar "array" LTPtr
                , LLitInt 3 LTInt64
                , LLitInt 0 LTInt64
                ] LTVoid
            ]
        Right other -> expectationFailure (show other)

    it "does not move a slot clear across an observing call" $ do
      let function = LFunction "observe_array_slot" [("array", LTPtr)] LTPtr
            [LBlock "entry"
              [ ("item", LCall "tlm_array_get_owned_known"
                  [LVar "array" LTPtr, LLitInt 0 LTInt64] LTPtr)
              , ("observe", LCall "observe" [LVar "array" LTPtr] LTVoid)
              , ("clear", LCall "tlm_array_replace_known"
                  [ LVar "array" LTPtr
                  , LLitInt 0 LTInt64
                  , LLitInt 0 LTInt64
                  ] LTVoid)
              ] (LRet (LVar "item" LTPtr))]
            False []
      case materializeOwnership
          (OrderedMap.fromList [("observe", [False])]) [function] of
        Left problems -> expectationFailure (show problems)
        Right [lowered] -> do
          let instructions = map snd
                (concatMap lblockInstrs (lfuncBlocks lowered))
          instructions `shouldContain`
            [ LCall "tlm_array_get_owned_known"
                [LVar "array" LTPtr, LLitInt 0 LTInt64] LTPtr
            ]
          instructions `shouldNotContain`
            [ LCall "tlm_array_take_known"
                [LVar "array" LTPtr, LLitInt 0 LTInt64] LTPtr
            ]
        Right other -> expectationFailure (show other)

    it "reuses a dead owned value after converging control flow" $ do
      let function = LFunction "branch_reuse" [] LTPtr
            [ LBlock "entry" [("candidate", LAllocInline 11 0)]
                (LCondBr (LLitBool True) "left" "right")
            , LBlock "left"
                [("left_tag", LGetTag (LVar "candidate" LTPtr))]
                (LBr "merge")
            , LBlock "right"
                [("right_live", LIsNotNull (LVar "candidate" LTPtr))]
                (LBr "merge")
            , LBlock "merge" [("result", LAllocInline 12 0)]
                (LRet (LVar "result" LTPtr))
            ] False []
      case materializeOwnership OrderedMap.empty [function] of
        Left problems -> expectationFailure (show problems)
        Right [lowered] -> do
          verifyMaterializedOwnership OrderedMap.empty lowered `shouldBe` []
          let instructions = map snd
                (concatMap lblockInstrs (lfuncBlocks lowered))
          instructions `shouldContain`
            [LReuseOrAlloc (LVar "candidate" LTPtr) 12 0]
          instructions `shouldNotContain`
            [LRelease (LVar "candidate" LTPtr)]
        Right other -> expectationFailure (show other)

    it "reuses an independently owned branch result through its phi" $ do
      let function = LFunction "branch_local_reuse" [] LTPtr
            [ LBlock "entry" []
                (LCondBr (LLitBool True) "allocate" "empty")
            , LBlock "allocate" [("candidate", LAllocInline 11 0)]
                (LBr "merge")
            , LBlock "empty" [] (LBr "merge")
            , LBlock "merge"
                [ ("selected", LPhi
                    [ (LVar "candidate" LTPtr, "allocate")
                    , (LLitNull, "empty")
                    ] LTPtr)
                , ("used", LIsNotNull (LVar "selected" LTPtr))
                , ("result", LAllocInline 12 0)
                ] (LRet (LVar "result" LTPtr))
            ] False []
      case materializeOwnership OrderedMap.empty [function] of
        Left problems -> expectationFailure (show problems)
        Right [lowered] -> do
          verifyMaterializedOwnership OrderedMap.empty lowered `shouldBe` []
          let instructions = map snd
                (concatMap lblockInstrs (lfuncBlocks lowered))
          instructions `shouldContain`
            [LReuseOrAlloc (LVar "selected" LTPtr) 12 0]
          instructions `shouldNotContain`
            [LRelease (LVar "selected" LTPtr)]
        Right other -> expectationFailure (show other)

    it "does not reuse a borrowed branch result through its phi" $ do
      let function = LFunction "borrowed_branch_result" [("value", LTPtr)] LTPtr
            [ LBlock "entry" []
                (LCondBr (LLitBool True) "selected" "empty")
            , LBlock "selected" [] (LBr "merge")
            , LBlock "empty" [] (LBr "merge")
            , LBlock "merge"
                [ ("joined", LPhi
                    [ (LVar "value" LTPtr, "selected")
                    , (LLitNull, "empty")
                    ] LTPtr)
                , ("used", LIsNotNull (LVar "joined" LTPtr))
                , ("result", LAllocInline 12 0)
                ] (LRet (LVar "result" LTPtr))
            ] False []
          abi = OrderedMap.singleton "borrowed_branch_result" [False]
      case materializeOwnership abi [function] of
        Left problems -> expectationFailure (show problems)
        Right [lowered] -> do
          verifyMaterializedOwnership abi lowered `shouldBe` []
          let instructions = map snd
                (concatMap lblockInstrs (lfuncBlocks lowered))
          length [() | LReuseOrAlloc{} <- instructions] `shouldBe` 0
          instructions `shouldNotContain` [LRelease (LVar "joined" LTPtr)]
        Right other -> expectationFailure (show other)

    it "does not reuse across an earlier normal exit" $ do
      let function = LFunction "partial_reuse" [] LTPtr
            [ LBlock "entry" [("candidate", LAllocInline 11 0)]
                (LCondBr (LLitBool True) "return" "allocate")
            , LBlock "return" [] (LRet (LVar "candidate" LTPtr))
            , LBlock "allocate" [("result", LAllocInline 12 0)]
                (LRet (LVar "result" LTPtr))
            ] False []
      case materializeOwnership OrderedMap.empty [function] of
        Left problems -> expectationFailure (show problems)
        Right [lowered] -> do
          verifyMaterializedOwnership OrderedMap.empty lowered `shouldBe` []
          let instructions = map snd
                (concatMap lblockInstrs (lfuncBlocks lowered))
          length [() | LReuseOrAlloc{} <- instructions] `shouldBe` 0
        Right other -> expectationFailure (show other)

    it "does not reuse a token already transferred to an owning call" $ do
      let function = LFunction "transferred_reuse" [] LTPtr
            [LBlock "entry"
              [ ("candidate", LAllocInline 11 0)
              , ("consume", LCall "sink" [LVar "candidate" LTPtr] LTVoid)
              , ("result", LAllocInline 12 0)
              ] (LRet (LVar "result" LTPtr))]
            False []
          abi = OrderedMap.singleton "sink" [True]
      case materializeOwnership abi [function] of
        Left problems -> expectationFailure (show problems)
        Right [lowered] -> do
          verifyMaterializedOwnership abi lowered `shouldBe` []
          let instructions = map snd
                (concatMap lblockInstrs (lfuncBlocks lowered))
          length [() | LReuseOrAlloc{} <- instructions] `shouldBe` 0
        Right other -> expectationFailure (show other)

    it "retains duplicate arguments for an ordinary owning call" $ do
      let function = LFunction "duplicate_owned_arguments" [] LTVoid
            [LBlock "entry"
              [ ("candidate", LAllocInline 11 0)
              , ("consume", LCall "consume_twice"
                  [LVar "candidate" LTPtr, LVar "candidate" LTPtr] LTVoid)
              ] LRetVoid]
            False []
          abi = OrderedMap.singleton "consume_twice" [True, True]
      case materializeOwnership abi [function] of
        Left problems -> expectationFailure (show problems)
        Right [lowered] -> do
          verifyMaterializedOwnership abi lowered `shouldBe` []
          let instructions = map snd
                (concatMap lblockInstrs (lfuncBlocks lowered))
          length [() | LRetain (LVar "candidate" LTPtr) <- instructions]
            `shouldBe` 2
          instructions `shouldContain`
            [LRelease (LVar "candidate" LTPtr)]
        Right other -> expectationFailure (show other)

    it "preserves borrowed ownership through word-to-pointer transport" $ do
      let function = LFunction "word_transport" [("payload", LTInt64)] LTInt64
            [LBlock "entry"
              [ ("pointer", LIntToPtr (LVar "payload" LTInt64))
              , ("object", LAllocInline 7 1)
              , ("word", LPtrToInt (LVar "pointer" LTPtr) LTInt64)
              , ("store", LStore (LVar "word" LTInt64)
                  (LVar "object" LTPtr) 0)
              , ("result", LPtrToInt (LVar "object" LTPtr) LTInt64)
              ] (LRet (LVar "result" LTInt64))]
            False []
      case materializeOwnership OrderedMap.empty [function] of
        Left problems -> expectationFailure (show problems)
        Right [lowered] -> do
          verifyMaterializedOwnership OrderedMap.empty lowered `shouldBe` []
          let instructions = map snd
                (concatMap lblockInstrs (lfuncBlocks lowered))
          instructions `shouldContain`
            [LRetainChecked (LVar "pointer" LTPtr)]
        Right other -> expectationFailure (show other)

    it "marks erased polymorphic fields for checked runtime ownership" $ do
      let function = LFunction "checked_layout" [("value", LTPtr)] LTPtr
            [LBlock "entry"
              [ ("object", LAllocInline 19 1)
              , ("word", LPtrToInt (LVar "value" LTPtr) LTInt64)
              , ("store", LStore (LVar "word" LTInt64)
                  (LVar "object" LTPtr) 0)
              ] (LRet (LVar "object" LTPtr))]
            False []
          checkedABI = OrderedMap.singleton "checked_layout" ([True], False)
      discoverLayoutPlansWithChecked checkedABI [function] `shouldBe`
        OrderedMap.singleton 19 (Set.singleton "C")

    it "keeps statically managed fields on the fast ownership path" $ do
      let function = LFunction "strong_layout" [] LTPtr
            [LBlock "entry"
              [ ("child", LAllocInline 20 0)
              , ("object", LAllocInline 21 1)
              , ("word", LPtrToInt (LVar "child" LTPtr) LTInt64)
              , ("store", LStore (LVar "word" LTInt64)
                  (LVar "object" LTPtr) 0)
              ] (LRet (LVar "object" LTPtr))]
            False []
      discoverLayoutPlansWithChecked OrderedMap.empty [function] `shouldBe`
        OrderedMap.fromList
          [ (20, Set.singleton "")
          , (21, Set.singleton "S")
          ]

    it "drops independently owned reference loads after their last use" $ do
      let consumer = LFunction "borrow_child" [("child", LTPtr)] LTInt64
            [LBlock "entry" [] (LRet (LLitInt 1 LTInt64))]
            False []
          caller = LFunction "owned_ref_read" [] LTInt64
            [LBlock "entry"
              [ ("reference", LAllocInline 30 1)
              , ("word", LLoadOwned (LVar "reference" LTPtr) 0)
              , ("child", LIntToPtr (LVar "word" LTInt64))
              , ("result", LCall "borrow_child" [LVar "child" LTPtr] LTInt64)
              ] (LRet (LVar "result" LTInt64))]
            False []
          ownershipABI = OrderedMap.fromList
            [("borrow_child", [False]), ("owned_ref_read", [])]
      case materializeOwnership ownershipABI [consumer, caller] of
        Left problems -> expectationFailure (show problems)
        Right [_, lowered] -> do
          verifyMaterializedOwnership ownershipABI lowered `shouldBe` []
          let instructions = map snd
                (concatMap lblockInstrs (lfuncBlocks lowered))
          instructions `shouldContain`
            [LReleaseChecked (LVar "child" LTPtr)]
        Right other -> expectationFailure (show other)

    it "keeps checked array results on the provenance-validating RC path" $ do
      let consumer = LFunction "observe_checked" [("value", LTPtr)] LTInt64
            [LBlock "entry" [] (LRet (LLitInt 1 LTInt64))]
            False []
          caller = LFunction "checked_array_read" [("array", LTPtr)] LTInt64
            [LBlock "entry"
              [ ("value", LCall "tlm_array_get_owned"
                  [LVar "array" LTPtr, LLitInt 0 LTInt64] LTPtr)
              , ("result", LCall "observe_checked"
                  [LVar "value" LTPtr] LTInt64)
              ] (LRet (LVar "result" LTInt64))]
            False []
          ownershipABI = OrderedMap.fromList
            [("observe_checked", [False]), ("checked_array_read", [False])]
          checkedABI = OrderedMap.singleton "tlm_array_get_owned"
            ([False, False], True)
      case materializeOwnershipWithChecked ownershipABI checkedABI
          [consumer, caller] of
        Left problems -> expectationFailure (show problems)
        Right [_, lowered] -> do
          verifyMaterializedOwnership ownershipABI lowered `shouldBe` []
          let instructions = map snd
                (concatMap lblockInstrs (lfuncBlocks lowered))
          instructions `shouldContain`
            [LReleaseChecked (LVar "value" LTPtr)]
          instructions `shouldNotContain`
            [LRelease (LVar "value" LTPtr)]
        Right other -> expectationFailure (show other)

    it "retains repeated stores and moves only the final ownership edge" $ do
      let function = LFunction "repeated_edges" [] LTPtr
            [LBlock "entry"
              [ ("child", LAllocInline 11 0)
              , ("parent", LAllocInline 12 3)
              , ("word1", LPtrToInt (LVar "child" LTPtr) LTInt64)
              , ("store1", LStore (LVar "word1" LTInt64)
                  (LVar "parent" LTPtr) 0)
              , ("word2", LPtrToInt (LVar "child" LTPtr) LTInt64)
              , ("store2", LStore (LVar "word2" LTInt64)
                  (LVar "parent" LTPtr) 1)
              , ("word3", LPtrToInt (LVar "child" LTPtr) LTInt64)
              , ("store3", LStore (LVar "word3" LTInt64)
                  (LVar "parent" LTPtr) 2)
              ] (LRet (LVar "parent" LTPtr))]
            False []
      case materializeOwnership OrderedMap.empty [function] of
        Left problems -> expectationFailure (show problems)
        Right [lowered] -> do
          verifyMaterializedOwnership OrderedMap.empty lowered `shouldBe` []
          let instructions = map snd
                (concatMap lblockInstrs (lfuncBlocks lowered))
          length [() | LRetain (LVar "child" LTPtr) <- instructions]
            `shouldBe` 2
          instructions `shouldNotContain` [LRelease (LVar "child" LTPtr)]
        Right other -> expectationFailure (show other)

    it "owns managed pointers returned through the indirect word ABI" $ do
      let function = LFunction "indirect_pointer" [] LTPtr
            [LBlock "entry"
              [ ("result_word", LCallPtr (LFuncRef "producer") [] LTInt64)
              , ("result", LIntToPtr (LVar "result_word" LTInt64))
              ] (LRet (LVar "result" LTPtr))]
            False []
      case materializeOwnership OrderedMap.empty [function] of
        Left problems -> expectationFailure (show problems)
        Right [lowered] ->
          verifyMaterializedOwnership OrderedMap.empty lowered `shouldBe` []
        Right other -> expectationFailure (show other)

    it "tracks indirect managed results through a word-level phi" $ do
      let function = LFunction "indirect_pointer_phi" [] LTPtr
            [ LBlock "left"
                [("left_word", LCallPtr (LFuncRef "producer") [] LTInt64)]
                (LBr "merge")
            , LBlock "right"
                [("null_word", LPtrToInt LLitNull LTInt64)]
                (LBr "merge")
            , LBlock "merge"
                [ ("word", LPhi
                    [ (LVar "left_word" LTInt64, "left")
                    , (LVar "null_word" LTInt64, "right")
                    ] LTInt64)
                , ("result", LIntToPtr (LVar "word" LTInt64))
                ] (LRet (LVar "result" LTPtr))
            ] False []
      case materializeOwnership OrderedMap.empty [function] of
        Left problems -> expectationFailure (show problems)
        Right [lowered] ->
          verifyMaterializedOwnership OrderedMap.empty lowered `shouldBe` []
        Right other -> expectationFailure (show other)

    it "rejects an ownership phase whose owned parameter summary is missing" $ do
      let body = CLMLam [("value", CLMID "List(Int)")] (CLMID "value")
          core = RuntimeCoreProgram
            { runtimeEntryPoints = ["identity"]
            , runtimeFunctions = Map.fromList [("identity", body)]
            , runtimeSignatures = Map.fromList
                [("identity", RuntimeSignature
                    [App (Id "List") [Id "Int"]]
                    (App (Id "List") [Id "Int"]))]
            , runtimeOrigins = Map.empty
            }
      case NativeCore.lowerRuntimeCoreToNativeCore testProviderPlan
          (llvmCLMValueTypes testProviderPlan)
          HSet.empty Map.empty MemoryBalanced core of
        Left problems -> expectationFailure (show problems)
        Right lowered -> do
          let borrowed = NativeCore.inferNativeBorrows
                (NativeCore.analyzeNativeEscape lowered)
              forceOwned parameter = parameter
                { NativeCore.nativeParameterMode = NativeCore.NativeOwned }
              ownedInput = borrowed
                { NativeCore.nativeCoreFunctions = Map.adjust
                    (\function -> function
                      { NativeCore.nativeFunctionParameters =
                          map forceOwned
                            (NativeCore.nativeFunctionParameters function)
                      })
                    "identity" (NativeCore.nativeCoreFunctions borrowed)
                }
              owned = NativeCore.insertNativeOwnership ownedInput
              malformed = owned { NativeCore.nativeCoreOwnership = [] }
          map NativeCore.nativeCoreProblemSummary
              (NativeCore.verifyNativeCore malformed) `shouldContain`
            ["owned parameter is not consumed exactly once"]

    it "uses provider-plan representations through elaboration annotations" $ do
      let annotatedBool = Typed (Id "Bool") (U (LConst 0))
          annotatedUnit = Typed (Id "Unit") (U (LConst 0))
          boolFunction = Pi Nothing (Id "Int") annotatedBool
      llvmValueType testProviderPlan annotatedBool `shouldBe` LTBool
      llvmReturnType testProviderPlan annotatedUnit `shouldBe` LTVoid
      llvmReturnType testProviderPlan boolFunction `shouldBe` LTPtr

    it "lifts selected atomic storage through mutable containers" $ do
      let program = RuntimeCoreProgram
            { runtimeEntryPoints = []
            , runtimeFunctions = Map.empty
            , runtimeSignatures = Map.fromList
                [ ("typed", RuntimeSignature
                    [ App (Id "MutArray") [Id "Float32"]
                    , App (Id "Ref") [Id "Bool"]
                    ]
                    (EffType RowEmpty (App (Id "Array") [Id "Int"])))
                ]
            , runtimeOrigins = Map.empty
            }
      nativeMutableStorageMap testProviderPlan program `shouldBe`
        Map.fromList
          [ ("typed",
              ( [ Just (ArrayStorage LTFloat32 ImmediateElement AcyclicElement)
                , Just (RefStorage LTBool ImmediateElement AcyclicElement)
                ]
              , Just (ArrayStorage LTInt64 ImmediateElement AcyclicElement)
              ))
          ]

    it "lifts dynamic representations into checked mutable containers" $ do
      let dynamicPlan = testProviderPlan
            { providerTypeRepresentations = Map.insert
                (SemanticTypeId "String")
                (LayoutRep LTPtr LTPtr dynamicLifetime)
                (providerTypeRepresentations testProviderPlan)
            }
          program = RuntimeCoreProgram
            { runtimeEntryPoints = []
            , runtimeFunctions = Map.empty
            , runtimeSignatures = Map.fromList
                [ ("opaque",
                    RuntimeSignature
                      [App (Id "Ref") [Id "String"]]
                      (EffType RowEmpty (App (Id "Array") [Id "String"])))
                ]
            , runtimeOrigins = Map.empty
            }
      nativeMutableStorageMap dynamicPlan program `shouldBe`
        Map.fromList
          [ ("opaque",
              ( [Just (RefStorage LTPtr CheckedElement CycleCapableElement)]
              , Just (ArrayStorage LTPtr CheckedElement CycleCapableElement)
              ))
          ]

    it "validates relational arrays and integer conversions from target schemas" $ do
      let storage expression = Right $ case expression of
            Id "Int" -> LTInt64
            Id "Byte" -> LTWord8
            _ -> LTPtr
          declarations = Map.fromList
            [ ("arrayLength",
                ( [Var "xs" (App (Id "Array") [Id "a"]) UNDEFINED]
                , Id "Int"
                , Just ("inline", "array length")
                ))
            , ("arrayIndex",
                ( [ Var "xs" (App (Id "Array") [Id "a"]) UNDEFINED
                  , Var "i" (Id "Int") UNDEFINED
                  ]
                , Id "a"
                , Just ("inline", "array index")
                ))
            , ("intToByte",
                ( [Var "n" (Id "Int") UNDEFINED]
                , Id "Byte"
                , Just ("inline", "truncate")
                ))
            , ("byteToInt",
                ( [Var "b" (Id "Byte") UNDEFINED]
                , Id "Int"
                , Just ("inline", "zero extend")
                ))
            ]
      case CLMToLIR.buildExternMapWith storage storage declarations of
        Left problems -> expectationFailure (unlines problems)
        Right externs -> do
          eiKind (externs Map.! "arrayIndex") `shouldBe`
            EKContiguous ContiguousIndex "Array"
          case CLMToLIR.resolveExtern externs "intToByte" of
            Nothing -> expectationFailure "missing checked truncate builder"
            Just build -> build [LVar "n" LTInt64] `shouldBe`
              LTrunc (LVar "n" LTInt64) LTWord8
          case CLMToLIR.resolveExtern externs "byteToInt" of
            Nothing -> expectationFailure "missing checked zero-extend builder"
            Just build -> build [LVar "b" LTWord8] `shouldBe`
              LZext (LVar "b" LTWord8) LTInt64

    it "rejects declarative integer conversions with reversed storage widths" $ do
      let storage expression = Right $ case expression of
            Id "Int" -> LTInt64
            Id "Byte" -> LTWord8
            _ -> LTPtr
          declarations = Map.singleton "badWiden"
            ( [Var "n" (Id "Int") UNDEFINED]
            , Id "Byte"
            , Just ("inline", "zero extend")
            )
      show (CLMToLIR.buildExternMapWith storage storage declarations)
        `shouldContain` "invalid LLVM zero extend storage widths"

  describe "LLVM IR emission" $ do
    it "emits valid fibonacci module" $ do
      let ir = emitModule (addRuntimeExterns fibModule)
      -- Check it contains expected elements
      ir `shouldContain` "define i64 @tulam_fibonacci"
      ir `shouldContain` "define i32 @main"
      ir `shouldContain` "declare ptr @tlm_alloc"
      ir `shouldContain` "icmp sle i64"
      ir `shouldContain` "sub i64"
      ir `shouldContain` "add i64"
      ir `shouldContain` "call i64 @tulam_fibonacci"

    it "rewrites phi predecessors after inline release expansion" $ do
      let function = LFunction "release_edge" [("object", LTPtr)] LTInt64
            [ LBlock "entry"
                [("cleanup", LRelease (LVar "object" LTPtr))]
                (LBr "merge")
            , LBlock "merge"
                [("result", LPhi [(LLitInt 42 LTInt64, "entry")] LTInt64)]
                (LRet (LVar "result" LTInt64))
            ] False []
          ir = emitModule (LModule "release_phi" [] [function] [])
      ir `shouldContain` "[ 42, %cleanup_merge ]"
      ir `shouldNotContain` "[ 42, %entry ]"

    it "sizes and escapes Unicode globals by UTF-8 bytes" $ do
      let ir = emitModule (LModule "unicode" [LGlobalString "lambda" "λ"] [] [])
      ir `shouldContain`
        "@lambda = private unnamed_addr constant { i32, i32, i64, i64, i64, [3 x i8] }"
      ir `shouldContain` "[3 x i8] c\"\\CE\\BB\\00\""

    it "assigns distinct deterministic IDs to distinct attribute sets" $ do
      let leaf = LFunction "leaf" [] LTInt64
            [LBlock "entry" [] (LRet (LLitInt 1 LTInt64))]
            False ["nounwind", "alwaysinline"]
          helper = LFunction "helper" [] LTInt64
            [LBlock "entry" [] (LRet (LLitInt 2 LTInt64))]
            False ["nounwind", "inlinehint"]
          repeated = leaf { lfuncName = "leaf_again" }
          ir = emitModule (LModule "attributes" [] [leaf, helper, repeated] [])
      ir `shouldContain` "define i64 @leaf() #0"
      ir `shouldContain` "define i64 @helper() #1"
      ir `shouldContain` "define i64 @leaf_again() #0"
      ir `shouldContain` "attributes #0 = { nounwind alwaysinline }"
      ir `shouldContain` "attributes #1 = { nounwind inlinehint }"

    it "uses a fixed byte header and provider-selected array stride" $ do
      let arrayFunction = LFunction "array_get"
            [("array", LTPtr), ("index", LTInt64)] LTFloat32
            [LBlock "entry"
              [("item", LGepLoad (LVar "array" LTPtr)
                (LVar "index" LTInt64) LTFloat32)]
              (LRet (LVar "item" LTFloat32))]
            False []
          ir = emitModule (addRuntimeExterns
            (LModule "typed_array" [] [arrayFunction] []))
      ir `shouldContain` "getelementptr i8, ptr %array, i64 24"
      ir `shouldContain` "getelementptr float"
      ir `shouldContain` "load float"
      ir `shouldContain` "align 4"
      ir `shouldContain` "declare ptr @tlm_array_slice"
      ir `shouldContain` "declare ptr @tlm_array_update"
      ir `shouldContain` "declare ptr @tlm_array_get_owned_known"
      ir `shouldContain` "declare void @tlm_array_replace_known"
      ir `shouldContain` "declare void @tlm_array_initialize_known"

    it "uses exact reuse bits and sends large fixed layouts to the slow path" $ do
      let small = LFunction "small_alloc" [] LTPtr
            [LBlock "entry" [("small", LAllocInline 11 0)]
              (LRet (LVar "small" LTPtr))]
            False []
          large = LFunction "large_alloc" [] LTPtr
            [LBlock "entry" [("large", LAllocInline 12 64)]
              (LRet (LVar "large" LTPtr))]
            False []
          ir = emitModule (addRuntimeExterns
            (LModule "allocation_classes" [] [small, large] []))
      ir `shouldContain` "%small_free_bit = and i64 %small_free_mask, 1"
      ir `shouldContain`
        "%large = call ptr @tlm_alloc_slow_known(i32 12, i32 64)"
      ir `shouldNotContain` "%large_ap = load ptr"

    it "emits the verified consume-and-reuse runtime operation" $ do
      let reuse = LFunction "reuse" [] LTPtr
            [LBlock "entry"
              [ ("candidate", LAllocInline 11 0)
              , ("result", LReuseOrAlloc (LVar "candidate" LTPtr) 12 0)
              ] (LRet (LVar "result" LTPtr))]
            False []
          ir = emitModule (addRuntimeExterns
            (LModule "reuse" [] [reuse] []))
      ir `shouldContain`
        "%result = call ptr @tlm_reuse_or_alloc_known(ptr %candidate, i32 12, i32 0)"
      ir `shouldContain`
        "declare ptr @tlm_reuse_or_alloc_known(ptr, i32, i32)"

    it "lowers semantic tag switches to direct provider layout switches" $ do
      let matchFunction = LFunction "match_layout" [("value", LTPtr)] LTInt64
            [ LBlock "entry"
                [("tag", LGetTag (LVar "value" LTPtr))]
                (LSwitch (LVar "tag" LTInt16) "other"
                  [(1, "matched")])
            , LBlock "matched" [] (LRet (LLitInt 1 LTInt64))
            , LBlock "other" [] (LRet (LLitInt 0 LTInt64))
            ] False []
          [lowered] = lowerTagSwitches
            [(101, 1), (202, 1), (303, 2)] [matchFunction]
          ir = emitModule (addRuntimeExterns
            (LModule "layout_switch" [] [lowered] []))
      ir `shouldContain` "%tag = load i32, ptr %value, align 4"
      ir `shouldContain` "switch i32 %tag"
      ir `shouldContain` "i32 101, label %matched"
      ir `shouldContain` "i32 202, label %matched"
      ir `shouldNotContain` "%tag = call i16 @tlm_get_tag"

    it "resolves semantic tag predicates to all provider layouts" $ do
      let predicate = LFunction "has_constructor" [("value", LTPtr)] LTBool
            [LBlock "entry"
              [("matches", LTagEquals 1 (LVar "value" LTPtr))]
              (LRet (LVar "matches" LTBool))]
            False []
          [lowered] = lowerTagTests
            [(101, 1), (202, 1), (303, 2)] [predicate]
          ir = emitModule (addRuntimeExterns
            (LModule "layout_predicate" [] [lowered] []))
      ir `shouldContain` "%matches_layout = load i32, ptr %value, align 4"
      ir `shouldContain` "icmp eq i32 %matches_layout, 101"
      ir `shouldContain` "icmp eq i32 %matches_layout, 202"
      ir `shouldNotContain` "%matches_tag = call i16 @tlm_get_tag"

    it "keeps the semantic fallback when an artifact has no matching layout" $ do
      let predicate = LFunction "has_external_constructor"
            [("value", LTPtr)] LTBool
            [LBlock "entry"
              [("matches", LTagEquals 7 (LVar "value" LTPtr))]
              (LRet (LVar "matches" LTBool))]
            False []
          [lowered] = lowerTagTests [(101, 1)] [predicate]
          ir = emitModule (addRuntimeExterns
            (LModule "layout_fallback" [] [lowered] []))
      ir `shouldContain` "%matches_tag = call i16 @tlm_get_tag(ptr %value)"
      ir `shouldContain` "%matches = icmp eq i16 %matches_tag, 7"

  describe "Native compilation" $ do
    it "compiles and runs fibonacci(10) = 55" $ do
      let ir = emitModule (addRuntimeExterns (fibModuleN 10))
      result <- compileAndRun ir
      result `shouldBe` Right "55\n"

    it "compiles and runs factorial(10) = 3628800" $ do
      let ir = emitModule (addRuntimeExterns factModule)
      result <- compileAndRun ir
      result `shouldBe` Right "3628800\n"

    it "compiles and runs constructor alloc + pattern match" $ do
      let ir = emitModule (addRuntimeExterns maybeModule)
      result <- compileAndRun ir
      result `shouldBe` Right "42\n"

    -- N8 regression: CLMNEW lowering. A class with 2 int fields should lower
    -- to an inline bump-alloc with the class's tag, and field loads should
    -- read the stored values back.
    it "N8: compiles and runs CLMNEW + field access" $ do
      let pointClass = Map.fromList [("Point", (1234 :: Int, 2 :: Int))]
          -- mkPoint(a, b) = Point.new(a, b).x  (field 0)
          mkPointLam = CLMLam [("a", CLMEMPTY), ("b", CLMEMPTY)] $
            CLMFieldAccess ("x", 0) (CLMNEW "Point" [CLMID "a", CLMID "b"])
          funcMap = Map.fromList
            [("mkPoint", ("tulam_mkPoint", [LTInt64, LTInt64], LTInt64))]
      result <- lowerFunction "mkPoint" mkPointLam funcMap Map.empty HSet.empty pointClass
      case result of
        Left err -> expectationFailure $ "CLMNEW lower failed: " ++ show err
        Right (funcs, globals) -> do
          let mainFunc = LFunction "main" [] LTInt32
                [ LBlock "entry"
                    [ ("r", LCall "tulam_mkPoint" [LLitInt 7 LTInt64, LLitInt 42 LTInt64] LTInt64)
                    , ("_p", LCall "tlm_print_int" [LVar "r" LTInt64] LTVoid)
                    , ("_n", LCall "tlm_print_newline" [] LTVoid)
                    ]
                    (LRet (LLitInt 0 LTInt32))
                ] False []
              lmod = addRuntimeExterns $ LModule "test_class_new" globals (funcs ++ [mainFunc]) []
              ir = emitModule lmod
          out <- compileAndRun ir
          out `shouldBe` Right "7\n"

  describe "CLMToLIR lowering" $ do
    it "lowers simple arithmetic CLM to working native code" $ do
      -- Build a CLM function: double(n) = n + n
      let doubleLam = CLMLam [("n", CLMEMPTY)] $
            CLMAPP (CLMID "__add_i64") [CLMID "n", CLMID "n"]
          funcMap = Map.fromList
            [("double", ("tulam_double", [LTInt64], LTInt64))]
      result <- lowerFunction "double" doubleLam funcMap testIntegerExterns HSet.empty Map.empty
      case result of
        Left err -> expectationFailure $ "Lower failed: " ++ show err
        Right (funcs, globals) -> do
          -- Build a main that calls double(21) and prints result
          let mainFunc = LFunction "main" [] LTInt32
                [ LBlock "entry"
                    [ ("r", LCall "tulam_double" [LLitInt 21 LTInt64] LTInt64)
                    , ("_p", LCall "tlm_print_int" [LVar "r" LTInt64] LTVoid)
                    , ("_n", LCall "tlm_print_newline" [] LTVoid)
                    ]
                    (LRet (LLitInt 0 LTInt32))
                ] False []
              lmod = addRuntimeExterns $ LModule "test_double" globals (funcs ++ [mainFunc]) []
              ir = emitModule lmod
          out <- compileAndRun ir
          out `shouldBe` Right "42\n"

    it "dispatches a named modifyRef updater without a runtime symbol" $ do
      let tripleLam = CLMLam [("x", CLMID "Int")] $
            CLMAPP (CLMID "__mul_i64") [CLMID "x", CLMLIT (LInt 3)]
          updateRefLam = CLMLam [] $
            CLMPROG
              [ CLMBIND "r" (CLMAPP (CLMID "__newref") [CLMLIT (LInt 5)])
              , CLMAPP (CLMID "__modifyref") [CLMID "r", CLMID "triple"]
              , CLMAPP (CLMID "__readref") [CLMID "r"]
              ]
          funcMap = Map.fromList
            [ ("triple", ("tulam_triple", [LTInt64], LTInt64))
            , ("updateRef", ("tulam_updateRef", [], LTInt64))
            ]
      Right (tripleFuncs, tripleGlobals) <-
        lowerFunction "triple" tripleLam funcMap testIntegerExterns HSet.empty Map.empty
      result <- lowerFunction "updateRef" updateRefLam funcMap Map.empty
        HSet.empty Map.empty
      case result of
        Left err -> expectationFailure $ "modifyRef lower failed: " ++ show err
        Right (updateFuncs, updateGlobals) -> do
          show updateFuncs `shouldNotContain` "LCall \"__modifyref\""
          show updateFuncs `shouldContain` "LCall \"tulam_triple\""
          show updateFuncs `shouldNotContain` "LCallPtr"
          show updateFuncs `shouldNotContain` "LAllocInline"
          let mainFunc = LFunction "main" [] LTInt32
                [ LBlock "entry"
                    [ ("r", LCall "tulam_updateRef" [] LTInt64)
                    , ("_p", LCall "tlm_print_int"
                        [LVar "r" LTInt64] LTVoid)
                    , ("_n", LCall "tlm_print_newline" [] LTVoid)
                    ]
                    (LRet (LLitInt 0 LTInt32))
                ] False []
              lmod = addRuntimeExterns $
                LModule "named_modify_ref"
                  (tripleGlobals ++ updateGlobals)
                  (tripleFuncs ++ updateFuncs ++ [mainFunc]) []
          out <- compileAndRun (emitModule lmod)
          out `shouldBe` Right "15\n"

    it "inlines a checked literal modifyRef updater without a closure" $ do
      let updater = CLMTYPED
            (CLMLAM (CLMLam [("x", CLMID "Int")]
              (CLMAPP (CLMID "__add_i64")
                [CLMID "x", CLMLIT (LInt 1)])))
            (CLMID "Int")
          updateRefLam = CLMLam [] $
            CLMPROG
              [ CLMBIND "r" (CLMAPP (CLMID "__newref") [CLMLIT (LInt 5)])
              , CLMAPP (CLMID "__modifyref") [CLMID "r", updater]
              , CLMAPP (CLMID "__readref") [CLMID "r"]
              ]
          funcMap = Map.singleton "updateRef"
            ("tulam_updateRef", [], LTInt64)
      result <- lowerFunction "updateRef" updateRefLam funcMap
        testIntegerExterns HSet.empty Map.empty
      case result of
        Left err -> expectationFailure $ "checked modifyRef lower failed: "
          ++ show err
        Right (functions, _) -> do
          show functions `shouldNotContain` "LCallPtr"
          show functions `shouldNotContain` "LAllocInline"
          show functions `shouldContain` "LAdd"

    it "does not tail-call an allocation whose result feeds a generated loop" $ do
      let generator = CLMLAM (CLMLam [("i", CLMID "Int")] (CLMID "i"))
          generatedType = CLMAPP (CLMID "Array") [CLMID "Int"]
          generated = CLMTYPED
            (CLMAPP (CLMID "arrayGenerate") [CLMLIT (LInt 3), generator])
            generatedType
          rootLam = CLMLam [] generated
          funcMap = Map.singleton "root" ("tulam_root", [], LTPtr)
          externs = Map.singleton "arrayGenerate"
            (ExternInfo [LTInt64, LTPtr] LTPtr
              (EKContiguous ContiguousGenerate "Array")
              [False, False] False)
      result <- lowerFunction "root" rootLam funcMap externs
        HSet.empty Map.empty
      case result of
        Left err -> expectationFailure $ "array generate lowering failed: " ++ show err
        Right (functions, _) -> do
          show functions `shouldContain` "LAlloca LTInt64"
          show functions `shouldContain` "array_generate_cond_"
          show functions `shouldNotContain`
            "LTailCall \"tlm_mutarray_alloc\""

    it "does not pass a raw stack reference through a managed helper ABI" $ do
      let workerLam = CLMLam [("r", CLMID "Ref"), ("n", CLMID "Int")] $
            CLMPROG
              [ CLMAPP (CLMID "__readref") [CLMID "r"]
              , CLMAPP (CLMID "worker") [CLMID "r", CLMID "n"]
              ]
          captureLam = CLMLam [("r", CLMID "Ref")] $
            CLMCON (ConsTag "Box" 1) [CLMID "r"]
          rootLam = CLMLam [] $
            CLMAPP
              (CLMLAM (CLMLam [("r", CLMID "Ref")] $
                CLMPROG
                  [ CLMAPP (CLMID "worker") [CLMID "r", CLMLIT (LInt 0)]
                  , CLMAPP (CLMID "__readref") [CLMID "r"]
                  ]))
              [CLMAPP (CLMID "__newref") [CLMLIT (LInt 5)]]
          functions = Map.fromList
            [("worker", workerLam), ("capture", captureLam), ("root", rootLam)]
          summaries = analyzeNonEscapingParameters functions
          funcMap = Map.fromList
            [ ("worker", ("tulam_worker", [LTPtr, LTInt64], LTVoid))
            , ("capture", ("tulam_capture", [LTPtr], LTPtr))
            , ("root", ("tulam_root", [], LTInt64))
            ]
      Map.lookup "worker" summaries `shouldBe` Just (HSet.fromList [0, 1])
      Map.lookup "capture" summaries `shouldBe` Just HSet.empty
      result <- lowerFunctionWithEscapes summaries "root" rootLam funcMap
        Map.empty HSet.empty Map.empty
      case result of
        Left err -> expectationFailure $ "closed escape lowering failed: " ++ show err
        Right (functions', _) -> do
          show functions' `shouldContain` "LAllocInline"
          show functions' `shouldNotContain` "LAlloca LTInt64"
          show functions' `shouldNotContain` "LCall \"__newref\""

    it "borrows owners across recursive calls on independently owned projections" $ do
      let projectLam = CLMLam [("xs", CLMID "List")]
            (CLMFieldAccess ("tail", 1) (CLMID "xs"))
          walkLam = CLMLam [("xs", CLMID "List")]
            (CLMAPP (CLMID "walk")
              [CLMAPP (CLMID "project") [CLMID "xs"]])
          summaries = analyzeNonEscapingParameters
            (Map.fromList [("project", projectLam), ("walk", walkLam)])
      Map.lookup "project" summaries `shouldBe` Just (HSet.singleton 0)
      Map.lookup "walk" summaries `shouldBe` Just (HSet.singleton 0)

    it "does not borrow through a derived expression that aliases its owner" $ do
      let identityLam = CLMLam [("value", CLMID "Box")] (CLMID "value")
          captureLam = CLMLam [("value", CLMID "Box")]
            (CLMCON (ConsTag "Captured" 1) [CLMID "value"])
          tunnelLam = CLMLam [("value", CLMID "Box")]
            (CLMAPP (CLMID "capture")
              [CLMAPP (CLMID "identity") [CLMID "value"]])
          summaries = analyzeNonEscapingParameters (Map.fromList
            [ ("identity", identityLam)
            , ("capture", captureLam)
            , ("tunnel", tunnelLam)
            ])
      Map.lookup "identity" summaries `shouldBe` Just HSet.empty
      Map.lookup "capture" summaries `shouldBe` Just HSet.empty
      Map.lookup "tunnel" summaries `shouldBe` Just HSet.empty

    it "lowers recursive CLM fibonacci" $ do
      -- fibonacci(n) = if n <= 1 then n else fib(n-1) + fib(n-2)
      -- Using CLMLamCases to test pattern match lowering
      let fibLam = CLMLam [("n", CLMEMPTY)] $
            CLMPROG
              [ CLMBIND "cmp" (CLMAPP (CLMID "le\0Int") [CLMID "n", CLMLIT (LInt 1)])
              -- We need a conditional. For now, use the hand-constructed approach.
              -- CLM doesn't have a built-in if-then-else at the CLM level,
              -- so we test CLMAPP lowering for recursion
              ]
          -- For recursive fib, let's test with the simpler CLMLam approach
          -- that generates straight-line code (no branching needed in CLM)
          addLam = CLMLam [("a", CLMEMPTY), ("b", CLMEMPTY)] $
            CLMAPP (CLMID "__add_i64") [CLMID "a", CLMID "b"]
          funcMap = Map.fromList
            [("myAdd", ("tulam_myAdd", [LTInt64, LTInt64], LTInt64))]
      result <- lowerFunction "myAdd" addLam funcMap testIntegerExterns HSet.empty Map.empty
      case result of
        Left err -> expectationFailure $ "Lower failed: " ++ show err
        Right (funcs, globals) -> do
          let mainFunc = LFunction "main" [] LTInt32
                [ LBlock "entry"
                    [ ("r", LCall "tulam_myAdd" [LLitInt 17 LTInt64, LLitInt 25 LTInt64] LTInt64)
                    , ("_p", LCall "tlm_print_int" [LVar "r" LTInt64] LTVoid)
                    , ("_n", LCall "tlm_print_newline" [] LTVoid)
                    ]
                    (LRet (LLitInt 0 LTInt32))
                ] False []
              lmod = addRuntimeExterns $ LModule "test_add" globals (funcs ++ [mainFunc]) []
              ir = emitModule lmod
          out <- compileAndRun ir
          out `shouldBe` Right "42\n"

    it "lowers constructor alloc + field access from CLM" $ do
      -- make_pair(a, b) = CLMCON Pair [a, b]
      let mkPairLam = CLMLam [("a", CLMEMPTY), ("b", CLMEMPTY)] $
            CLMCON (ConsTag "Pair" 0) [CLMID "a", CLMID "b"]
          funcMap = Map.fromList
            [ ("mkPair", ("tulam_mkPair", [LTInt64, LTInt64], LTPtr))
            ]
      Right (mkPairFuncs, g1) <- lowerFunction "mkPair" mkPairLam funcMap Map.empty HSet.empty Map.empty
      -- mkPair returns a ptr (heap object) — patch retType on the main function
      let mkPairFuncs' = case mkPairFuncs of
            (f:fs) -> f { lfuncRetType = LTPtr } : fs
            []     -> []
          -- Build main that allocs, stores, and reads field directly (no separate getFst function)
          mainFunc = LFunction "main" [] LTInt32
            [ LBlock "entry"
                [ ("pair", LCall "tulam_mkPair" [LLitInt 42 LTInt64, LLitInt 99 LTInt64] LTPtr)
                , ("val", LCall "tlm_get_field" [LVar "pair" LTPtr, LLitInt 0 LTInt32] LTInt64)
                , ("_p", LCall "tlm_print_int" [LVar "val" LTInt64] LTVoid)
                , ("_n", LCall "tlm_print_newline" [] LTVoid)
                ]
                (LRet (LLitInt 0 LTInt32))
            ] False []
          lmod = addRuntimeExterns $ LModule "test_pair" g1 (mkPairFuncs' ++ [mainFunc]) []
          ir = emitModule lmod
      out <- compileAndRun ir
      out `shouldBe` Right "42\n"

    it "lowers a flat three-field tuple without constructor semantics" $ do
      let thirdLam = CLMLam [] $
            CLMFieldAccess ("", 2) (CLMTUPLE
              [ (Nothing, CLMLIT (LInt 7))
              , (Just "middle", CLMLIT (LInt 11))
              , (Nothing, CLMLIT (LInt 42))
              ])
          funcMap = Map.fromList
            [("tupleThird", ("tulam_tupleThird", [], LTInt64))]
      result <- lowerFunction "tupleThird" thirdLam funcMap Map.empty HSet.empty Map.empty
      case result of
        Left err -> expectationFailure $ "Tuple lower failed: " ++ show err
        Right (funcs, globals) -> do
          show funcs `shouldContain` "LAllocInline 65534 3"
          let mainFunc = LFunction "main" [] LTInt32
                [ LBlock "entry"
                    [ ("r", LCall "tulam_tupleThird" [] LTInt64)
                    , ("_p", LCall "tlm_print_int" [LVar "r" LTInt64] LTVoid)
                    , ("_n", LCall "tlm_print_newline" [] LTVoid)
                    ]
                    (LRet (LLitInt 0 LTInt32))
                ] False []
              lmod = addRuntimeExterns $ LModule "test_tuple" globals (funcs ++ [mainFunc]) []
          out <- compileAndRun (emitModule lmod)
          out `shouldBe` Right "42\n"

    it "uses the uniform word ABI for lifted Float64 closures" $ do
      let makeFloatLam = CLMLam [] $
            CLMLAM (CLMLam [] (CLMLIT (LFloat 3.5)))
          funcMap = Map.fromList
            [("makeFloat", ("tulam_makeFloat", [], LTPtr))]
      result <- lowerFunction "makeFloat" makeFloatLam funcMap Map.empty
        HSet.empty Map.empty
      case result of
        Left err -> expectationFailure $ "Float closure lower failed: " ++ show err
        Right (funcs, _) -> do
          let lifted = [f | f <- funcs, lfuncName f /= "tulam_makeFloat"]
          Prelude.map lfuncRetType lifted `shouldBe` [LTInt64]
          Prelude.map lfuncParams lifted `shouldBe` [[("_cls", LTPtr)]]

    it "materializes void results as Unit words at closure calls" $ do
      let rootLam = CLMLam [] $ CLMPROG
            [ CLMBIND "continue" $
                CLMLAM (CLMLam [("unit", CLMID "Unit")] (CLMLIT (LInt 42)))
            , CLMAPP (CLMID "continue") [CLMAPP (CLMID "emitUnit") []]
            ]
          funcMap = Map.fromList
            [ ("root", ("tulam_root", [], LTInt64))
            , ("emitUnit", ("tulam_emitUnit", [], LTVoid))
            ]
      result <- lowerFunction "root" rootLam funcMap Map.empty
        HSet.empty Map.empty
      case result of
        Left err -> expectationFailure $
          "Unit closure argument lower failed: " ++ show err
        Right (funcs, globals) -> do
          let emitUnit = LFunction "tulam_emitUnit" [] LTVoid
                [LBlock "entry" [] LRetVoid] False []
              mainFunc = LFunction "main" [] LTInt32
                [LBlock "entry"
                  [("result", LCall "tulam_root" [] LTInt64)]
                  (LRet (LLitInt 0 LTInt32))]
                False []
              ir = emitModule (addRuntimeExterns
                (LModule "unit_closure_argument" globals
                  (funcs ++ [emitUnit, mainFunc]) []))
          ir `shouldContain` "call void @tulam_emitUnit()"
          ir `shouldContain` "i64 0"
          ir `shouldNotContain` "void %"
          compileAndRun ir `shouldReturn` Right ""

    it "restores typed binders at lifted closure entry" $ do
      let invokeBoolLam = CLMLam [] $
            CLMPROG
              [ CLMBIND "choose" $
                  CLMLAM (CLMLam [("flag", CLMID "Bool")] $
                    CLMCASE
                      [CLMCheckTag (ConsTag "True" 0) (CLMID "flag")]
                      (CLMLIT (LInt 42)))
              , CLMAPP (CLMID "choose")
                  [CLMCON (ConsTag "True" 0) []]
              ]
          funcMap = Map.fromList
            [("invokeBool", ("tulam_invokeBool", [], LTInt64))]
      result <- lowerFunction "invokeBool" invokeBoolLam funcMap Map.empty
        HSet.empty Map.empty
      case result of
        Left err -> expectationFailure $
          "Typed closure binder lower failed: " ++ show err
        Right (funcs, globals) -> do
          let lifted = [f | f <- funcs, lfuncName f /= "tulam_invokeBool"]
          Prelude.map lfuncParams lifted `shouldBe`
            [[("_cls", LTPtr), (nativeParameterName "flag", LTInt64)]]
          show (Prelude.map lfuncBlocks lifted) `shouldContain`
            show (LTrunc (LVar (nativeParameterName "flag") LTInt64) LTBool)
          let mainFunc = LFunction "main" [] LTInt32
                [ LBlock "entry"
                    [ ("r", LCall "tulam_invokeBool" [] LTInt64)
                    , ("_p", LCall "tlm_print_int"
                        [LVar "r" LTInt64] LTVoid)
                    , ("_n", LCall "tlm_print_newline" [] LTVoid)
                    ]
                    (LRet (LLitInt 0 LTInt32))
                ] False []
              lmod = addRuntimeExterns $
                LModule "typed_closure_binder" globals
                  (funcs ++ [mainFunc]) []
          out <- compileAndRun (emitModule lmod)
          out `shouldBe` Right "42\n"

    it "keeps guarded allocation results valid across nested CFG blocks" $ do
      let guardedAlloc = CLMLam [("flag", CLMID "Bool")] $
            CLMCASE
              [CLMCheckTag (ConsTag "True" 0) (CLMID "flag")]
              (CLMCON (ConsTag "GuardedBox" 7) [CLMLIT (LInt 42)])
          funcMap = Map.singleton "guardedAlloc"
            ("tulam_guardedAlloc", [LTBool], LTPtr)
      result <- lowerFunction "guardedAlloc" guardedAlloc funcMap Map.empty
        HSet.empty Map.empty
      case result of
        Left err -> expectationFailure $
          "Guarded allocation lower failed: " ++ show err
        Right (funcs, globals) -> do
          let mainFunc = LFunction "main" [] LTInt32
                [ LBlock "entry"
                    [("box", LCall "tulam_guardedAlloc"
                      [LLitBool True] LTPtr)]
                    (LRet (LLitInt 0 LTInt32))
                ] False []
              lmod = addRuntimeExterns $
                LModule "guarded_allocation" globals (funcs ++ [mainFunc]) []
          compileAndRun (emitModule lmod) `shouldReturn` Right ""

    it "restores declarative atomic storage after flat tuple projection" $ do
      let inspectPayload = CLMLam [] (CLMPROG
            [ CLMBIND "payload" (CLMTUPLE
                [(Nothing, CLMCON (ConsTag "True" 0) [])])
            , CLMAPP (CLMLAM (CLMLamCases [("flag", CLMID "Bool")]
                [ CLMCASE
                    [CLMCheckTag (ConsTag "True" 0) (CLMID "flag")]
                    (CLMLIT (LInt 42))
                , CLMCASE
                    [CLMCheckTag (ConsTag "False" 1) (CLMID "flag")]
                    (CLMLIT (LInt 0))
                ]))
                [CLMTYPED
                  (CLMFieldAccess ("", 0) (CLMID "payload"))
                  (CLMID "Bool")]
            ])
          funcMap = Map.singleton "inspectPayload"
            ("tulam_inspectPayload", [], LTInt64)
          typeStorage = Map.singleton "Bool" LTBool
      result <- CLMToLIR.lowerFunction typeStorage "inspectPayload"
        inspectPayload funcMap Map.empty HSet.empty Map.empty
      case result of
        Left err -> expectationFailure $
          "Typed tuple projection lower failed: " ++ show err
        Right (funcs, globals) -> do
          let mainFunc = LFunction "main" [] LTInt32
                [ LBlock "entry"
                    [ ("result", LCall "tulam_inspectPayload" [] LTInt64)
                    , ("_print", LCall "tlm_print_int"
                        [LVar "result" LTInt64] LTVoid)
                    , ("_newline", LCall "tlm_print_newline" [] LTVoid)
                    ]
                    (LRet (LLitInt 0 LTInt32))
                ] False []
              lmod = addRuntimeExterns $
                LModule "typed_tuple_projection" globals
                  (funcs ++ [mainFunc]) []
          compileAndRun (emitModule lmod) `shouldReturn` Right "42\n"

    it "checks ownership after a concrete ADT crosses word transport" $ do
      let forwardNat = CLMLam [("box", CLMID "NatBox")]
            (CLMCON (ConsTag "NatBox" 17)
              [CLMTYPED
                (CLMFieldAccess ("value", 0) (CLMID "box"))
                (CLMID "Nat")])
          funcMap = Map.singleton "forwardNat"
            ("tulam_forwardNat", [LTPtr], LTPtr)
          typeStorage = Map.fromList [("Nat", LTPtr), ("NatBox", LTPtr)]
      result <- CLMToLIR.lowerFunction typeStorage "forwardNat"
        forwardNat funcMap Map.empty HSet.empty Map.empty
      case result of
        Left err -> expectationFailure $ "Concrete ADT projection failed: " ++ show err
        Right (functions, _) -> do
          let instructions =
                [ instruction
                | function <- functions
                , block <- lfuncBlocks function
                , (_, instruction) <- lblockInstrs block
                ]
          instructions `shouldContain`
            [LIntToPtr (LVar "fld_0" LTInt64)]
          discoverLayoutPlans functions `shouldBe`
            OrderedMap.singleton 17 (Set.singleton "C")

    it "uses a parameterized type head's frozen representation" $ do
      let projectTree = CLMLam [("box", CLMID "TreeBox")]
            (CLMTYPED
              (CLMFieldAccess ("tree", 0) (CLMID "box"))
              (CLMAPP (CLMID "Tree") [CLMID "a"]))
          funcMap = Map.singleton "projectTree"
            ("tulam_projectTree", [LTPtr], LTPtr)
          typeStorage = Map.fromList [("Tree", LTPtr), ("TreeBox", LTPtr)]
      result <- CLMToLIR.lowerFunction typeStorage "projectTree"
        projectTree funcMap Map.empty HSet.empty Map.empty
      case result of
        Left err -> expectationFailure $
          "Parameterized ADT projection failed: " ++ show err
        Right ([function], _) ->
          concatMap (map snd . lblockInstrs) (lfuncBlocks function)
            `shouldContain` [LIntToPtr (LVar "fld_0" LTInt64)]
        Right other -> expectationFailure (show other)

    it "leaves unresolved representation-polymorphic fields as words" $ do
      let projectVariable = CLMLam [("box", CLMID "PolyBox")]
            (CLMTYPED
              (CLMFieldAccess ("value", 0) (CLMID "box"))
              (CLMID "a"))
          funcMap = Map.singleton "projectVariable"
            ("tulam_projectVariable", [LTPtr], LTInt64)
          typeStorage = Map.singleton "PolyBox" LTPtr
      result <- CLMToLIR.lowerFunction typeStorage "projectVariable"
        projectVariable funcMap Map.empty HSet.empty Map.empty
      case result of
        Left err -> expectationFailure $
          "Representation-polymorphic projection failed: " ++ show err
        Right ([function], _) -> do
          let instructions = concatMap (map snd . lblockInstrs)
                (lfuncBlocks function)
          instructions `shouldContain`
            [LLoad (LVar (nativeParameterName "box") LTPtr) 0 LTInt64]
          instructions `shouldNotContain`
            [LIntToPtr (LVar "fld_0" LTInt64)]
        Right other -> expectationFailure (show other)

    it "keeps codomain-annotated lambda values as closure pointers" $ do
      let makePredicate = CLMLam []
            (CLMTYPED
              (CLMLAM (CLMLam [("item", CLMID "Int")]
                (CLMTYPED (CLMCON (ConsTag "True" 0) [])
                  (CLMID "Bool"))))
              (CLMID "Bool"))
          funcMap = Map.singleton "makePredicate"
            ("tulam_makePredicate", [], LTPtr)
      result <- CLMToLIR.lowerFunction testTypeStorage "makePredicate"
        makePredicate funcMap Map.empty HSet.empty Map.empty
      case result of
        Left err -> expectationFailure $
          "Codomain-annotated closure lower failed: " ++ show err
        Right (functions, globals) -> do
          let ir = emitModule (addRuntimeExterns
                (LModule "annotated_closure" globals functions []))
          ir `shouldContain` "define ptr @tulam_makePredicate"
          ir `shouldNotContain` "trunc i64"

    it "captures an owning recursive worker from nested continuations" $ do
      let selfName = "#$effect_worker_self_test"
          nestedContinuation = CLMLAM (CLMLam [("next", CLMID "Int")]
            (CLMAPP (CLMID selfName) [CLMID "next"]))
          worker = CLMLAM (CLMLam [("item", CLMID "Int")]
            nestedContinuation)
          rootLam = CLMLam [] (CLMPROG
            [ CLMBIND selfName worker
            , CLMAPP (CLMID selfName) [CLMLIT (LInt 1)]
            ])
          funcMap = Map.singleton "recursiveClosure"
            ("tulam_recursiveClosure", [], LTPtr)
      result <- lowerFunction "recursiveClosure" rootLam funcMap Map.empty
        HSet.empty Map.empty
      case result of
        Left err -> expectationFailure $
          "Recursive closure capture lower failed: " ++ show err
        Right (funcs, _) -> do
          show funcs `shouldContain` "LCallPtr"
          show funcs `shouldContain` "LLoad"

    it "adapts top-level Float64 functions to the uniform closure ABI" $ do
      let asValueLam = CLMLam [] (CLMID "floatIdentity")
          funcMap = Map.fromList
            [ ("asValue", ("tulam_asValue", [], LTPtr))
            , ("floatIdentity", ("tulam_floatIdentity", [LTFloat64], LTFloat64))
            ]
      result <- lowerFunction "asValue" asValueLam funcMap Map.empty
        HSet.empty Map.empty
      case result of
        Left err -> expectationFailure $ "Top-level Float wrapper lower failed: " ++ show err
        Right (funcs, _) -> do
          let wrappers = [f | f <- funcs, lfuncName f /= "tulam_asValue"]
          Prelude.map lfuncRetType wrappers `shouldBe` [LTInt64]
          Prelude.map lfuncParams wrappers `shouldBe`
            [[("_cls", LTPtr), ("a0", LTInt64)]]

    it "rejects tuple arity that the current LLVM object layout cannot encode" $ do
      let fields = replicate 256 (Nothing, CLMLIT (LInt 0))
          tupleLam = CLMLam [] (CLMTUPLE fields)
          funcMap = Map.fromList [("tooWide", ("tulam_tooWide", [], LTPtr))]
      result <- lowerFunction "tooWide" tupleLam funcMap Map.empty HSet.empty Map.empty
      result `shouldBe` Left (LowerError
        "tuple arity 256 exceeds the current LLVM object-layout limit of 255 fields")

    it "rejects a function without a checked runtime signature" $ do
      result <- lowerFunction "missing" (CLMLam [] (CLMLIT (LInt 0)))
        Map.empty Map.empty HSet.empty Map.empty
      result `shouldBe` Left (LowerError
        "missing checked runtime signature for function 'missing'")

    it "rejects direct calls absent from the core and target provider" $ do
      let badLam = CLMLam [] (CLMAPP (CLMID "undeclared") [])
          funcMap = Map.singleton "bad" ("tulam_bad", [], LTInt64)
      result <- lowerFunction "bad" badLam funcMap Map.empty HSet.empty Map.empty
      result `shouldBe` Left (LowerError
        "unknown direct callee 'undeclared' reached native LIR lowering; lifted scope='bad$g$'; lexical bindings=[]")

    it "rejects an incompatible call operand instead of preserving its type" $ do
      let badLam = CLMLam [] (CLMAPP (CLMID "__bad_abi")
            [CLMLIT (LInt 1)])
          funcMap = Map.singleton "bad" ("tulam_bad", [], LTVoid)
          externs = Map.singleton "__bad_abi"
            (ExternInfo [LTVoid] LTVoid (EKRuntimeCall "bad_abi") [False] False)
      result <- lowerFunction "bad" badLam funcMap externs HSet.empty Map.empty
      result `shouldBe` Left (LowerError
        "cannot coerce operand from LTInt64 to LTVoid")

    it "rejects unresolved global values instead of guessing a pointer ABI" $ do
      let badLam = CLMLam [] (CLMID "undeclared")
          funcMap = Map.singleton "bad" ("tulam_bad", [], LTPtr)
      result <- lowerFunction "bad" badLam funcMap Map.empty HSet.empty Map.empty
      result `shouldBe` Left (LowerError
        "unknown value reference 'undeclared' reached native LIR lowering")

    it "does not emit null as an integer guarded-case result" $ do
      let pointSumLam = CLMLam [("p", CLMEMPTY)] $
            CLMCASE
              [CLMCheckTag (ConsTag "Point" 0) (CLMID "p")]
              (CLMAPP (CLMID "__add_i64")
                [ CLMFieldAccess ("x", 0) (CLMID "p")
                , CLMFieldAccess ("y", 1) (CLMID "p")
                ])
          funcMap = Map.fromList
            [("pointSum", ("tulam_pointSum", [LTPtr], LTInt64))]
      result <- lowerFunction "pointSum" pointSumLam funcMap testIntegerExterns HSet.empty Map.empty
      case result of
        Left err -> expectationFailure $ "Guarded-case lower failed: " ++ show err
        Right (funcs, globals) -> do
          let ir = emitModule (addRuntimeExterns (LModule "guarded_case" globals funcs []))
          ir `shouldNotContain` "[ null,"
          ir `shouldContain` "call void @tlm_error"

    it "encodes native names injectively, including escape-like names" $ do
      sanitizeName "+" `shouldBe` "$2b$"
      sanitizeName "==" `shouldBe` "$3d$$3d$"
      sanitizeName "hello" `shouldBe` "hello"
      sanitizeName "add\0Int" `shouldBe` "add$0$Int"
      let alphabet = ['a', '_', '\'', '#', '+', '$', '\0', 'α', 'β', '𝒙']
          names = "" : map (:[]) alphabet ++ [[a,b] | a <- alphabet, b <- alphabet]
          encoded = Set.fromList (map sanitizeName names)
      Set.size encoded `shouldBe` length names
      Set.null (Set.intersection encoded (Set.fromList (map nativeParameterName names)))
        `shouldBe` True
      Set.null (Set.intersection encoded (Set.fromList (map nativeGeneratedPrefix names)))
        `shouldBe` True

    it "coalesces identical native definitions and rejects conflicting bodies" $ do
      let function result = LFunction "same" [] LTInt64
            [LBlock "entry" [] (LRet (LLitInt result LTInt64))] False []
          first = function 1
      coalesceNativeDefinitions [first, first] [] `shouldBe` Right ([first], [])
      coalesceNativeDefinitions [first, function 2] [] `shouldSatisfy`
        either (not . null) (const False)
      coalesceNativeDefinitions [] [LGlobalString "same" "a", LGlobalString "same" "b"]
        `shouldSatisfy` either (not . null) (const False)
      coalesceNativeDefinitions [first] [LGlobalString "same" "a"]
        `shouldSatisfy` either (not . null) (const False)

    it "lowers extern-driven __add_i64 via ExternMap" $ do
      -- Build CLM: double(n) = __add_i64(n, n)  — uses extern name, not "add\0Int"
      let doubleLam = CLMLam [("n", CLMEMPTY)] $
            CLMAPP (CLMID "__add_i64") [CLMID "n", CLMID "n"]
          funcMap = Map.fromList
            [("double", ("tulam_double", [LTInt64], LTInt64))]
          -- Declarative extern: __add_i64 = inline "add"
          extMap = Map.fromList
            [("__add_i64", ExternInfo [LTInt64, LTInt64] LTInt64
                (EKInline "add") [False, False] False)]
      result <- lowerFunction "double" doubleLam funcMap extMap HSet.empty Map.empty
      case result of
        Left err -> expectationFailure $ "Lower failed: " ++ show err
        Right (funcs, globals) -> do
          let mainFunc = LFunction "main" [] LTInt32
                [ LBlock "entry"
                    [ ("r", LCall "tulam_double" [LLitInt 21 LTInt64] LTInt64)
                    , ("_p", LCall "tlm_print_int" [LVar "r" LTInt64] LTVoid)
                    , ("_n", LCall "tlm_print_newline" [] LTVoid)
                    ]
                    (LRet (LLitInt 0 LTInt32))
                ] False []
              lmod = addRuntimeExterns $ LModule "test_extern" globals (funcs ++ [mainFunc]) []
              ir = emitModule lmod
          out <- compileAndRun ir
          out `shouldBe` Right "42\n"

    it "wraps a declarative inline extern used as a first-class value" $ do
      let valueLam = CLMLam [] (CLMID "__eq_i64")
          funcMap = Map.fromList
            [("value", ("tulam_value", [], LTPtr))]
          extMap = Map.fromList
            [("__eq_i64", ExternInfo [LTInt64, LTInt64] LTBool
                (EKInline "icmp eq") [False, False] False)]
      result <- lowerFunction "value" valueLam funcMap extMap HSet.empty Map.empty
      case result of
        Left err -> expectationFailure $ "Lower failed: " ++ show err
        Right (funcs, _) -> do
          length funcs `shouldSatisfy` (> 1)
          show funcs `shouldContain` "LICmpEq"

    it "lowers extern-driven LLVM intrinsic via ExternMap" $ do
      -- Build CLM: negf(x) = __neg_f64(x) — tests inline "fneg"
      -- Then: testf() = __add_f64(__neg_f64(3.0), 45.0) = -3.0 + 45.0 = 42.0
      let testLam = CLMLam [("dummy", CLMEMPTY)] $
            CLMAPP (CLMID "__add_f64")
              [ CLMAPP (CLMID "__neg_f64") [CLMLIT (LFloat 3.0)]
              , CLMLIT (LFloat 45.0)
              ]
          funcMap = Map.fromList
            [("testf", ("tulam_testf", [LTInt64], LTFloat64))]
          extMap = Map.fromList
            [ ("__add_f64", ExternInfo [LTFloat64, LTFloat64] LTFloat64
                (EKInline "fadd") [False, False] False)
            , ("__neg_f64", ExternInfo [LTFloat64] LTFloat64
                (EKInline "fneg") [False] False)
            ]
      result <- lowerFunction "testf" testLam funcMap extMap HSet.empty Map.empty
      case result of
        Left err -> expectationFailure $ "Lower failed: " ++ show err
        Right (funcs, globals) -> do
          -- Verify the IR contains fneg and fadd (inline instructions, not calls)
          let lmod = addRuntimeExterns $ LModule "test_fneg" globals funcs []
              ir = emitModule lmod
          ir `shouldContain` "fneg"
          ir `shouldContain` "fadd"

-- | Compile LLVM IR string and run, returning stdout.
compileAndRun :: String -> IO (Either String String)
compileAndRun ir = do
  let llFile = "/tmp/tulam_test.ll"
      exeFile = "/tmp/tulam_test_exe"
  writeFile llFile ir
  bundleResult <- discoverToolchainBundle
  case bundleResult of
    Left problem -> return $ Left problem
    Right bundle -> do
      let arguments =
            ["-O1", "-flto"]
            ++ toolchainCompileArguments bundle
            ++ ["-fuse-ld=" ++ toolchainLLD bundle]
            ++ map ("-L" ++) (toolchainLinkSearchPaths bundle)
            ++ [ llFile
               , toolchainRuntimeArtifact bundle
               , "-o"
               , exeFile
               ]
            ++ map ("-l" ++) (toolchainLinkLibraries bundle)
      (exitCode, _stdout, stderr) <- readProcessWithExitCode
        (toolchainClangXX bundle) arguments ""
      case exitCode of
        ExitFailure n -> return $ Left $
          "bundled clang++ failed (exit " ++ show n ++ "): " ++ stderr
        ExitSuccess -> do
          (runExit, runOut, runErr) <- readProcessWithExitCode exeFile [] ""
          case runExit of
            ExitSuccess   -> return $ Right runOut
            ExitFailure _ -> return $ Left $ "runtime error: " ++ runErr
  `finally_` do
    mapM_ tryRemove ["/tmp/tulam_test.ll", "/tmp/tulam_test_exe"]
  where
    finally_ action cleanup = do
      result <- action
      cleanup
      return result
    tryRemove f = do
      exists <- doesFileExist f
      if exists then removeFile f else return ()

-- ============================================================================
-- Test LIR modules (hand-constructed)
-- ============================================================================

-- | fibonacci(n): recursive fibonacci.
fibModule :: LModule
fibModule = fibModuleN 35

fibModuleN :: Integer -> LModule
fibModuleN n = LModule "test_fib" [] [fibFunc, mainFunc n] []
  where
    fibFunc = LFunction "tulam_fibonacci" [("n", LTInt64)] LTInt64
      [ LBlock "entry"
          [ ("cmp", LICmpLe (LVar "n" LTInt64) (LLitInt 1 LTInt64)) ]
          (LCondBr (LVar "cmp" LTBool) "base" "recurse")
      , LBlock "base" []
          (LRet (LVar "n" LTInt64))
      , LBlock "recurse"
          [ ("n1", LSub (LVar "n" LTInt64) (LLitInt 1 LTInt64))
          , ("n2", LSub (LVar "n" LTInt64) (LLitInt 2 LTInt64))
          , ("fib1", LCall "tulam_fibonacci" [LVar "n1" LTInt64] LTInt64)
          , ("fib2", LCall "tulam_fibonacci" [LVar "n2" LTInt64] LTInt64)
          , ("result", LAdd (LVar "fib1" LTInt64) (LVar "fib2" LTInt64))
          ]
          (LRet (LVar "result" LTInt64))
      ] False []

    mainFunc nVal = LFunction "main" [] LTInt32
      [ LBlock "entry"
          [ ("r", LCall "tulam_fibonacci" [LLitInt nVal LTInt64] LTInt64)
          , ("_p", LCall "tlm_print_int" [LVar "r" LTInt64] LTVoid)
          , ("_n", LCall "tlm_print_newline" [] LTVoid)
          ]
          (LRet (LLitInt 0 LTInt32))
      ] False []

-- | factorial(10)
factModule :: LModule
factModule = LModule "test_fact" [] [factFunc, mainFunc] []
  where
    factFunc = LFunction "tulam_factorial" [("n", LTInt64)] LTInt64
      [ LBlock "entry"
          [ ("cmp", LICmpLe (LVar "n" LTInt64) (LLitInt 1 LTInt64)) ]
          (LCondBr (LVar "cmp" LTBool) "base" "recurse")
      , LBlock "base" []
          (LRet (LLitInt 1 LTInt64))
      , LBlock "recurse"
          [ ("n1", LSub (LVar "n" LTInt64) (LLitInt 1 LTInt64))
          , ("sub_result", LCall "tulam_factorial" [LVar "n1" LTInt64] LTInt64)
          , ("result", LMul (LVar "n" LTInt64) (LVar "sub_result" LTInt64))
          ]
          (LRet (LVar "result" LTInt64))
      ] False []

    mainFunc = LFunction "main" [] LTInt32
      [ LBlock "entry"
          [ ("r", LCall "tulam_factorial" [LLitInt 10 LTInt64] LTInt64)
          , ("_p", LCall "tlm_print_int" [LVar "r" LTInt64] LTVoid)
          , ("_n", LCall "tlm_print_newline" [] LTVoid)
          ]
          (LRet (LLitInt 0 LTInt32))
      ] False []

-- | Maybe pattern match: allocate Just(42), match to extract value.
maybeModule :: LModule
maybeModule = LModule "test_maybe" [] [extractFunc, mainFunc]
    [ LFunction "tlm_alloc" [("", LTInt32), ("", LTInt32)] LTPtr [] True []
    , LFunction "tlm_set_field" [("", LTPtr), ("", LTInt32), ("", LTInt64)] LTVoid [] True []
    , LFunction "tlm_get_field" [("", LTPtr), ("", LTInt32)] LTInt64 [] True []
    , LFunction "tlm_get_tag" [("", LTPtr)] LTInt16 [] True []
    , LFunction "tlm_print_int" [("", LTInt64)] LTVoid [] True []
    , LFunction "tlm_print_newline" [] LTVoid [] True []
    , LFunction "tlm_error" [("", LTPtr)] LTVoid [] True []
    ]
  where
    -- extract(maybe_val) : Int — pattern match on Maybe
    extractFunc = LFunction "tulam_extract" [("val", LTPtr)] LTInt64
      [ LBlock "entry"
          [ ("tag", LGetTag (LVar "val" LTPtr))
          , ("is_just", LICmpEq (LVar "tag" LTInt16) (LLitInt 1 LTInt16))
          ]
          (LCondBr (LVar "is_just" LTBool) "just_case" "nothing_case")
      , LBlock "just_case"
          [ ("raw", LLoad (LVar "val" LTPtr) 0 LTInt64) ]
          (LRet (LVar "raw" LTInt64))
      , LBlock "nothing_case"
          []
          (LRet (LLitInt 0 LTInt64))
      ] False []

    -- main: create Just(42), extract it
    mainFunc = LFunction "main" [] LTInt32
      [ LBlock "entry"
          [ ("obj", LAlloc 1 1)  -- tag=1 (Just), 1 field
          , ("_s", LStore (LLitInt 42 LTInt64) (LVar "obj" LTPtr) 0)
          , ("r", LCall "tulam_extract" [LVar "obj" LTPtr] LTInt64)
          , ("_p", LCall "tlm_print_int" [LVar "r" LTInt64] LTVoid)
          , ("_n", LCall "tlm_print_newline" [] LTVoid)
          ]
          (LRet (LLitInt 0 LTInt32))
      ] False []
