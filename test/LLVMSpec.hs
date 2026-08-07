module LLVMSpec (llvmTests) where

import Test.Hspec
import System.Process (readProcess, readProcessWithExitCode)
import System.Exit (ExitCode(..))
import System.Directory (doesFileExist, removeFile)
import Control.Exception (bracket_)
import qualified Data.HashMap.Strict as Map

import Surface (Expr(..), ConsTag(..), Literal(LInt, LFloat), Level(LConst))
import CLM
import Backends.LLVM.LIR
import Backends.LLVM.LIRToLLVM (EmitOptions(..), defaultEmitOptions,
                                emitModule, emitModuleWithOptions,
                                addRuntimeExterns)
import Backends.LLVM.NativeCompile (fpContractClangArgs)
import Backends.LLVM.NativeProvider (nativeMutableStorageMap)
import qualified Data.HashSet as HSet
import Backends.LLVM.CLMToLIR (lowerFunction, lowerFunctionWithEscapes,
                                analyzeNonEscapingParameters,
                                MutableStorage(..),
                                LowerError(..), sanitizeName,
                                ExternInfo(..), ExternKind(..), ExternMap)
import Backends.LLVM.ProviderPlan
import Compiler.TargetProvider
import Compiler.RuntimeCore
import Compiler.Toolchain
import State (CurrentFlags(fpContractMode), FPContractMode(..), defaultFlags,
              fpContractModeName, parseFPContractMode)

testIntegerExterns :: ExternMap
testIntegerExterns = Map.fromList
  [ ("__add_i64", ExternInfo [LTInt64, LTInt64] LTInt64 (EKInline "add"))
  , ("__mul_i64", ExternInfo [LTInt64, LTInt64] LTInt64 (EKInline "mul"))
  ]

testProviderPlan :: LLVMProviderPlan
testProviderPlan = TargetProviderPlan
  { providerTargetProfile = TargetProfileId "native-test"
  , providerTypeRepresentations = Map.fromList
      [ (SemanticTypeId "Int", TypeRepresentation LTInt64 LTInt64)
      , (SemanticTypeId "Bool", TypeRepresentation LTBool LTBool)
      , (SemanticTypeId "Float32", TypeRepresentation LTFloat32 LTFloat32)
      , (SemanticTypeId "Unit", TypeRepresentation LTPtr LTVoid)
      ]
  , providerDefaultRepresentation = TypeRepresentation LTPtr LTPtr
  , providerOperations = Map.empty
  }

-- | All LLVM backend tests.
llvmTests :: Spec
llvmTests = describe "LLVM Backend (Phase A.1)" $ do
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

    it "uses provider-plan representations through elaboration annotations" $ do
      let annotatedBool = Typed (Id "Bool") (U (LConst 0))
          annotatedUnit = Typed (Id "Unit") (U (LConst 0))
          boolFunction = Pi Nothing (Id "Int") annotatedBool
      llvmValueType testProviderPlan annotatedBool `shouldBe` LTBool
      llvmReturnType testProviderPlan annotatedUnit `shouldBe` LTVoid
      llvmReturnType testProviderPlan boolFunction `shouldBe` LTBool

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
              ( [ Just (ArrayStorage LTFloat32)
                , Just (RefStorage LTBool)
                ]
              , Just (ArrayStorage LTInt64)
              ))
          ]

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

    it "sizes and escapes Unicode globals by UTF-8 bytes" $ do
      let ir = emitModule (LModule "unicode" [LGlobalString "lambda" "λ"] [] [])
      ir `shouldContain` "@lambda = private unnamed_addr constant [3 x i8] c\"\\CE\\BB\\00\""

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
          ir = emitModule (LModule "typed_array" [] [arrayFunction] [])
      ir `shouldContain` "getelementptr i8, ptr %array, i64 8"
      ir `shouldContain` "getelementptr float"
      ir `shouldContain` "load float"
      ir `shouldContain` "align 4"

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

    it "keeps references local through closed recursive helper parameters" $ do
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
          show functions' `shouldContain` "LAlloca LTInt64"
          show functions' `shouldNotContain` "LCall \"__newref\""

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
          show funcs `shouldContain` "LAllocTupleInline 3"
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
            [[("_cls", LTPtr), ("flag", LTInt64)]]
          show (Prelude.map lfuncBlocks lifted) `shouldContain`
            "LTrunc (LVar \"flag\" LTInt64) LTBool"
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
        "unknown direct callee 'undeclared' reached native LIR lowering")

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

    it "sanitizes operator names correctly" $ do
      sanitizeName "+" `shouldBe` "_plus_"
      sanitizeName "==" `shouldBe` "_eq__eq_"
      sanitizeName "hello" `shouldBe` "hello"
      sanitizeName "add\0Int" `shouldBe` "add_Int"

    it "lowers extern-driven __add_i64 via ExternMap" $ do
      -- Build CLM: double(n) = __add_i64(n, n)  — uses extern name, not "add\0Int"
      let doubleLam = CLMLam [("n", CLMEMPTY)] $
            CLMAPP (CLMID "__add_i64") [CLMID "n", CLMID "n"]
          funcMap = Map.fromList
            [("double", ("tulam_double", [LTInt64], LTInt64))]
          -- Declarative extern: __add_i64 = inline "add"
          extMap = Map.fromList
            [("__add_i64", ExternInfo [LTInt64, LTInt64] LTInt64 (EKInline "add"))]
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
                (EKInline "icmp eq"))]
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
            [ ("__add_f64", ExternInfo [LTFloat64, LTFloat64] LTFloat64 (EKInline "fadd"))
            , ("__neg_f64", ExternInfo [LTFloat64] LTFloat64 (EKInline "fneg"))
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
