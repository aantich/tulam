/// Native provider acceptance: primitive algebra calls must be selected from
/// Backend.LLVM.Native and lowered with its declared storage representations.

function p58_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    putStrLn("=== Declarative Native Primitive Provider ===");
    p58_assert("integer addition mapping", 20 + 22 == 42);
    p58_assert("integer multiplication mapping", 6 * 7 == 42);
    p58_assert("integer division mapping", div(84, 2) == 42);
    p58_assert("float arithmetic mapping", 1.5 + 2.5 == 4.0);
    p58_assert("LLVM intrinsic mapping", sqrt(81.0) == 9.0);
    p58_assert("runtime string mapping", concat("tuple", "-lambda") == "tuple-lambda");
    p58_assert("character comparison mapping", 'B' > 'A');
    putStrLn("=== Done ===");
};
