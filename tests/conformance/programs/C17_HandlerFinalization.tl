/// Parameterized handler installations initialize locals once and finalize in
/// lexical inside-out order. Each dynamic installation finalizes exactly once.

effect C17Inner = {
    function c17_inner(item:Int) : Int
};

handler C17InnerFinalized(label:String) : C17Inner = {
    let message = concat("  PASS: ", label);
    finally() = putStrLn(message);
    function c17_inner(item) = resume(item + 1)
};

effect C17Outer = {
    function c17_outer(item:Int) : Int
};

handler C17OuterFinalized(label:String) : C17Outer = {
    let message = concat("  PASS: ", label);
    finally() = putStrLn(message);
    function c17_outer(item) = resume(item + 1)
};

function c17_value() : Eff { inner:C17Inner, outer:C17Outer } Int = action {
    innerValue <- c17_inner(40);
    c17_outer(innerValue)
};

function c17_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    result = handle
        (handle c17_value() with C17InnerFinalized("inner finalizer"))
        with C17OuterFinalized("outer finalizer");
    c17_assert("nested finalized handler preserves result", result == 42);
};
