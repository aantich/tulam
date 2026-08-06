/// The standard exception shape is parameterized and abortive. Raising skips
/// the source continuation, including code following the operation in actions.

effect F33Raise(err:Type) requires Resumption(Abort) = {
    function f33_raise[a:Type](error:err) : a
};

handler F33Recover : F33Raise(Int) = {
    function f33_raise[a:Type](error:Int) = error
};

function f33_fail() : Eff { raise:F33Raise(Int) } Int =
    f33_raise(7);

function f33_after_raise() : Eff { raise:F33Raise(Int) } Int = action {
    item <- f33_raise(7);
    item + 100
};

function f33_maybe_fail(flag:Bool) : Eff { raise:F33Raise(Int) } Int =
    if flag then f33_raise(7) else 42;

function f33_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    f33_assert("abortive exception handled",
        (handle f33_fail() with F33Recover) == 7);
    f33_assert("raise skips continuation",
        (handle f33_after_raise() with F33Recover) == 7);
    f33_assert("non-raising branch completes normally",
        (handle f33_maybe_fail(False) with F33Recover) == 42);
};
