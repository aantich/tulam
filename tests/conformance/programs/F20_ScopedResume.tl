effect F20Yield = {
    function f20_yield(continue:Bool) : Int
};

handler F20Affine : F20Yield = {
    function f20_yield(continue) =
        if continue then resume(42) else 7
};

function f20_after(continue:Bool) : Eff { yield:F20Yield } Int =
    let item = f20_yield(continue) in item + 1;

function f20_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    f20_assert("scoped resume", (handle f20_yield(True) with F20Affine) == 42);
    f20_assert("affine handler resumes once",
        (handle f20_after(True) with F20Affine) == 43);
    f20_assert("affine handler may abort",
        (handle f20_after(False) with F20Affine) == 7);
};
