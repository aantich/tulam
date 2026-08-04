effect F20Yield = {
    function f20_yield() : Int
};

handler F20Once : F20Yield = {
    function f20_yield() = resume(42)
};

function f20_assert(name:String, condition:Bool) : Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Unit = action {
    f20_assert("scoped resume", handle f20_yield() with F20Once == 42);
};
