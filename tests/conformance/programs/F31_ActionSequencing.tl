/// Actions type all four statement forms from left to right while preserving
/// handler scope and the final result type.

effect F31Step = {
    function f31_step(item:Int) : Int
};

handler F31AddOne : F31Step = {
    function f31_step(item) = resume(item + 1)
};

action f31_pipeline(start:Int) : Eff { step:F31Step } Int = {
    pure = start + 1;
    first <- f31_step(pure);
    f31_step(first);
    last <- f31_step(first + 1);
    last
};

action f31_pure() : Int = {
    left = 20;
    right = 22;
    left + right
};

function f31_nested_scope() : Eff { step:F31Step } Int = action {
    inner <- handle f31_step(1) with F31AddOne;
    f31_step(inner)
};

function f31_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    f31_assert("all action statement forms",
        (handle f31_pipeline(37) with F31AddOne) == 41);
    f31_assert("pure named action", f31_pure() == 42);
    f31_assert("action preserves nested handler scope",
        (handle f31_nested_scope() with F31AddOne) == 3);
};
