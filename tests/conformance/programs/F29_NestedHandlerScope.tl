/// The nearest lexical handler wins, an outer handler is restored after an
/// inner scope, and resume reinstalls the same handler deeply.

effect F29Step = {
    function f29_step(item:Int) : Int
};

handler F29AddOne : F29Step = {
    function f29_step(item) = resume(item + 1)
};

handler F29AddTen : F29Step = {
    function f29_step(item) = resume(item + 10)
};

function f29_twice() : Eff { step:F29Step } Int = action {
    first <- f29_step(1);
    f29_step(first)
};

function f29_scoped() : Eff { step:F29Step } Int = action {
    inner <- handle f29_step(1) with F29AddTen;
    f29_step(inner)
};

function f29_nested() : Eff { step:F29Step } Int = action {
    inner <- handle f29_twice() with F29AddTen;
    f29_step(inner)
};

function f29_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    f29_assert("nearest lexical handler wins",
        (handle f29_nested() with F29AddOne) == 22);
    f29_assert("outer handler is restored",
        (handle f29_scoped() with F29AddOne) == 12);
    f29_assert("resume reinstalls handler deeply",
        (handle f29_twice() with F29AddOne) == 3);
};
