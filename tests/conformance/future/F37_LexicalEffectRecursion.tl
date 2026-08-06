/// A lexical handler around recursive effectful code requires a handler-aware
/// recursive CPS worker or an equivalent runtime frame on the selected target.

effect F37Step requires Resumption(Linear) = {
    function f37_step(item:Int) : Int
};

handler F37Increment : F37Step = {
    function f37_step(item) = resume(item + 1)
};

function f37_loop(n:Int, item:Int) : Eff { step:F37Step } Int =
    if n <= 0 then item else action {
        next <- f37_step(item);
        f37_loop(n - 1, next)
    };

function f37_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    result <- handle f37_loop(5, 0) with F37Increment;
    f37_assert("lexical handler survives effectful recursion", result == 5);
};
