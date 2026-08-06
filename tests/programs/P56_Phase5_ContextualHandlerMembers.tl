/// Phase 5: return/finally are contextual handler clauses while literal
/// operations with those names remain ordinary functions.

effect P56LifecycleNames = {
    function return(item:Int) : Int;
    function finally(item:Int) : Int
};

handler P56NamedOperations : P56LifecycleNames = {
    return(item) = item + 1;
    finally() = putStrLn("  PASS: contextual finalizer remains distinct");
    function return(item) = resume(item + 1);
    function finally(item) = resume(item + 2)
};

function p56_program() : Eff { names:P56LifecycleNames } Int = action {
    first <- return(19);
    second <- finally(20);
    first + second
};

function p56_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    p56_assert("literal return/finally operations are callable",
        (handle p56_program() with P56NamedOperations) == 43);
};
