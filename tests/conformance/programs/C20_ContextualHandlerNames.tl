/// Contextual lifecycle clauses coexist with effect operations literally named
/// return and finally.

effect C20Named = {
    function return(item:Int) : Int;
    function finally(item:Int) : Int
};

handler C20Handler : C20Named = {
    return(item) = item + 1;
    finally() = putStrLn("  PASS: lifecycle finalizer is contextual");
    function return(item) = resume(item + 1);
    function finally(item) = resume(item + 2)
};

function c20_value() : Eff { named:C20Named } Int = action {
    left <- return(19);
    right <- finally(20);
    left + right
};

function c20_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    c20_assert("operation names do not become lifecycle clauses",
        (handle c20_value() with C20Handler) == 43);
};
