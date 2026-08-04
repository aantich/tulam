function f19_first(tupleItem:{Int, Bool, String}) : Int = match tupleItem
    | {number, _, _} -> number;

function f19_assert(name:String, condition:Bool) : Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Unit = action {
    f19_assert("tuple pattern", f19_first({42, True, "answer"}) == 42);
};
