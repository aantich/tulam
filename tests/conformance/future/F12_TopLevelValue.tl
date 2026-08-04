value f12_answer : Int = 42;

function f12_assert(name:String, condition:Bool) : Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Unit = action {
    f12_assert("top-level value", f12_answer == 42);
};
