module F08.CanonicalModules;

export (f08_public);

function f08_public() : Int = 42;

function f08_assert(name:String, condition:Bool) : Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Unit = action {
    f08_assert("canonical export", f08_public() == 42);
};
