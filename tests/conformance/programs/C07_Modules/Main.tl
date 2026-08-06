module C07_Modules.Main;
import C07_Modules.Support;

function c07_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    c07_assert("module import", c07_double(21) == 42);
    c07_assert("imported declaration", c07_seed() == 20);
};
