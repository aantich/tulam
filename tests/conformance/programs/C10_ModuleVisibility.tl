module F17.ModuleVisibility;

private function f17_hidden() : Int = 1;
opaque type F17Token = Int;

function f17_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    f17_assert("private declaration in defining module", f17_hidden() == 1);
};
