function f18_name(person:{name:String, ..r}) : String = person.name;

function f18_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    f18_assert("open structural record", f18_name({name = "Ada", age = 36}) == "Ada");
};
