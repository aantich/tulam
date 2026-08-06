/// Structure evidence is storable, passable, returnable, and existentially packageable.

algebra F05Named(a:Type) = {
    function f05_name(item:a) : String
};

instance F05Named(Int) = {
    function f05_name(item:Int) = show(item)
};

type F05Dictionary(a:Type) = display:a -> String;

function f05_dictionary[a:Type]() : F05Dictionary(a)
    requires F05Named(a) = F05Dictionary(f05_name);

function f05_use[a:Type](dictionary:F05Dictionary(a), item:a) : String =
    dictionary.display(item);

function f05_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    f05_assert("first-class evidence", f05_use(f05_dictionary(), 42) == "42");
};
