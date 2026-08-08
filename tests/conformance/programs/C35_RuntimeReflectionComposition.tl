/// RuntimeTypeRep is an ordinary typed value and composes through functions.

type C35Choice(a:Type) = C35None + C35Some * item:a;

function c35_name(rep:RuntimeTypeRep(a)) : String = runtimeTypeName(rep);
function c35_reflected_name(item:a) : String = c35_name(runtimeTypeRep(item));

function c35_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    c35_assert("rep passed as value", c35_name(runtimeTypeRep(True)) == "Bool");
    c35_assert("generic reflection specializes", c35_reflected_name(7) == "Int");
    c35_assert("parameterized generic reflection",
        c35_reflected_name(C35Some("x")) == "C35Choice(String)");
};
