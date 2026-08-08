type P68Box(a:Type) = P68Box * item:a;

function p68_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    p68_assert("primitive runtime type",
        runtimeTypeName(runtimeTypeRep(1)) == "Int");
    p68_assert("parameterized runtime type",
        runtimeTypeName(runtimeTypeRep(P68Box("x"))) == "P68Box(String)");
};
