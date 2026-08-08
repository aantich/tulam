type P66Source = P66None + P66Some * payload:Int;

function p66_schema(code:DataCode(Unit, Z)) : DataCode(Unit, Z) =
    renameConstructor(
        renameConstructor(renameDataType(code, "P66Generated"),
            "P66None", "P66Absent"),
        "P66Some", "P66Present");

type P66Generated = p66_schema(dataCode(reflect(P66Source)));
instance Eq(P66Generated) = derive;

function p66_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    p66_assert("generated nullary", P66Absent == P66Absent);
    p66_assert("generated payload", P66Present(3) == P66Present(3));
    p66_assert("generated distinction", P66Absent != P66Present(0));
};
