type P69Source(a:Type) = P69None + P69Some * item:a;

function p69_schema(code:DataCode(Unit, Z)) : DataCode(Unit, Z) =
    renameConstructor(
        renameConstructor(renameDataType(code, "P69Generated"),
            "P69None", "P69Absent"),
        "P69Some", "P69Present");

type P69Generated(a:Type) = p69_schema(dataCode(reflect(P69Source(a))));
instance Eq(P69Generated(a)) = derive;

function p69_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    p69_assert("parameterized generated payload",
        P69Present("x") == P69Present("x"));
    p69_assert("parameterized generated nullary",
        (P69Absent : P69Generated(Int)) == P69Absent);
};
