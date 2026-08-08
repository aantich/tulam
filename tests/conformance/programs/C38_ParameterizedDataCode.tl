/// Computed data declarations preserve bound type parameters as scoped code.

type C38Source(a:Type) = C38None + C38Some * item:a;

function c38_schema(code:DataCode(Unit, Z)) : DataCode(Unit, Z) =
    renameConstructor(
        renameConstructor(renameDataType(code, "C38Generated"),
            "C38None", "C38Absent"),
        "C38Some", "C38Present");

type C38Generated(a:Type) = c38_schema(dataCode(reflect(C38Source(a))));
instance Eq(C38Generated(a)) = derive;

function c38_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    c38_assert("scoped Int field", C38Present(3) == C38Present(3));
    c38_assert("scoped String field", C38Present("a") != C38Present("b"));
    c38_assert("scoped nullary", (C38Absent : C38Generated(Int)) == C38Absent);
};
