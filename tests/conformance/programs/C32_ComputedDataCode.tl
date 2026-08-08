/// A Tulam function composes semantic DataCode transformations. The generated
/// declaration then follows the ordinary parser/checker/RuntimeCore path.

type C32Source = C32None + C32Some * payload:Int;

function c32_schema(code:DataCode(Unit, Z)) : DataCode(Unit, Z) =
    renameConstructor(
        renameConstructor(
            renameDataType(code, "C32Generated"),
            "C32None", "C32Absent"),
        "C32Some", "C32Present");

type C32Generated = c32_schema(dataCode(reflect(C32Source)));

instance Eq(C32Generated) = derive;
instance Show(C32Generated) = derive;

function c32_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    c32_assert("renamed nullary constructor", C32Absent == C32Absent);
    c32_assert("renamed payload constructor", C32Present(7) == C32Present(7));
    c32_assert("payload comparison", C32Present(7) != C32Present(8));
    c32_assert("constructor distinction", C32Absent != C32Present(0));
    c32_assert("generated nullary show", show(C32Absent) == "C32Absent");
    c32_assert("generated payload show", show(C32Present(4)) == "C32Present(4)");
};
