/// Runtime reflection carries semantic type identity and never target layout.

type C34Box(a:Type) = C34Box * item:a;

function c34_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    c34_assert("primitive semantic name",
        runtimeTypeName(runtimeTypeRep(42)) == "Int");
    c34_assert("data semantic name",
        runtimeTypeName(runtimeTypeRep(C34Box(42))) == "C34Box(Int)");
    c34_assert("string semantic name",
        runtimeTypeName(runtimeTypeRep("text")) == "String");
};
