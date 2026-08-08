algebra P70CheckedEq(a:Type) = {
    function checkedEq(x:a, y:a) : Bool;

    derive {
        function checkedEq(x:a, y:a) : Bool =
            let available = requireEvidence(Eq(Int)) in
            structuralEq(reflect(x), x, y)
    }
};

type P70Box = P70Box * item:Int;
instance P70CheckedEq(P70Box) = derive;

function p70_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    p70_assert("direct evidence request succeeds",
        checkedEq(P70Box(4), P70Box(4)));
    p70_assert("generated provider still compares fields",
        not(checkedEq(P70Box(4), P70Box(5))));
};
