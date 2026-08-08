algebra C39CheckedShow(a:Type) = {
    function checkedShow(x:a) : String;

    derive {
        function checkedShow(x:a) : String =
            let available = requireEvidence(Show(String)) in
            structuralShow(reflect(x), x)
    }
};

type C39Label = C39Label * code:Int;
instance C39CheckedShow(C39Label) = derive;

function c39_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    c39_assert("recipe requests closed evidence",
        checkedShow(C39Label(7)) == "C39Label(7)");
    c39_assert("request is compile-time only",
        checkedShow(C39Label(9)) == "C39Label(9)");
};
