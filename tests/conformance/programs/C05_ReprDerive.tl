/// Derivation, primitive-facing representations, invariants, and repr casts.

type C05Digit = C05Zero + C05One + C05Two deriving Eq, Show;

repr C05Digit as Int default where {
    function toRepr(item:C05Digit) : Int = match item
        | C05Zero -> 0
        | C05One -> 1
        | C05Two -> 2;
    function fromRepr(encoded:Int) : C05Digit = match encoded
        | 0 -> C05Zero
        | 1 -> C05One
        | _ -> C05Two;
    invariant(encoded:Int) = encoded >= 0
};

function c05_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    c05_assert("derived equality", C05One == C05One);
    c05_assert("derived inequality", C05One != C05Two);
    c05_assert("derived show", show(C05Two) == "C05Two");
    c05_assert("to repr", (C05Two as Int) == 2);
    c05_assert("from repr", (1 as C05Digit) == C05One);
    c05_assert("round trip", ((C05One as Int) as C05Digit) == C05One);
};
