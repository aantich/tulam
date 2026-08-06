/// Comprehensive Phase 4 acceptance: multiple coherent repr edges, one
/// default, restricted-domain invariants, and round-trip properties.

type C14Digit = C14Zero + C14One + C14Two deriving Eq;

repr C14Digit as Int default where {
    function toRepr(item:C14Digit) : Int = match item
        | C14Zero -> 0
        | C14One -> 1
        | C14Two -> 2;
    function fromRepr(encoded:Int) : C14Digit = match encoded
        | 0 -> C14Zero
        | 1 -> C14One
        | _ -> C14Two;
    invariant(encoded:Int) = encoded >= 0
};

repr C14Digit as String where {
    function toRepr(item:C14Digit) : String = match item
        | C14Zero -> "zero"
        | C14One -> "one"
        | C14Two -> "two";
    function fromRepr(encoded:String) : C14Digit =
        if encoded == "zero" then C14Zero
        else if encoded == "one" then C14One
        else C14Two
};

function c14_int_round_trip(item:C14Digit) : C14Digit =
    (item as Int) as C14Digit;

function c14_string_round_trip(item:C14Digit) : C14Digit =
    (item as String) as C14Digit;

function c14_assert(name:String, condition:Bool) : Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Unit = action {
    putStrLn("=== Phase 4 Repr Coherence ===");
    c14_assert("default edge forward", (C14Two as Int) == 2);
    c14_assert("default edge backward", (1 as C14Digit) == C14One);
    c14_assert("default edge round trip", c14_int_round_trip(C14Zero) == C14Zero);
    c14_assert("alternate edge forward", (C14One as String) == "one");
    c14_assert("alternate edge backward", ("two" as C14Digit) == C14Two);
    c14_assert("alternate edge round trip", c14_string_round_trip(C14One) == C14One);
    c14_assert("forward edges stay distinct", if (C14Two as Int) == 2 then (C14Two as String) == "two" else False);
    c14_assert("backward edges stay distinct", if (0 as C14Digit) == C14Zero then ("one" as C14Digit) == C14One else False);
    putStrLn("=== Done ===");
};
