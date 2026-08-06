/// Phase 4 source acceptance: multiple coherent repr edges, one default,
/// restricted-domain invariant checking, and round-trip properties.

type P49Digit = P49Zero + P49One + P49Two deriving Eq;

repr P49Digit as Int default where {
    function toRepr(item:P49Digit) : Int = match item
        | P49Zero -> 0
        | P49One -> 1
        | P49Two -> 2;
    function fromRepr(encoded:Int) : P49Digit = match encoded
        | 0 -> P49Zero
        | 1 -> P49One
        | _ -> P49Two;
    invariant(encoded:Int) = encoded >= 0
};

repr P49Digit as String where {
    function toRepr(item:P49Digit) : String = match item
        | P49Zero -> "zero"
        | P49One -> "one"
        | P49Two -> "two";
    function fromRepr(encoded:String) : P49Digit =
        if encoded == "zero" then P49Zero
        else if encoded == "one" then P49One
        else P49Two
};

function p49_int_round_trip(item:P49Digit) : P49Digit =
    (item as Int) as P49Digit;

function p49_string_round_trip(item:P49Digit) : P49Digit =
    (item as String) as P49Digit;

function p49_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    putStrLn("=== Phase 4 Repr Coherence ===");
    p49_assert("default edge forward", (P49Two as Int) == 2);
    p49_assert("default edge backward", (1 as P49Digit) == P49One);
    p49_assert("default edge round trip", p49_int_round_trip(P49Zero) == P49Zero);
    p49_assert("alternate edge forward", (P49One as String) == "one");
    p49_assert("alternate edge backward", ("two" as P49Digit) == P49Two);
    p49_assert("alternate edge round trip", p49_string_round_trip(P49One) == P49One);
    p49_assert("forward edges stay distinct", if (P49Two as Int) == 2 then (P49Two as String) == "two" else False);
    p49_assert("backward edges stay distinct", if (0 as P49Digit) == P49Zero then ("one" as P49Digit) == P49One else False);
    putStrLn("=== Done ===");
};
