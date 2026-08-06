/// Phase 4 representation properties over complete finite domains, concrete
/// parameterized types, restricted domains, and independent repr edges.

type P53Bit = P53Off + P53On deriving Eq;
type P53PackedBit = P53PackedBit * encoded:Int;
type P53Box(a:Type) = P53Box * item:a;
type P53PackedBox(a:Type) = P53PackedBox * item:a;

repr P53Bit as P53PackedBit default where {
    function toRepr(item:P53Bit) : P53PackedBit = match item
        | P53Off -> P53PackedBit(0)
        | P53On -> P53PackedBit(1);
    function fromRepr(encoded:P53PackedBit) : P53Bit = match encoded.encoded
        | 0 -> P53Off
        | _ -> P53On;
    invariant(encoded:P53PackedBit) = encoded.encoded >= 0
};

repr P53Bit as String where {
    function toRepr(item:P53Bit) : String = match item
        | P53Off -> "off"
        | P53On -> "on";
    function fromRepr(encoded:String) : P53Bit =
        if encoded == "off" then P53Off else P53On
};

repr P53Box(Int) as P53PackedBox(Int) where {
    function toRepr(box:P53Box(Int)) : P53PackedBox(Int) = match box
        | P53Box * item -> P53PackedBox(item);
    function fromRepr(packed:P53PackedBox(Int)) : P53Box(Int) = match packed
        | P53PackedBox * item -> P53Box(item)
};

function p53_round_bit(item:P53Bit) : P53Bit =
    (item as P53PackedBit) as P53Bit;

function p53_round_string(item:P53Bit) : P53Bit =
    (item as String) as P53Bit;

function p53_round_box(item:P53Box(Int)) : P53Box(Int) =
    (item as P53PackedBox(Int)) as P53Box(Int);

function p53_box_value(item:P53Box(Int)) : Int = match item
    | P53Box * content -> content;

function p53_packed_box_value(item:P53PackedBox(Int)) : Int = match item
    | P53PackedBox * content -> content;

function p53_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    putStrLn("=== Phase 4 Repr Properties ===");
    p53_assert("default round trip off", p53_round_bit(P53Off) == P53Off);
    p53_assert("default round trip on", p53_round_bit(P53On) == P53On);
    p53_assert("alternate round trip off", p53_round_string(P53Off) == P53Off);
    p53_assert("alternate round trip on", p53_round_string(P53On) == P53On);
    p53_assert("restricted valid lower bound", (P53PackedBit(0) as P53Bit) == P53Off);
    p53_assert("restricted valid upper case", (P53PackedBit(1) as P53Bit) == P53On);
    p53_assert("concrete parameterized forward", p53_packed_box_value(P53Box(42) as P53PackedBox(Int)) == 42);
    p53_assert("parameterized round trip", p53_box_value(p53_round_box(P53Box(17))) == 17);
    p53_assert("repr edges remain independent", if (P53On as String) == "on" then (P53On as P53PackedBit).encoded == 1 else False);
    putStrLn("=== Done ===");
};
