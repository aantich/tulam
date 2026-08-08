/// Independent immutable-array specialization coverage: values cross direct
/// literals, function parameters/results, nested arrays, and closure results.

type C30Box = C30Box * stored:Int;

function c30_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function c30_bytes() : Array(Byte) =
    [intToByte(0x10), intToByte(0x2A), intToByte(0x7F)];

function c30_boxes() : Array(C30Box) =
    [C30Box(7), C30Box(42)];

function c30_nested() : Array(Array(Int)) =
    [[1, 2], [40, 42]];

function c30_functions(offset:Int) : Array(Int -> Int) =
    [fn(item:Int) : Int = item + offset,
     fn(item:Int) : Int = item + offset + 1];

function c30_read_parameter(values:Array(Int), position:Int) : Int =
    index(values, position);

function c30_read_box(box:C30Box) : Int = box.stored;

function run_all() : Eff { console:Console } Unit = action {
    c30_assert("direct literal specialization", index([40, 42], 1) == 42);
    c30_assert("parameter specialization", c30_read_parameter([40, 42], 1) == 42);
    c30_assert("compact returned Array(Byte)", byteToInt(index(c30_bytes(), 1)) == 42);
    c30_assert("pointer returned Array(C30Box)",
        c30_read_box(index(c30_boxes(), 1)) == 42);
    c30_assert("nested Array(Array(Int))",
        index(index(c30_nested(), 1), 1) == 42);
    c30_assert("returned Array(closure)",
        let selected = index(c30_functions(1), 1) in selected(40) == 42);
    c30_assert("slice preserves compact storage",
        byteToInt(index(slice(c30_bytes(), 1, 3), 0)) == 42);
    c30_assert("update preserves returned pointer storage",
        c30_read_box(index(update(c30_boxes(), 0, C30Box(42)), 0)) == 42);
};
