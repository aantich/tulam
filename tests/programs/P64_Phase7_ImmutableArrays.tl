/// Phase 7B: immutable Array operations preserve the provider-selected element
/// representation across scalar, compact, pointer, and closure values.

type P64Cell = P64Empty + P64Value * stored:Int;

function p64_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function p64_float32(x:Float64) : Float32 = (convert(x) : Float32);

function p64_cell_value(cell:P64Cell) : Int = match
    | P64Empty -> 0
    | P64Value(stored) -> stored;

function p64_add(offset:Int) : Int -> Int =
    fn(item:Int) : Int = item + offset;

function p64_apply_at(functions:Array(Int -> Int), position:Int, item:Int) : Int =
    let selected = index(functions, position) in selected(item);

function p64_bulk_values() : Array(Int) =
    generate(4, fn(position:Int) : Int = position * 3);

function p64_bulk_roundtrip(values:Array(Int)) : Array(Int) =
    fromArray(toArray(values));

function run_all() : Eff { console:Console } Unit = action {
    p64_assert("Array(Int) size", size([10, 20, 30, 40]) == 4);
    p64_assert("Array(Int) index", index([10, 20, 30, 40], 2) == 30);
    p64_assert("Array(Int) safe index", isNothing(indexMaybe([10, 20, 30], 7)));
    p64_assert("Array(Int) slice", index(slice([10, 20, 30, 40], 1, 3), 1) == 30);
    p64_assert("Array(Int) functional update", index(update([10, 20, 30], 1, 42), 1) == 42);
    p64_assert("Array(Float32) compact index",
        index([p64_float32(1.25), p64_float32(2.5)], 1) == p64_float32(2.5));
    p64_assert("Array(pointer aggregate) index",
        p64_cell_value(index([P64Empty, P64Value(42)], 1)) == 42);
    p64_assert("Array(pointer aggregate) update",
        p64_cell_value(index(update([P64Empty, P64Empty], 0, P64Value(42)), 0)) == 42);
    p64_assert("Array(closure) indexed invocation",
        p64_apply_at([p64_add(1), p64_add(2)], 1, 40) == 42);
    p64_assert("Bulk(Array) generate", index(p64_bulk_values(), 3) == 9);
    p64_assert("Bulk(Array) identity roundtrip",
        index(p64_bulk_roundtrip([40, 42]), 1) == 42);
};
