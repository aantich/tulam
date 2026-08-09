/// Phase 7B: expected-type vector literals and the uniform closure ABI across
/// scalar, pointer, aggregate, and function representations.

import SIMD;

type P60Box = P60Box * amount:Int;

function p60_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function p60_vec2_lane(values:Vec2(Float64)) : Float64 = extract(values, 1);
function p60_vec4_lane(values:Vec4(Float64)) : Float64 = extract(values, 2);

function p60_make_int(offset:Int) : Int -> Int =
    fn(item:Int) : Int = item + offset;

function p60_make_float(scale:Float64) : Float64 -> Float64 =
    fn(item:Float64) : Float64 = item * scale;

function p60_make_bool(expected:Int) : Int -> Bool =
    fn(item:Int) : Bool = item == expected;

function p60_make_char(expected:Char) : Char -> Bool =
    fn(item:Char) : Bool = item == expected;

function p60_make_string(prefix:String) : String -> String =
    fn(item:String) : String = concat(prefix, item);

function p60_make_box_reader(box:P60Box) : Unit -> Int =
    fn(_unit:Unit) : Int = box.amount;

function p60_apply_twice(f:Int -> Int, item:Int) : Int = f(f(item));

function run_all() : Eff { console:Console } Unit = action {
    p60_assert("Vec2 expected-type literal",
        p60_vec2_lane(<1.0, 2.0>) == 2.0);
    p60_assert("Vec4 expected-type literal",
        p60_vec4_lane(<1.0, 2.0, 3.0, 4.0>) == 3.0);
    p60_assert("captured Int",
        (let add5 = p60_make_int(5) in add5(37)) == 42);
    p60_assert("captured Float64",
        (let double = p60_make_float(2.0) in double(3.5)) == 7.0);
    p60_assert("captured Bool result",
        let is42 = p60_make_bool(42) in is42(42));
    p60_assert("captured Char",
        let isX = p60_make_char('x') in isX('x'));
    p60_assert("captured String",
        (let prefix = p60_make_string("tuple-") in prefix("lambda")) == "tuple-lambda");
    p60_assert("captured constructor",
        (let readBox = p60_make_box_reader(P60Box(42)) in readBox(Unit)) == 42);
    p60_assert("top-level function closure", p60_apply_twice(p60_make_int(1), 40) == 42);
};
