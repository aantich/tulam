/// Lexical forms, comments, identifiers, and every literal family.
/* The block comment deliberately contains punctuation: + * -> { }. */

import SIMD;

function c01_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function c01_array_value(_values:Array(Int)) : Int = 20;

function c01_vector_lane(values:Vec4(Float64)) : Float64 = extract(values, 2);

function c01_record_age(person:{name:String, age:Int}) : Int = person.age;

function run_all() : Eff { console:Console } Unit = action {
    c01_assert("integer literal", 42 == 42);
    c01_assert("floating literal", 3.25 + 0.75 == 4.0);
    c01_assert("character literal", 'x' == 'x');
    c01_assert("escaped string literal", "line\n" == "line\n");
    c01_assert("list literal", c01_array_value([10, 20, 30]) == 20);
    c01_assert("tuple literal", (let tupleItem = {7, True, "seven"} in 7) == 7);
    c01_assert("named record literal", {name = "Ada", age = 36}.age == 36);
    c01_assert("structural record", c01_record_age({name = "Ada", age = 36}) == 36);
    c01_assert("vector literal", c01_vector_lane(<1.0, 2.0, 3.0, 4.0>) == 3.0);
};
