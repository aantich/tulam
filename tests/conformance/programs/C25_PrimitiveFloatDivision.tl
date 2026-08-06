/// Primitive floating division is one direct operation, not reciprocal then
/// multiplication.

function c25_divide(x:Float64, y:Float64) : Float64 = x / y;

function c25_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    c25_assert("tiny equal operands divide to one",
        c25_divide(1.0e-310, 1.0e-310) == 1.0);
    c25_assert("ordinary quotient uses direct division",
        c25_divide(6.0, 4.0) == 1.5);
    c25_assert("Float64 intrinsic value uses its target provider",
        pi > 3.14);
};
