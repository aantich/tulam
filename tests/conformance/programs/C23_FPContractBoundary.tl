/// Default floating-point policy preserves the source multiply/add boundary.

function c23_mul_add(a:Float64, b:Float64, c:Float64) : Float64 = a * b + c;

function c23_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    c23_assert("default policy rounds multiply before add",
        c23_mul_add(1.0000000000000002, 0.9999999999999998, 0.0 - 1.0) == 0.0);
    c23_assert("ordinary multiply/add remains unchanged",
        c23_mul_add(2.0, 3.0, 4.0) == 10.0);
};
