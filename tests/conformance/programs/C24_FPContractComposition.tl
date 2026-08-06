/// Floating-point contraction policy composes with higher-order functions and
/// flat telescope arguments.

function c24_apply(operation:(Float64 * Float64 * Float64) -> Float64,
                    values:Float64 * Float64 * Float64) : Float64 = operation(values);

function c24_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    let rounded = c24_apply(
        fn(values:Float64 * Float64 * Float64) : Float64 =
            values.0 * values.1 + values.2,
        {1.0000000000000002, 0.9999999999999998, 0.0 - 1.0})
    in c24_assert("higher-order multiply/add preserves its boundary", rounded == 0.0);
    c24_assert("flat telescope arguments remain n-ary",
        c24_apply(
            fn(values:Float64 * Float64 * Float64) : Float64 =
                values.0 + values.1 + values.2,
            {2.0, 3.0, 4.0}) == 9.0);
};
