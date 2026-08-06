/// Direct primitive division composes with higher-order code while explicit
/// reciprocal multiplication remains an ordinary algebraic expression.

function c26_apply(operation:(Float64 * Float64) -> Float64,
                    values:Float64 * Float64) : Float64 = operation(values);

function c26_divide32(x:Float32, y:Float32) : Float32 = x / y;

function c26_float32(x:Float64) : Float32 = (convert(x) : Float32);

function c26_pi32() : Float32 = pi;

function c26_direct() : Float64 = c26_apply(
    fn(values:Float64 * Float64) : Float64 = values.0 / values.1,
    {1.0e-310, 1.0e-310});

function c26_algebraic() : Float64 = 1.0e-310 * recip(1.0e-310);

function c26_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    c26_assert("higher-order division keeps direct semantics", c26_direct() == 1.0);
    c26_assert("direct division differs from explicit reciprocal multiplication",
        c26_direct() != c26_algebraic());
    c26_assert("Float32 also overrides the generic Field default",
        c26_divide32(c26_float32(1.0e-40), c26_float32(1.0e-40)) == c26_float32(1.0));
    c26_assert("Float32 intrinsic value composes with expected typing",
        c26_pi32() > c26_float32(3.14));
};
