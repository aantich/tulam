/// Inlining must preserve the callee's free globals and the caller's locals.
function c46_global(n:Int) : Int = n + 10;
function c46_other(n:Int) : Int = n * 2;
function c46_helper(n:Int) : Int = c46_global(n);
function c46_shadow(c46_global:Int -> Int, n:Int) : Int = match
| c46_global, 0 -> c46_helper(0) + c46_global(0)
| c46_global, _ -> c46_helper(n) + c46_global(n);
function c46_nested(c46_global:Int -> Int) : Int -> Int =
    fn(n:Int) : Int = c46_helper(n) + c46_global(n);
function c46_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition then putStrLn(concat("  PASS: ", name)) else putStrLn(concat("  FAIL: ", name));
};
function run_all() : Eff { console:Console } Unit = action {
    c46_assert("callee global is not captured", c46_shadow(c46_other, 3) == 19);
    c46_assert("closure keeps lexical callee", (let nested = c46_nested(c46_other) in nested(4)) == 22);
    c46_assert("outer global remains visible", c46_helper(5) == 15);
};
