/// Parameter, capture, and generated-helper names have distinct native identities.
function c47_sum(left':Int, left_:Int) : Int = left' * 10 + left_;
function c47_make(seed':Int, seed_:Int) : Int -> Int =
    fn(extra:Int) : Int = seed' * 100 + seed_ * 10 + extra;
function c47_make_lambda_0(n:Int) : Int = match | 0 -> 700 | _ -> 701;
function c47_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition then putStrLn(concat("  PASS: ", name)) else putStrLn(concat("  FAIL: ", name));
};
function run_all() : Eff { console:Console } Unit = action {
    c47_assert("distinct parameter lookup", c47_sum(2, 3) == 23);
    c47_assert("distinct closure captures", (let made = c47_make(2, 3) in made(4)) == 234);
    c47_assert("generated helper namespace", c47_make_lambda_0(0) + (let made = c47_make(1, 2) in made(3)) == 823);
};
