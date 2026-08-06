/// Recursive effectful functions must keep using the selected target provider
/// after the first call frame. This covers both self and mutual recursion.

function c21_countdown(n:Int) : Eff { console:Console } Int =
    if n <= 0 then 0 else action {
        putStrLn("c21 self step");
        rest <- c21_countdown(n - 1);
        rest + 1
    };

function c21_left(n:Int) : Eff { console:Console } Int =
    if n <= 0 then 0 else action {
        putStrLn("c21 mutual left");
        rest <- c21_right(n - 1);
        rest + 1
    };

function c21_right(n:Int) : Eff { console:Console } Int =
    if n <= 0 then 0 else action {
        putStrLn("c21 mutual right");
        rest <- c21_left(n - 1);
        rest + 1
    };

function c21_shadowing_helper(i:Int) : Eff { console:Console } Int = action {
    putStrLn("c21 shadowing helper");
    i
};

function c21_preserve_caller_i(i:Int) : Eff { console:Console } Int = action {
    ignored <- c21_shadowing_helper(2);
    i
};

function c21_recursive_bool(n:Int) : Eff { console:Console } Bool =
    if n <= 0 then True else action {
        putStrLn("c21 bool step");
        c21_recursive_bool(n - 1)
    };

function c21_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    self_result <- c21_countdown(4);
    c21_assert("target provider survives self recursion", self_result == 4);
    mutual_result <- c21_left(5);
    c21_assert("target provider survives mutual recursion", mutual_result == 5);
    shadowing_result <- c21_preserve_caller_i(9);
    c21_assert("expanded provider call is alpha hygienic", shadowing_result == 9);
    bool_result <- c21_recursive_bool(3);
    c21_assert("effectful recursive Bool keeps its native ABI", bool_result);
};
