effect F16Step = {
    function f16_step(item:Int) : Int
};

handler F16AddOne : F16Step = {
    function f16_step(item) = resume(item + 1)
};

function f16_twice(f:a -> Eff { | e } a, item:a) : Eff { | e } a =
    f(f(item));

function f16_apply(f:a -> Eff { | e } a, item:a) : Eff { | e } a =
    f(item);

function f16_increment(item:Int) : Eff { step:F16Step } Int =
    f16_step(item);

function f16_pure_increment(item:Int) : Int = item + 1;

function f16_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    f16_assert("open row propagates callback effects",
        (handle f16_twice(f16_increment, 40) with F16AddOne) == 42);
    f16_assert("open row instantiates to empty",
        f16_twice(f16_pure_increment, 40) == 42);
    f16_assert("higher-order application preserves row",
        (handle f16_apply(f16_increment, 41) with F16AddOne) == 42);
};
