value p57_base = 40;
value p57_answer : Int = p57_base + 2;
value p57_increment : Int -> Int = fn(item:Int) : Int = item + 1;
value p57_point = {x = p57_answer, y = p57_increment(p57_answer)};

function p57_apply(f:Int -> Int, item:Int) : Int = f(item);

function p57_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    p57_assert("inferred top-level value", p57_base == 40);
    p57_assert("value dependency", p57_answer == 42);
    p57_assert("first-class function value", p57_increment(41) == 42);
    p57_assert("higher-order value use", p57_apply(p57_increment, 41) == 42);
    p57_assert("n-tuple first field", p57_point.x == 42);
    p57_assert("n-tuple dependent initializer", p57_point.y == 43);
};
