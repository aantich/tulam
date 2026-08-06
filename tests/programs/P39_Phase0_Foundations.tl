/// Phase 0 source acceptance: frozen language and backend foundations.

function p39_bool_eq(a:Bool, b:Bool) : Bool = match
    | True, True -> True
    | False, False -> True
    | _, _ -> False;

function p39_assert_int(name:String, actual:Int, expected:Int) : Eff { console:Console } Unit = action {
    if actual == expected
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function p39_assert_bool(name:String, actual:Bool, expected:Bool) : Eff { console:Console } Unit = action {
    if p39_bool_eq(actual, expected)
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function p39_assert_str(name:String, actual:String, expected:String) : Eff { console:Console } Unit = action {
    if actual == expected
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

type P39Shape = P39Point * x:Int * y:Int + P39Circle * radius:Int;

function p39_shape_value(shape:P39Shape) : Int = match
    | P39Point(x, y) -> x + y
    | P39Circle(radius) -> radius * radius;

function p39_factorial(n:Int) : Int =
    if n <= 1 then 1 else n * p39_factorial(n - 1);

function p39_list_sum(xs:List(Int)) : Int = match
    | Nil -> 0
    | Cons(x, rest) -> x + p39_list_sum(rest);

function p39_apply_twice(f:Int -> Int, x:Int) : Int = f(f(x));

function p39_make_adder(amount:Int) : Int -> Int = fn(x) = x + amount;

function p39_nat_depth(n:Nat) : Int = match
    | Z -> 0
    | Succ(previous) -> 1 + p39_nat_depth(previous);

function p39_has_value(item:Maybe(Int)) : Bool = match
    | Nothing -> False
    | Just(_) -> True;

function p39_test_precedence() : Int = 2 + 3 * 4;
function p39_test_conditional() : Int = if 4 > 3 then 7 else 9;
function p39_test_let() : Int = let { x = 5; y = x * 3 } in y;
function p39_test_sum() : Int = p39_shape_value(P39Circle(6));
function p39_test_product() : Int = p39_shape_value(P39Point(8, 9));
function p39_test_list() : Int = p39_list_sum(Cons(2, Cons(3, Cons(5, Nil))));
function p39_test_higher_order() : Int = p39_apply_twice(fn(x) = x + 4, 1);
function p39_test_closure() : Int = let add11 : Int -> Int = p39_make_adder(11) in add11(7);
function p39_test_nat() : Int = p39_nat_depth(Succ(Succ(Succ(Z))));
function p39_test_maybe() : Bool = p39_has_value(Just(42));
function p39_test_string() : String = concat("tu", "lam");

function run_all() : Eff { console:Console } Unit = action {
    putStrLn("=== Phase 0 Foundations ===");
    p39_assert_int("operator precedence", p39_test_precedence(), 14);
    p39_assert_int("conditional", p39_test_conditional(), 7);
    p39_assert_int("sequential let", p39_test_let(), 15);
    p39_assert_int("sum constructor match", p39_test_sum(), 36);
    p39_assert_int("product fields", p39_test_product(), 17);
    p39_assert_int("recursion", p39_factorial(6), 720);
    p39_assert_int("recursive list", p39_test_list(), 10);
    p39_assert_int("higher-order call", p39_test_higher_order(), 9);
    p39_assert_int("capturing closure", p39_test_closure(), 18);
    p39_assert_int("recursive ADT", p39_test_nat(), 3);
    p39_assert_bool("polymorphic constructor", p39_test_maybe(), True);
    p39_assert_str("string intrinsic", p39_test_string(), "tulam");
    putStrLn("=== Done ===");
};
