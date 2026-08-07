/// Native provider acceptance: declarative primitive mappings must compose
/// through recursion, algebra dispatch, lists, branches, and higher-order calls.

function p59_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function p59_factorial(n:Int) : Int =
    if n <= 1 then 1 else n * p59_factorial(n - 1);

function p59_apply_twice(f:Int -> Int, input:Int) : Int = f(f(input));

function p59_increment(input:Int) : Int = input + 1;

function p59_sum(items:List(Int)) : Int = match items
    | Nil -> 0
    | Cons(head, tail) -> head + p59_sum(tail);

function p59_classify(input:Int) : String =
    if input < 0 then "negative"
    else if input == 0 then "zero"
    else "positive";

function run_all() : Eff { console:Console } Unit = action {
    putStrLn("=== Declarative Native Provider Composition ===");
    p59_assert("recursive arithmetic", p59_factorial(6) == 720);
    p59_assert("higher-order primitive call", p59_apply_twice(p59_increment, 40) == 42);
    p59_assert("recursive list algebra", p59_sum(Cons(10, Cons(20, Cons(12, Nil)))) == 42);
    p59_assert("comparison-driven branch", p59_classify(42) == "positive");
    p59_assert("composed float operations", (6.0 * 7.0) / 2.0 == 21.0);
    p59_assert("composed runtime strings", concat(p59_classify(1), " value") == "positive value");
    putStrLn("=== Done ===");
};
