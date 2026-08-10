/// Functions, implicit binders, constraints, operators, lambdas, and control.

infixl 6 (+++);
function (+++)(left:Int, right:Int) : Int = left + right;

function c03_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function c03_id[a:Type](item:a) : a = item;

function c03_equal[a:Type](left:a, right:a) : Bool
    requires Eq(a) = left == right;

function c03_answer() : Int = 42;

function c03_apply(f:Int -> Int, item:Int) : Int = f(item);

function c03_double(item:Int) : Int = item * 2;

function c03_increment(item:Int) : Int = item + 1;

function c03_classify(item:Int) : String = match item
    | 0 -> "zero"
    | _ -> "nonzero";

function run_all() : Eff { console:Console } Unit = action {
    c03_assert("named function", c03_apply(fn(x:Int) : Int = x + 1, 4) == 5);
    c03_assert("implicit parameter", c03_id(12) == 12);
    c03_assert("requires evidence", c03_equal(8, 8));
    c03_assert("top-level declaration", c03_answer() == 42);
    c03_assert("operator fixity", 1 +++ 2 * 3 == 7);
    c03_assert("forward application pipeline",
        (10 |> c03_double |> c03_increment) == 21);
    c03_assert("single let", (let x = 3 in x + 2) == 5);
    c03_assert("block let", (let { x = 3; double(n:Int) : Int = n * 2; y = double(x) } in y) == 6);
    c03_assert("conditional", if True then True else False);
    c03_assert("pattern match", c03_classify(0) == "zero");
    c03_assert("expression annotation", (40 : Int) + 2 == 42);
};
