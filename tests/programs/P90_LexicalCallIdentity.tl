/// Existing lexical scope must survive shared optimization.
function p90_global(x:Int) : Int = 111;
function p90_other(x:Int) : Int = 222;
function p90_apply(p90_global:Int -> Int, n:Int) : Int = match
| p90_global, 0 -> p90_global(0)
| p90_global, _ -> p90_global(n);
function p90_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition then putStrLn(concat("  PASS: ", name)) else putStrLn(concat("  FAIL: ", name));
};
function run_all() : Eff { console:Console } Unit = action {
    p90_assert("global call", p90_global(0) == 111);
    p90_assert("shadowed root parameter", p90_apply(p90_other, 0) == 222);
    p90_assert("local function binding", (let p90_global = p90_other in p90_global(1)) == 222);
};
