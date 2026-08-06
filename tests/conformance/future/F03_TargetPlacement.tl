/// Policy values, declaration placement, module defaults, and ordinary calls.

type TargetPolicy = F03Current + F03Prefer * preferred:String * fallback:TargetPolicy;

function f03_compute() : TargetPolicy = F03Prefer("ParallelCompute", F03Current);

function f03_multiply(left:Int, right:Int) : Int
    on f03_compute() = left * right;

function f03_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    f03_assert("ordinary placed call", f03_multiply(6, 7) == 42);
};
