/// A target-specific foreign provider refines a canonical API while portable
/// callers continue to name only the canonical declaration.

module F25.TargetRefinementInterop;

algebra F25Measured(a:Type) = {
    function f25_measure(item:a) : Int
};

instance F25Measured(Int) = {
    function f25_measure(item:Int) = item
};

target native {
    extern function f25_foreign_measure(item:Int) : Int;
    instance F25Measured(Int) = {
        function f25_measure(item:Int) = f25_foreign_measure(item)
    }
};

function f25_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    f25_assert("canonical refinement API", f25_measure(42) == 42);
};
