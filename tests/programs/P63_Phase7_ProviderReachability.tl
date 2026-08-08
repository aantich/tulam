/// Phase 7B: target planning sees only the optimized reachable provider
/// surface. The unsupported intrinsic is valid but deliberately unreachable.

function p63_unreachable_native_intrinsic(item:Int) : Int = intrinsic;

function p63_apply_int(f:Int -> Int, item:Int) : Int = f(item);
function p63_apply_float(f:Float64 -> Float64, item:Float64) : Float64 = f(item);
function p63_apply_string(f:String -> String, item:String) : String = f(item);

function p63_add(offset:Int) : Int -> Int = fn(item:Int) : Int = item + offset;
function p63_scale(scale:Float64) : Float64 -> Float64 =
    fn(item:Float64) : Float64 = item * scale;
function p63_prefix(prefix:String) : String -> String =
    fn(item:String) : String = concat(prefix, item);

function p63_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    p63_assert("unused provider obligation is pruned", 40 + 2 == 42);
    p63_assert("reachable Int provider through closure", p63_apply_int(p63_add(2), 40) == 42);
    p63_assert("reachable Float64 provider through closure",
        p63_apply_float(p63_scale(2.0), 3.5) == 7.0);
    p63_assert("reachable pointer provider through closure",
        p63_apply_string(p63_prefix("stage-"), "r") == "stage-r");
};
