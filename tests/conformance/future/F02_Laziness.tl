/// Explicit memoized call-by-need, lazy expressions, fields, and binders.

primitive Lazy(a:Type);
function delay(body:Unit -> a) : Lazy(a) = intrinsic;
function force(lazyItem:Lazy(a)) : a = intrinsic;

function f02_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    f02_assert("lazy expression", force(~(40 + 2)) == 42);
    f02_assert("explicit delay", force(delay(fn() = 21 * 2)) == 42);
};
