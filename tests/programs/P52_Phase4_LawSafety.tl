/// Phase 4 laws: typed equality/implication, inherited laws, and the rule that
/// a declared but unproved law cannot change runtime semantics.

algebra P52Identity(a:Type) = {
    function p52_identity(item:a) : a;
    law identity(item:a) = p52_identity(item) === item
};

trait P52Stable(a:Type) extends P52Identity(a) = {
    function p52_stable(item:a) : Bool;
    law stableIdentity(item:a) =
        p52_stable(item) === True ==> p52_identity(item) === item
};

instance P52Identity(Int) = {
    function p52_identity(item:Int) = item
};

instance P52Stable(Bool) = {
    function p52_identity(item:Bool) = item;
    function p52_stable(item:Bool) = item
};

algebra P52Untrusted(a:Type) = {
    function p52_observe(item:a) : a;
    law deliberatelyFalse(item:a) = p52_observe(item) === p52_observe(p52_observe(item))
};

instance P52Untrusted(Int) = {
    function p52_observe(item:Int) = item + 1
};

function p52_use_identity[a:Type](item:a) : a
    requires P52Identity(a) = p52_identity(item);

function p52_use_stable[a:Type](item:a) : Bool
    requires P52Stable(a) = p52_stable(item);

function p52_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    putStrLn("=== Phase 4 Law Safety ===");
    p52_assert("typed equality law", p52_use_identity(42) == 42);
    p52_assert("inherited law and member", p52_identity(True) == True);
    p52_assert("implication law", p52_use_stable(False) == False);
    p52_assert("declared law is not trusted", p52_observe(5) == 6);
    p52_assert("false law does not rewrite twice", p52_observe(p52_observe(5)) == 7);
    putStrLn("=== Done ===");
};
