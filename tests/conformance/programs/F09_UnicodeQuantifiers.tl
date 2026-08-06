/// ASCII and Unicode quantifiers are equivalent surface spellings.

function f09_ascii(identity:forall a. a -> a, input:Int) : Int = identity(input);
function f09_unicode(identity:∀ a. a -> a, input:Int) : Int = identity(input);

type F09Ascii = exists (a:Type). { item:a };
type F09Unicode = ∃ (a:Type). { item:a };

function f09_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    f09_assert("universal quantifier", f09_ascii(fn(x) = x, 42) == 42);
    f09_assert("Unicode universal", f09_unicode(fn(x) = x, 42) == 42);
};
