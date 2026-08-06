/// A target provider refines canonical declarations without changing their API.

module F04.TargetBlocksInterop;
import System.Console target dotnet;

algebra F04Native(a:Type) = {
    function f04_native(item:a) : a
};

effect F04Clock = {
    function f04_now() : Int
};

type F04Ticks = F04Ticks * count:Int;

function f04_write(text:String) : Unit = Unit;
function f04_clock() : Int = 42;

target dotnet {
    extern function f04_foreign_write(text:String) : Unit;
    function f04_write(text:String) = f04_foreign_write(text);
    function f04_clock() = intrinsic;
    handler F04DeviceClock : F04Clock = {
        function f04_now() = intrinsic
    };
    repr F04Ticks as Int where {
        function toRepr(ticks:F04Ticks) : Int = ticks.count;
        function fromRepr(count:Int) : F04Ticks = F04Ticks(count)
    };
    instance F04Native(Int) = intrinsic;
};

function f04_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    f04_assert("portable canonical body", f04_clock() == 42);
};
