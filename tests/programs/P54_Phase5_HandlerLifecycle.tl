/// Phase 5: normal return transformation and deep finalization.

effect P54Step = {
    function p54_step(item:Int) : Int
};

handler P54Lifecycle : P54Step = {
    return(item) = item + 1;
    finally() = putStrLn("  PASS: normal handler finalized exactly once");
    function p54_step(item) = resume(item + 1)
};

effect P54Stop requires Resumption(Abort) = {
    function p54_stop(item:Int) : Int
};

handler P54AbortLifecycle : P54Stop = {
    finally() = putStrLn("  PASS: abortive handler finalized exactly once");
    function p54_stop(item) = item
};

function p54_normal() : Eff { step:P54Step } Int =
    p54_step(20) * 2;

function p54_aborted() : Eff { stop:P54Stop } Int =
    p54_stop(7) + 100;

function p54_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    p54_assert("return transformation precedes scope exit",
        (handle p54_normal() with P54Lifecycle) == 43);
    p54_assert("abort skips continuation and retains result",
        (handle p54_aborted() with P54AbortLifecycle) == 7);
};
