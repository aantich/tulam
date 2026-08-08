/// Phase 7B: lexical deep handlers remain installed through self and mutual
/// recursion, including normal-return and abortive exits.

effect P61Step requires Resumption(Linear) = {
    function p61_step(item:Int) : Int
};

handler P61Increment : P61Step = {
    return(item) = item + 1;
    finally() = putStrLn("  recursive linear handler finalized");
    function p61_step(item) = resume(item + 1)
};

effect P61Stop requires Resumption(Abort) = {
    function p61_stop(item:Int) : Int
};

handler P61Abort : P61Stop = {
    return(item) = item + 1000;
    finally() = putStrLn("  recursive abort handler finalized");
    function p61_stop(item) = item
};

function p61_loop(n:Int, item:Int) : Eff { step:P61Step } Int =
    if n <= 0 then item else action {
        next <- p61_step(item);
        p61_loop(n - 1, next)
    };

function p61_left(n:Int, item:Int) : Eff { step:P61Step } Int =
    if n <= 0 then item else p61_right(n - 1, item);

function p61_right(n:Int, item:Int) : Eff { step:P61Step } Int =
    if n <= 0 then item else action {
        next <- p61_step(item);
        p61_left(n - 1, next)
    };

function p61_abort_deep(n:Int) : Eff { stop:P61Stop } Int =
    if n <= 0 then p61_stop(7) + 100
    else p61_abort_deep(n - 1) + 1;

function p61_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    linear <- handle p61_loop(4, 0) with P61Increment;
    p61_assert("recursive linear handler and one return transform", linear == 5);
    mutual <- handle p61_left(6, 0) with P61Increment;
    p61_assert("mutual recursion retains nearest handler", mutual == 4);
    aborted <- handle p61_abort_deep(5) with P61Abort;
    p61_assert("recursive abort skips every pending continuation", aborted == 7);
};
