/// Phase 7E: static handler specialization preserves return, finally, and
/// abortive exit paths across acyclic helper boundaries.

effect P80Step requires Resumption(Linear) = {
    function p80_step(item:Int) : Int
};

handler P80Lifecycle : P80Step = {
    return(item) = item + 10;
    finally() = putStrLn("  static linear handler finalized");
    function p80_step(item) = resume(item + 2)
};

effect P80Stop requires Resumption(Abort) = {
    function p80_stop(item:Int) : Int
};

handler P80Abort : P80Stop = {
    finally() = putStrLn("  static abort handler finalized");
    function p80_stop(item) = item + 5
};

function p80_linear_leaf(item:Int) : Eff { step:P80Step } Int =
    p80_step(item);

function p80_linear_pipeline(item:Int) : Eff { step:P80Step } Int =
    p80_linear_leaf(item) * 3;

function p80_abort_leaf(item:Int) : Eff { stop:P80Stop } Int =
    p80_stop(item);

function p80_abort_pipeline(item:Int) : Eff { stop:P80Stop } Int =
    p80_abort_leaf(item) * 100;

function p80_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    linear <- handle p80_linear_pipeline(5) with P80Lifecycle;
    p80_assert("return transform follows resumed continuation", linear == 31);
    aborted <- handle p80_abort_pipeline(7) with P80Abort;
    p80_assert("abort skips the pending continuation", aborted == 12);
};
