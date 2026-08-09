/// Phase 7E: acyclic effectful helper graphs beneath lexical handlers are
/// specialized directly without changing deep-handler behavior.

effect P79Step requires Resumption(Linear) = {
    function p79_step(item:Int) : Int
};

handler P79Increment : P79Step = {
    function p79_step(item) = resume(item + 1)
};

function p79_leaf(item:Int) : Eff { step:P79Step } Int =
    p79_step(item);

function p79_middle(item:Int) : Eff { step:P79Step } Int = action {
    first <- p79_leaf(item);
    p79_leaf(first)
};

function p79_pipeline(item:Int) : Eff { step:P79Step } Int = action {
    next <- p79_middle(item);
    p79_leaf(next) * 2
};

function p79_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    p79_assert("single acyclic helper",
        (handle p79_leaf(10) with P79Increment) == 11);
    p79_assert("acyclic helper chain",
        (handle p79_middle(10) with P79Increment) == 12);
    p79_assert("non-tail continuation after helper chain",
        (handle p79_pipeline(10) with P79Increment) == 26);
};
