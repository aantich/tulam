/// Multi-shot resumptions copy the continuation, while deep handlers remain
/// installed around each resumed branch.

effect F06Choice requires Resumption(Many) = {
    function f06_choose() : Int
};

handler F06Both : F06Choice = {
    function f06_choose() = resume(20) + resume(22)
};

handler F06First : F06Choice = default {
    function f06_choose() = resume(42)
};

function f06_continue() : Eff { choice:F06Choice } Int =
    f06_choose() + 1;

function f06_nested() : Eff { choice:F06Choice } Int = action {
    first <- f06_choose();
    second <- f06_choose();
    first + second
};

function f06_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    f06_assert("multi-shot result", (handle f06_choose() with F06Both) == 42);
    f06_assert("copied continuation", (handle f06_continue() with F06Both) == 44);
    f06_assert("deep resumed handler", (handle f06_nested() with F06First) == 84);
    f06_assert("default handler is selectable", (handle f06_choose() with F06First) == 42);
};
