/// A default handler resumes into a computation that performs the same effect
/// again; deep semantics reinstall the handler around that continuation.

effect F23Step = {
    function f23_step(item:Int) : Int
};

handler F23Increment : F23Step = default {
    function f23_step(item:Int) = resume(item + 1)
};

function f23_twice() : Eff { step:F23Step } Int =
    let first = f23_step(20) in f23_step(first);

function f23_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console, step:F23Step } Unit = action {
    f23_assert("default deep handler", (handle f23_twice() with F23Increment) == 22);
    f23_assert("deployment default selection", f23_twice() == 22);
};
