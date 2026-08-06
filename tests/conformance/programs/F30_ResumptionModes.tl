/// Abort, Linear, Affine, and Many are ordinary resumption evidence. Their
/// observable continuation behavior is distinct.

effect F30Abort requires Resumption(Abort) = {
    function f30_abort(item:Int) : Int
};

handler F30AbortNow : F30Abort = {
    function f30_abort(item) = item
};

effect F30Linear requires Resumption(Linear) = {
    function f30_linear(item:Int) : Int
};

handler F30ResumeOnce : F30Linear = {
    function f30_linear(item) = resume(item + 1)
};

effect F30Affine = {
    function f30_affine(continue:Bool, item:Int) : Int
};

handler F30ResumeMaybe : F30Affine = {
    function f30_affine(continue, item) =
        if continue then resume(item) else item
};

effect F30Many requires Resumption(Many) = {
    function f30_many() : Int
};

handler F30ResumeTwice : F30Many = {
    function f30_many() = resume(20) + resume(22)
};

function f30_after_abort() : Eff { abort:F30Abort } Int =
    f30_abort(7) + 100;

function f30_after_linear() : Eff { linear:F30Linear } Int =
    f30_linear(20) * 2;

function f30_after_affine(continue:Bool)
    : Eff { affine:F30Affine } Int =
    f30_affine(continue, 41) + 1;

function f30_after_many() : Eff { many:F30Many } Int =
    f30_many() + 1;

function f30_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    f30_assert("abort skips continuation",
        (handle f30_after_abort() with F30AbortNow) == 7);
    f30_assert("linear resumes exactly once",
        (handle f30_after_linear() with F30ResumeOnce) == 42);
    f30_assert("affine may resume once",
        (handle f30_after_affine(True) with F30ResumeMaybe) == 42);
    f30_assert("affine may abort",
        (handle f30_after_affine(False) with F30ResumeMaybe) == 41);
    f30_assert("many copies continuation",
        (handle f30_after_many() with F30ResumeTwice) == 44);
};
