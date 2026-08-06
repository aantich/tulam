/// A lexical handler overrides deployment evidence only for its scope. The
/// default remains visible outside and never disappears from source types.

effect F32Read = {
    function f32_read() : Int
};

handler F32Default : F32Read = default {
    function f32_read() = resume(1)
};

handler F32Explicit : F32Read = {
    function f32_read() = resume(2)
};

function f32_scoped() : Eff { read:F32Read } Int = action {
    first <- f32_read();
    inner <- handle f32_read() with F32Explicit;
    last <- f32_read();
    first + inner + last
};

function f32_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console, read:F32Read } Unit = action {
    f32_assert("lexical handler overrides default",
        (handle (f32_read() + 40) with F32Explicit) == 42);
    f32_assert("outer handler restored after lexical scope",
        (handle f32_scoped() with F32Default) == 4);
    f32_assert("deployment default remains available", f32_read() + 40 == 41);
};
