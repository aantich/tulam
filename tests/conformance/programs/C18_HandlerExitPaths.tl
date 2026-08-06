/// Finalization covers normal completion, return transformation, resumption,
/// and abortive scope exit without duplicating cleanup.

effect C18Read = {
    function c18_read() : Int
};

handler C18Normal : C18Read = {
    return(item) = item + 1;
    finally() = putStrLn("  PASS: normal transformed scope finalized once");
    function c18_read() = resume(40)
};

effect C18Raise requires Resumption(Abort) = {
    function c18_raise(error:Int) : Int
};

handler C18Recover : C18Raise = {
    finally() = putStrLn("  PASS: abortive scope finalized once");
    function c18_raise(error) = error
};

function c18_normal() : Eff { read:C18Read } Int = c18_read() + 1;
function c18_abort() : Eff { raise:C18Raise } Int = c18_raise(7) + 100;

function c18_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    c18_assert("normal return runs before finalization",
        (handle c18_normal() with C18Normal) == 42);
    c18_assert("abortive operation skips continuation",
        (handle c18_abort() with C18Recover) == 7);
};
