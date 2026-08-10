/// Standard effect-library acceptance: typed Raise, State, Console, Path, and
/// observable finalization all compose through the ordinary surface language.

function p87_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function p87_raise() : Eff { raise:Raise(String) } Int = raise("expected");

function p87_state() : Eff { state:State(Int) } Int = action {
    before <- get();
    modify(fn(item) = item + 5);
    middle <- get();
    put(20);
    after <- get();
    before + middle + after
};

effect P87Exit requires Resumption(Abort) = {
    function p87_exit() : Int
};

handler P87Finalize : P87Exit = {
    finally() = putStrLn("  PASS: standard effect finalization");
    function p87_exit() = 7
};

function run_all()
    : Eff { console:Console, mutableRef:MutableRef(Int) } Unit = action {
    p87_assert("Raise converts to Either",
        match handle p87_raise() with AsEither
        | Left(problem) -> problem == "expected"
        | Right(_) -> False);
    p87_assert("parameterized State uses one scoped cell",
        (handle p87_state() with RefState(10)) == 45);
    p87_assert("checked silent console read",
        match handle tryReadLine() with SilentConsole
        | Right(line) -> line == ""
        | Left(_) -> False);
    p87_assert("checked silent console write",
        match handle tryPutStrLn("hidden") with SilentConsole
        | Right(_) -> True
        | Left(_) -> False);
    p87_assert("Path preserves exact Unicode text",
        match pathFromString("folder/λ file.txt")
        | Right(path) -> pathText(path) == "folder/λ file.txt"
        | Left(_) -> False);
    p87_assert("Path rejects embedded NUL",
        match pathFromString("bad\0path")
        | Left(PathError(_, PathContainsNul)) -> True
        | Right(_) -> False);
    p87_assert("abortive handler skips continuation",
        (handle (p87_exit() + 100) with P87Finalize) == 7);
};
