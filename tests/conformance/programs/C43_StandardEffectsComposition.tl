/// Portable standard-effect composition. FileIO is interpreted in Tulam so
/// this tests the API independently of the native operating-system provider.

handler C43FixtureFile : FileIO = {
    function tryReadBytes(path) =
        resume(Right([intToByte(104), intToByte(105)]));
    function tryWriteBytes(path, content) = resume(Right(Unit));
    function tryAppendBytes(path, content) = resume(Right(Unit));
    function tryFileExists(path) = resume(Right(True));
    function readFile(path) = resume("hi");
    function writeFile(path, content) = resume(Unit);
    function appendFile(path, content) = resume(Unit);
    function fileExists(path) = resume(True)
};

handler C43BrokenConsole : Console = {
    function readLine() = resume("");
    function putStrLn(text) = resume(Unit);
    function putStr(text) = resume(Unit);
    function tryReadLine() = resume(Left(ConsoleError(
        ConsoleRead, ConsoleEndOfInput, 0, "closed")));
    function tryPutStrLn(text) = resume(Right(Unit));
    function tryPutStr(text) = resume(Right(Unit))
};

function c43_state() : Eff { state:State(String) } String = action {
    before <- get();
    modify(fn(item) = concat(item, "b"));
    after <- get();
    concat(before, after)
};

function run_all()
    : Eff { console:Console, mutableRef:MutableRef(String) } Unit = action {
    stateResult = handle c43_state() with RefState("a");
    if stateResult == "aab"
    then putStrLn("  PASS: State instantiates for String")
    else putStrLn("  FAIL: State instantiates for String");

    consoleResult = handle
        (handle readLineOrRaise() with C43BrokenConsole)
        with AsEither;
    if match consoleResult
       | Left(ConsoleError(ConsoleRead, ConsoleEndOfInput, _, "closed")) -> True
       | _ -> False
    then putStrLn("  PASS: checked Console composes with Raise")
    else putStrLn("  FAIL: checked Console composes with Raise");

    match pathFromString("virtual/λ.txt")
    | Left(_) -> putStrLn("  FAIL: portable Path accepted")
    | Right(path) -> action {
        textResult = handle tryReadText(path) with C43FixtureFile;
        if match textResult | Right(text) -> text == "hi" | Left(_) -> False
        then putStrLn("  PASS: portable FileIO handler decodes UTF-8")
        else putStrLn("  FAIL: portable FileIO handler decodes UTF-8");

        existsResult = handle tryFileExists(path) with C43FixtureFile;
        if match existsResult | Right(found) -> found | Left(_) -> False
        then putStrLn("  PASS: portable FileIO handler preserves Path")
        else putStrLn("  FAIL: portable FileIO handler preserves Path")
    }
};
