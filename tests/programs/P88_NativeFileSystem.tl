/// Native provider acceptance for binary-safe files, UTF-8 helpers, checked
/// errors, and checked Console output.

function p88_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function p88_with_path(path:Path)
    : Eff { console:Console, file:FileIO } Unit = action {
    written <- tryWriteText(path, "Aλ😀\0");
    p88_assert("checked UTF-8 text write",
        match written | Right(_) -> True | Left(_) -> False);

    appended <- tryAppendText(path, "tail");
    p88_assert("checked UTF-8 text append",
        match appended | Right(_) -> True | Left(_) -> False);

    loaded <- tryReadText(path);
    p88_assert("checked UTF-8 text round trip",
        match loaded
        | Right(text) -> text == "Aλ😀\0tail"
        | Left(_) -> False);

    existence <- tryFileExists(path);
    p88_assert("checked file existence",
        match existence | Right(present) -> present | Left(_) -> False);

    bytes <- tryReadBytes(path);
    p88_assert("binary read preserves embedded NUL",
        match bytes
        | Right(content) -> byteToInt(index(content, 7)) == 0
        | Left(_) -> False);
};

function p88_missing(path:Path)
    : Eff { console:Console, file:FileIO } Unit = action {
    outcome <- tryReadBytes(path);
    p88_assert("missing file reports typed category",
        match outcome
        | Left(FileError(FileRead, _, FileNotFound, _, _)) -> True
        | _ -> False);
};

function p88_invalid_utf8(path:Path)
    : Eff { console:Console, file:FileIO } Unit = action {
    written <- tryWriteBytes(path, [intToByte(255), intToByte(128)]);
    p88_assert("arbitrary bytes can be written",
        match written | Right(_) -> True | Left(_) -> False);
    loaded <- tryReadText(path);
    p88_assert("text read reports UTF-8 failure",
        match loaded
        | Left(TextFileEncodingError(_, _)) -> True
        | _ -> False);
};

function run_all() : Eff { console:Console, file:FileIO } Unit = action {
    consoleResult <- tryPutStr("");
    p88_assert("checked native console write",
        match consoleResult | Right(_) -> True | Left(_) -> False);

    match pathFromString("/tmp/tulam-effects-λ.txt")
    | Right(path) -> p88_with_path(path)
    | Left(_) -> p88_assert("valid native file path", False);

    match pathFromString("/tmp/tulam-effects-missing-file")
    | Right(path) -> p88_missing(path)
    | Left(_) -> p88_assert("valid missing-file path", False);

    match pathFromString("/tmp/tulam-effects-invalid-utf8.bin")
    | Right(path) -> p88_invalid_utf8(path)
    | Left(_) -> p88_assert("valid binary-file path", False);
};
