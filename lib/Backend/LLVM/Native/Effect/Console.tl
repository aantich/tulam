/// Native console refinement.
module Backend.LLVM.Native.Effect.Console;

import Effect.Console;

private function nativeConsoleError(
    operation:ConsoleOperation, status:Int, platformCode:Int, message:String)
    : ConsoleError =
    if status == 1 then ConsoleError(
        operation, ConsoleEndOfInput, platformCode, message)
    else if status == 2 then ConsoleError(
        operation, ConsoleInvalidUtf8, platformCode, message)
    else ConsoleError(
        operation, ConsoleIoFailure, platformCode, message);

target native {
    handler StdConsole : Console = {
        function putStrLn(text) = action {
            __print_string(text);
            __print_newline()
        };
        function putStr(text) = __print_string(text);
        function readLine() = __read_line();
        function tryReadLine() = action {
            line <- __console_try_read_line();
            status = __console_last_status();
            if status == 0 then Right(line)
            else Left(nativeConsoleError(ConsoleRead, status,
                __console_last_platform_code(), __console_last_message()))
        };
        function tryPutStrLn(text) =
            let status = __console_try_write_line(text) in
            if status == 0 then Right(Unit)
            else Left(nativeConsoleError(ConsoleWrite, status,
                __console_last_platform_code(), __console_last_message()));
        function tryPutStr(text) =
            let status = __console_try_write(text) in
            if status == 0 then Right(Unit)
            else Left(nativeConsoleError(ConsoleWrite, status,
                __console_last_platform_code(), __console_last_message()))
    };

    extern function __print_string(text:String) : Unit;
    extern function __print_newline() : Unit;
    extern function __read_line() : String;
    extern function __console_try_read_line() : String;
    extern function __console_try_write(text:String) : Int;
    extern function __console_try_write_line(text:String) : Int;
    extern function __console_last_status() : Int;
    extern function __console_last_platform_code() : Int;
    extern function __console_last_message() : String;
};
