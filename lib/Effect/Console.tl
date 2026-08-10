/// Portable console effect and deterministic test handlers.
module Effect.Console;
import Core;
import Effect.Raise;

type ConsoleOperation = ConsoleRead + ConsoleWrite;
type ConsoleErrorKind =
      ConsoleEndOfInput
    + ConsoleInvalidUtf8
    + ConsoleIoFailure;
type ConsoleError = ConsoleError
    * operation:ConsoleOperation
    * kind:ConsoleErrorKind
    * platformCode:Int
    * message:String;

effect Console = {
    /// Compatibility operations. Checked code should prefer the try-prefixed
    /// operations or the Raise helpers below.
    function readLine() : String;
    function putStrLn(text:String) : Unit;
    function putStr(text:String) : Unit;

    function tryReadLine() : Either(ConsoleError, String);
    function tryPutStrLn(text:String) : Either(ConsoleError, Unit);
    function tryPutStr(text:String) : Either(ConsoleError, Unit)
};

/// Deployment handlers refine these intrinsic declarations for their target.
handler StdConsole : Console = default {
    function readLine() = intrinsic;
    function putStrLn(text) = intrinsic;
    function putStr(text) = intrinsic;
    function tryReadLine() = intrinsic;
    function tryPutStrLn(text) = intrinsic;
    function tryPutStr(text) = intrinsic
};

handler SilentConsole : Console = {
    function readLine() = resume("");
    function putStrLn(text) = resume(Unit);
    function putStr(text) = resume(Unit);
    function tryReadLine() = resume(Right(""));
    function tryPutStrLn(text) = resume(Right(Unit));
    function tryPutStr(text) = resume(Right(Unit))
};

/// Read one line or raise its typed console failure.
function readLineOrRaise()
    : Eff { console:Console, raise:Raise(ConsoleError) } String = action {
    outcome <- tryReadLine();
    match outcome
    | Right(line) -> line
    | Left(problem) -> raise(problem)
};

function putStrLnOrRaise(text:String)
    : Eff { console:Console, raise:Raise(ConsoleError) } Unit = action {
    outcome <- tryPutStrLn(text);
    match outcome
    | Right(done) -> done
    | Left(problem) -> raise(problem)
};

function putStrOrRaise(text:String)
    : Eff { console:Console, raise:Raise(ConsoleError) } Unit = action {
    outcome <- tryPutStr(text);
    match outcome
    | Right(done) -> done
    | Left(problem) -> raise(problem)
};
