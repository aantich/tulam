/// Portable filesystem effect with checked byte and UTF-8 text APIs.
module Effect.FileSystem;
import Core;
import Byte;
import Utf8;
import Effect.Raise;
import System.Path;

type FileOperation = FileRead + FileWrite + FileAppend + FileExists;
type FileErrorKind =
      FileNotFound
    + FilePermissionDenied
    + FileAlreadyExists
    + FileIsDirectory
    + FileNotDirectory
    + FileInvalidPath
    + FileInterrupted
    + FileUnsupported
    + FileOtherFailure;
type FileError = FileError
    * operation:FileOperation
    * path:Path
    * kind:FileErrorKind
    * platformCode:Int
    * message:String;

type TextFileError =
      TextFileSystemError * error:FileError
    + TextFileEncodingError * path:Path * error:Utf8Error;

effect FileIO = {
    function tryReadBytes(path:Path) : Either(FileError, Array(Byte));
    function tryWriteBytes(path:Path, content:Array(Byte)) : Either(FileError, Unit);
    function tryAppendBytes(path:Path, content:Array(Byte)) : Either(FileError, Unit);
    function tryFileExists(path:Path) : Either(FileError, Bool);

    /// Compatibility text operations. New code should construct Path values
    /// and use the checked byte/text helpers below.
    function readFile(path:String) : String;
    function writeFile(path:String, content:String) : Unit;
    function appendFile(path:String, content:String) : Unit;
    function fileExists(path:String) : Bool
};

handler StdFileIO : FileIO = default {
    function tryReadBytes(path) = intrinsic;
    function tryWriteBytes(path, content) = intrinsic;
    function tryAppendBytes(path, content) = intrinsic;
    function tryFileExists(path) = intrinsic;
    function readFile(path) = intrinsic;
    function writeFile(path, content) = intrinsic;
    function appendFile(path, content) = intrinsic;
    function fileExists(path) = intrinsic
};

function readBytesOrRaise(path:Path)
    : Eff { file:FileIO, raise:Raise(FileError) } Array(Byte) = action {
    outcome <- tryReadBytes(path);
    match outcome
    | Right(bytes) -> bytes
    | Left(problem) -> raise(problem)
};

function writeBytesOrRaise(path:Path, content:Array(Byte))
    : Eff { file:FileIO, raise:Raise(FileError) } Unit = action {
    outcome <- tryWriteBytes(path, content);
    match outcome
    | Right(done) -> done
    | Left(problem) -> raise(problem)
};

function appendBytesOrRaise(path:Path, content:Array(Byte))
    : Eff { file:FileIO, raise:Raise(FileError) } Unit = action {
    outcome <- tryAppendBytes(path, content);
    match outcome
    | Right(done) -> done
    | Left(problem) -> raise(problem)
};

function fileExistsOrRaise(path:Path)
    : Eff { file:FileIO, raise:Raise(FileError) } Bool = action {
    outcome <- tryFileExists(path);
    match outcome
    | Right(found) -> found
    | Left(problem) -> raise(problem)
};

/// Decode a checked byte read as canonical UTF-8 without hiding either kind
/// of failure.
function tryReadText(path:Path)
    : Eff { file:FileIO } Either(TextFileError, String) = action {
    outcome <- tryReadBytes(path);
    match outcome
    | Left(problem) -> Left(TextFileSystemError(problem))
    | Right(bytes) -> match utf8FromBytes(bytes)
        | Left(problem) -> Left(TextFileEncodingError(path, problem))
        | Right(text) -> Right(decodeUtf8(text))
};

function readTextOrRaise(path:Path)
    : Eff { file:FileIO, raise:Raise(TextFileError) } String = action {
    outcome <- tryReadText(path);
    match outcome
    | Right(text) -> text
    | Left(problem) -> raise(problem)
};

function tryWriteText(path:Path, content:String)
    : Eff { file:FileIO } Either(FileError, Unit) =
    tryWriteBytes(path, utf8Bytes(encodeUtf8(content)));

function tryAppendText(path:Path, content:String)
    : Eff { file:FileIO } Either(FileError, Unit) =
    tryAppendBytes(path, utf8Bytes(encodeUtf8(content)));

function writeTextOrRaise(path:Path, content:String)
    : Eff { file:FileIO, raise:Raise(FileError) } Unit = action {
    outcome <- tryWriteText(path, content);
    match outcome
    | Right(done) -> done
    | Left(problem) -> raise(problem)
};

function appendTextOrRaise(path:Path, content:String)
    : Eff { file:FileIO, raise:Raise(FileError) } Unit = action {
    outcome <- tryAppendText(path, content);
    match outcome
    | Right(done) -> done
    | Left(problem) -> raise(problem)
};
