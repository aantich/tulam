/// Native filesystem refinement.
module Backend.LLVM.Native.Effect.FileSystem;

import Effect.FileSystem;
import System.Path;

private function nativeFileErrorKind(kind:Int) : FileErrorKind =
    if kind == 1 then FileNotFound
    else if kind == 2 then FilePermissionDenied
    else if kind == 3 then FileAlreadyExists
    else if kind == 4 then FileIsDirectory
    else if kind == 5 then FileNotDirectory
    else if kind == 6 then FileInvalidPath
    else if kind == 7 then FileInterrupted
    else if kind == 8 then FileUnsupported
    else FileOtherFailure;

private function nativeFileError(operation:FileOperation, path:Path,
    kind:Int, platformCode:Int, message:String) : FileError =
    FileError(operation, path, nativeFileErrorKind(kind), platformCode, message);

target native {
    handler StdFileIO : FileIO = {
        function tryReadBytes(path) = action {
            bytes <- __file_try_read_bytes(path);
            if __file_last_status() == 0 then Right(bytes)
            else Left(nativeFileError(FileRead, path,
                __file_last_error_kind(), __file_last_platform_code(),
                __file_last_message()))
        };
        function tryWriteBytes(path, content) =
            if __file_try_write_bytes(path, content) == 0 then Right(Unit)
            else Left(nativeFileError(FileWrite, path,
                __file_last_error_kind(), __file_last_platform_code(),
                __file_last_message()));
        function tryAppendBytes(path, content) =
            if __file_try_append_bytes(path, content) == 0 then Right(Unit)
            else Left(nativeFileError(FileAppend, path,
                __file_last_error_kind(), __file_last_platform_code(),
                __file_last_message()));
        function tryFileExists(path) =
            let status = __file_try_exists(path) in
            if status == 1 then Right(True)
            else if status == 0 then Right(False)
            else Left(nativeFileError(FileExists, path,
                __file_last_error_kind(), __file_last_platform_code(),
                __file_last_message()));
        function readFile(path) = __file_read(path);
        function writeFile(path, content) = __file_write(path, content);
        function appendFile(path, content) = __file_append(path, content);
        function fileExists(path) = __file_exists(path)
    };

    extern function __file_read(path:String) : String;
    extern function __file_write(path:String, content:String) : Unit;
    extern function __file_append(path:String, content:String) : Unit;
    extern function __file_exists(path:String) : Bool;
    extern function __file_try_read_bytes(path:Path) : Array(Byte);
    extern function __file_try_write_bytes(path:Path, content:Array(Byte)) : Int;
    extern function __file_try_append_bytes(path:Path, content:Array(Byte)) : Int;
    extern function __file_try_exists(path:Path) : Int;
    extern function __file_last_status() : Int;
    extern function __file_last_error_kind() : Int;
    extern function __file_last_platform_code() : Int;
    extern function __file_last_message() : String;
};
