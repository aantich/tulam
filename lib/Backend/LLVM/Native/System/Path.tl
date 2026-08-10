/// Native Path representation refinement.
module Backend.LLVM.Native.System.Path;

import System.Path;

target native {
    extern function pathAssumeValid(item:String) : Path = inline "identity";
    extern function pathText(item:Path) : String = inline "identity";
};
