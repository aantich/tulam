/// Native strict sequencing refinement.
module Backend.LLVM.Native.Effect.Core;

import Effect.Core;

target native {
    handler NativeSequence : Sequence = {
        function effectSeq(a, f) = f(a);
        function effectBind(a, f) = f(a)
    };
};
