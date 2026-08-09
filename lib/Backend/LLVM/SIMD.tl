/// Optional LLVM refinements for the preview portable SIMD library.
///
/// This overlay is loaded only when the canonical SIMD module is present. It
/// is intentionally separate from Backend.LLVM.Native so selecting the native
/// provider does not import preview APIs into the stable Base environment.
module Backend.LLVM.SIMD;

import SIMD;

// Vector operations remain ordinary Lane evidence. These refinements select a
// contiguous native representation operation without exposing LLVM vocabulary
// in portable SIMD code. Additional lane operations can choose scalar, native
// SIMD, or library implementations independently.
target native {
    instance Lane(Vec2) = {
        function extract(xs, i) = __vector_extract_vec2_f64(xs, i)
    };
    instance Lane(Vec4) = {
        function extract(xs, i) = __vector_extract_vec4_f64(xs, i)
    };

    extern function __vector_extract_vec2_f64(xs:Vec2(Float64), i:Int)
        : Float64 = inline "load indexed";
    extern function __vector_extract_vec4_f64(xs:Vec4(Float64), i:Int)
        : Float64 = inline "load indexed";
};
