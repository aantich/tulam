/// Stable conversions between machine Int values and raw bytes.
///
/// These operations belong to the primitive byte surface rather than to a
/// particular text encoding. Narrowing keeps the low eight bits; widening is
/// unsigned and therefore produces a value in 0 through 255.
module Byte;

/// Convert an Int to a Byte by retaining its low eight bits.
function intToByte(n:Int) : Byte = intrinsic;

/// Convert a Byte to its unsigned Int value.
function byteToInt(b:Byte) : Int = intrinsic;

