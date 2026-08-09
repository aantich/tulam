// P25: Portable validated UTF-8 compatibility coverage.

function p25_valid(bytes:Array(Byte)) : Utf8 = match utf8FromBytes(bytes)
    | Left(error) -> encodeUtf8("")
    | Right(text) -> text;

function p25_ascii() : Utf8 = p25_valid([
    intToByte(0x48), intToByte(0x65), intToByte(0x6C),
    intToByte(0x6C), intToByte(0x6F)]);

function p25_unicode() : Utf8 = p25_valid([
    intToByte(0x41), intToByte(0xC3), intToByte(0xA9),
    intToByte(0xF0), intToByte(0x9F), intToByte(0x98), intToByte(0x80)]);

function p25_scalar_length() : Int = length(p25_unicode());
function p25_byte_length() : Int = utf8ByteLength(p25_unicode());
function p25_round_trip() : String = decodeUtf8(encodeUtf8("A\u{E9}\u{1F600}"));
function p25_slice() : Maybe(Utf8) = slice(p25_unicode(), 1, 3);
function p25_index() : Maybe(Int) = indexOf(p25_unicode(), encodeUtf8("\u{1F600}"));
function p25_split() : List(Utf8) = split(encodeUtf8("a,b,c"), encodeUtf8(","));
function p25_join() : Utf8 = join(
    Cons(encodeUtf8("a"), Cons(encodeUtf8("b"), Nil)), encodeUtf8("-"));
function p25_replace() : Utf8 = replace(
    encodeUtf8("A\u{E9}B"), encodeUtf8("\u{E9}"), encodeUtf8("X"));
