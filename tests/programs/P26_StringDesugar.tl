// P26: Expected-type string literal conversion through FromString.

function p26_semantic() : String = "A\u{E9}\u{1F600}";
function p26_utf8() : Utf8 = "A\u{E9}\u{1F600}";
function p26_empty() : Utf8 = "";
function p26_equality() : Bool = p26_utf8() == encodeUtf8(p26_semantic());
function p26_scalar_length() : Int = length(p26_utf8());
function p26_byte_length() : Int = utf8ByteLength(p26_utf8());
function p26_starts() : Bool = startsWith(p26_utf8(), ("A\u{E9}" : Utf8));
function p26_ends() : Bool = endsWith(p26_utf8(), ("\u{1F600}" : Utf8));
function p26_index() : Maybe(Int) = indexOf(p26_utf8(), ("\u{E9}" : Utf8));
function p26_order() : Ordering = compare(("A" : Utf8), ("B" : Utf8));
