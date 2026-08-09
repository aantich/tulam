/// Unicode escapes above the scalar range cannot construct Char values.
function n64_invalid() : Char = '\u{110000}';
