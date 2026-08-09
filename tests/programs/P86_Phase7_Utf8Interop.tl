/// Phase 7: validated portable UTF-8 and String representation composition.

function p86_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function p86_expect_text(result:Either(Utf8Error, Utf8), expected:String) : Bool = match
    | Left(error), expected -> False
    | Right(item), expected -> decodeUtf8(item) == expected;

function p86_error_offset(result:Either(Utf8Error, Utf8)) : Int = match
    | Left(error) -> error.byteOffset
    | Right(item) -> negate(1);

function p86_kind_code(kind:Utf8ErrorKind) : Int = match
    | Utf8InvalidLeadingByte -> 1
    | Utf8UnexpectedContinuation -> 2
    | Utf8TruncatedSequence -> 3
    | Utf8OverlongEncoding -> 4
    | Utf8SurrogateScalar -> 5
    | Utf8ScalarOutOfRange -> 6;

function p86_error_kind(result:Either(Utf8Error, Utf8)) : Int = match
    | Left(error) -> p86_kind_code(error.kind)
    | Right(item) -> 0;

function p86_literal(item:Utf8) : Utf8 = item;

function p86_char_is(actual:Maybe(Char), expected:Char) : Bool = match
    | Nothing, expected -> False
    | Just(item), expected -> item == expected;

function p86_utf8_is(actual:Maybe(Utf8), expected:String) : Bool = match
    | Nothing, expected -> False
    | Just(item), expected -> decodeUtf8(item) == expected;

function p86_index_is(actual:Maybe(Int), expected:Int) : Bool = match
    | Nothing, expected -> False
    | Just(item), expected -> item == expected;

function p86_bytes(values:Array(Int)) : Array(Byte) =
    generate(size(values), fn(position:Int) : Byte = intToByte(index(values, position)));

function run_all() : Eff { console:Console } Unit = action {
    let {
        text = "Aλ😀\0";
        encoded = encodeUtf8(text);
        bytes = utf8Bytes(encoded);
        valid = utf8FromBytes(p86_bytes([65, 206, 187, 240, 159, 152, 128, 0]));
        overlong = utf8FromBytes(p86_bytes([192, 175]));
        overlongThree = utf8FromBytes(p86_bytes([224, 159, 128]));
        overlongFour = utf8FromBytes(p86_bytes([240, 143, 191, 191]));
        truncated = utf8FromBytes(p86_bytes([226, 130]));
        truncatedFour = utf8FromBytes(p86_bytes([240, 159, 152]));
        surrogate = utf8FromBytes(p86_bytes([237, 160, 128]));
        tooHigh = utf8FromBytes(p86_bytes([244, 144, 128, 128]));
        continuation = utf8FromBytes(p86_bytes([128]));
        invalidLeading = utf8FromBytes(p86_bytes([255]));
        badSecond = utf8FromBytes(p86_bytes([226, 40, 161]));
        badThird = utf8FromBytes(p86_bytes([226, 130, 40]));
        badFourth = utf8FromBytes(p86_bytes([240, 159, 152, 40]));
        threeByte = utf8FromBytes(p86_bytes([226, 130, 172]));
        literalUtf8 = p86_literal("λ😀")
    } in action {
        p86_assert("encode/decode round trip", decodeUtf8(encoded) == text);
        p86_assert("UTF-8 exposes exact byte count", size(bytes) == 8);
        p86_assert("UTF-8 exposes exact leading byte", byteToInt(index(bytes, 1)) == 206);
        p86_assert("UTF-8 preserves embedded NUL byte", byteToInt(index(bytes, 7)) == 0);
        p86_assert("validated bytes construct UTF-8", p86_expect_text(valid, text));
        p86_assert("valid three-byte scalar", p86_expect_text(threeByte, "€"));
        p86_assert("overlong encoding rejected", p86_error_kind(overlong) == 4);
        p86_assert("overlong offset", p86_error_offset(overlong) == 0);
        p86_assert("three-byte overlong rejected", p86_error_kind(overlongThree) == 4);
        p86_assert("four-byte overlong rejected", p86_error_kind(overlongFour) == 4);
        p86_assert("truncated encoding rejected", p86_error_kind(truncated) == 3);
        p86_assert("truncated sequence reports lead", p86_error_offset(truncated) == 0);
        p86_assert("truncated four-byte sequence rejected", p86_error_kind(truncatedFour) == 3);
        p86_assert("surrogate encoding rejected", p86_error_kind(surrogate) == 5);
        p86_assert("out-of-range scalar rejected", p86_error_kind(tooHigh) == 6);
        p86_assert("unexpected continuation rejected", p86_error_kind(continuation) == 2);
        p86_assert("invalid leading byte rejected", p86_error_kind(invalidLeading) == 1);
        p86_assert("invalid leading byte offset", p86_error_offset(invalidLeading) == 0);
        p86_assert("bad second continuation rejected", p86_error_kind(badSecond) == 2);
        p86_assert("bad second continuation offset", p86_error_offset(badSecond) == 1);
        p86_assert("bad third continuation rejected", p86_error_kind(badThird) == 2);
        p86_assert("bad third continuation offset", p86_error_offset(badThird) == 2);
        p86_assert("bad fourth continuation rejected", p86_error_kind(badFourth) == 2);
        p86_assert("bad fourth continuation offset", p86_error_offset(badFourth) == 3);
        p86_assert("expected-type literal conversion", decodeUtf8(literalUtf8) == "λ😀");
        p86_assert("Textual(Utf8) scalar length", length(literalUtf8) == 2);
        p86_assert("Textual(Utf8) byte length", utf8ByteLength(literalUtf8) == 6);
        p86_assert("Textual(Utf8) concatenation",
            decodeUtf8(concat(literalUtf8, encodeUtf8("!"))) == "λ😀!");
        p86_assert("String to Utf8 repr", decodeUtf8(text as Utf8) == text);
        p86_assert("Utf8 to String repr", (encoded as String) == text);
        p86_assert("Utf8 equality follows text", encoded == encodeUtf8(text));
        p86_assert("Utf8 canonical show", show(encoded) == show(text));
        p86_assert("Utf8 stable hash", hash(encoded) == hash(text));
        p86_assert("Utf8 scalar charAt", p86_char_is(charAt(literalUtf8, 1), '😀'));
        p86_assert("Utf8 scalar slice", p86_utf8_is(slice(literalUtf8, 0, 1), "λ"));
        p86_assert("Utf8 scalar indexOf",
            p86_index_is(indexOf(literalUtf8, encodeUtf8("😀")), 1));
        p86_assert("Utf8 startsWith", startsWith(literalUtf8, encodeUtf8("λ")));
        p86_assert("Utf8 ASCII mapping",
            decodeUtf8(toAsciiUpper(encodeUtf8("aλz"))) == "AλZ");
        p86_assert("Utf8 scalar list head", match toChars(literalUtf8)
            | Cons(first, rest) -> first == 'λ'
            | _ -> False);
        p86_assert("Utf8 scalar list second", match toChars(literalUtf8)
            | Cons(first, rest) -> match rest
                | Cons(second, tail) -> second == '😀'
                | _ -> False
            | _ -> False);
        p86_assert("Utf8 scalar list exact length", match toChars(literalUtf8)
            | Cons(first, rest) -> match rest
                | Cons(second, Nil) -> True
                | _ -> False
            | _ -> False);
        p86_assert("Utf8 Semigroup composition",
            decodeUtf8(combine(literalUtf8, encodeUtf8("!"))) == "λ😀!");
        p86_assert("Utf8 Monoid identity", decodeUtf8((empty : Utf8)) == "");
    };
};
