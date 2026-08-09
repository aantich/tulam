/// Phase 7: String is an embedded-NUL-safe sequence of Unicode scalar values.

function p85_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function p85_char_is(actual:Maybe(Char), expected:Char) : Bool = match
    | Nothing, expected -> False
    | Just(item), expected -> item == expected;

function p85_string_is(actual:Maybe(String), expected:String) : Bool = match
    | Nothing, expected -> False
    | Just(item), expected -> item == expected;

function p85_index_is(actual:Maybe(Int), expected:Int) : Bool = match
    | Nothing, expected -> False
    | Just(item), expected -> item == expected;

function p85_split_is(parts:List(String)) : Bool = match
    | Cons(first, Cons(second, Cons(third, Nil))) ->
        if first == "a" then if second == "λ" then third == "😀" else False else False
    | _ -> False;

function run_all() : Eff { console:Console } Unit = action {
    p85_assert("scalar length", length("Aλ😀\0") == 4);
    p85_assert("UTF-8 byte length", utf8ByteLength("Aλ😀\0") == 8);
    p85_assert("embedded NUL equality", "a\0b" == concat("a\0", "b"));
    p85_assert("embedded NUL inequality", "a\0b" != "a");
    p85_assert("scalar charAt BMP", p85_char_is(charAt("Aλ😀", 1), 'λ'));
    p85_assert("scalar charAt supplementary", p85_char_is(charAt("Aλ😀", 2), '😀'));
    p85_assert("negative charAt is safe", isNothing(charAt("A", negate(1))));
    p85_assert("past-end charAt is safe", isNothing(charAt("A", 1)));
    p85_assert("scalar slice", p85_string_is(slice("Aλ😀Z", 1, 3), "λ😀"));
    p85_assert("invalid slice is safe", isNothing(slice("abc", 2, 1)));
    p85_assert("indexOf returns scalar index", p85_index_is(indexOf("Aλ😀Z", "😀"), 2));
    p85_assert("missing index is safe", isNothing(indexOf("abc", "z")));
    p85_assert("empty needle starts at zero", p85_index_is(indexOf("abc", ""), 0));
    p85_assert("ASCII trim is explicit", trimAscii("\t hello \r\n") == "hello");
    p85_assert("ASCII uppercase preserves Unicode", toAsciiUpper("aλz") == "AλZ");
    p85_assert("ASCII lowercase preserves Unicode", toAsciiLower("AλZ") == "aλz");
    p85_assert("replace uses scalar-safe boundaries", replace("aλa", "a", "😀") == "😀λ😀");
    p85_assert("split preserves Unicode", p85_split_is(split("a|λ|😀", "|")));
    p85_assert("join preserves Unicode", join(Cons("a", Cons("λ", Cons("😀", Nil))), "|") == "a|λ|😀");
    p85_assert("no implicit normalization", "\u{E9}" != "e\u{301}");
    p85_assert("scalar lexical ordering", "\u{E000}" < "\u{10000}");
    p85_assert("canonical String show",
        show("Aλ😀\0") == "\"A\\u{3BB}\\u{1F600}\\0\"");
    p85_assert("stable FNV-1a hash", hash("hello") == negate(6615550055289275125));
    p85_assert("codePoint", codePoint('λ') == 955);
    p85_assert("checked scalar construction", p85_char_is(charFromCodePoint(128512), '😀'));
    p85_assert("surrogate construction rejected", isNothing(charFromCodePoint(55296)));
    p85_assert("scalar successor skips surrogates",
        p85_char_is(nextChar('\u{D7FF}'), '\u{E000}'));
    p85_assert("scalar predecessor skips surrogates",
        p85_char_is(previousChar('\u{E000}'), '\u{D7FF}'));
    p85_assert("maximum scalar has no successor", isNothing(nextChar('\u{10FFFF}')));
};
