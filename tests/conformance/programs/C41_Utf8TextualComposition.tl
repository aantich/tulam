/// Portable Utf8 implements the same Textual API and repr relation as String.

function c41_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function c41_textual_length[t:Type](item:t) : Int requires Textual(t) =
    length(item);

function c41_textual_join[t:Type](left:t, right:t) : t requires Textual(t) =
    concat(left, right);

function c41_literal(item:Utf8) : Utf8 = item;

function c41_valid(result:Either(Utf8Error, Utf8)) : Bool = match
    | Left * error -> False
    | Right * item -> decodeUtf8(item) == "λ";

function run_all() : Eff { console:Console } Unit = action {
    let {
        portable = c41_literal("λ");
        validated = utf8FromBytes([intToByte(206), intToByte(187)]);
        joined = c41_textual_join(portable, encodeUtf8("😀"))
    } in action {
        c41_assert("generic Textual String", c41_textual_length("λ😀") == 2);
        c41_assert("generic Textual Utf8", c41_textual_length(portable) == 1);
        c41_assert("validated canonical UTF-8", c41_valid(validated));
        c41_assert("generic Utf8 concatenation", decodeUtf8(joined) == "λ😀");
        c41_assert("Utf8 scalar indexing", match charAt(joined, 1)
            | Just(item) -> item == '😀'
            | Nothing -> False);
        c41_assert("Utf8 scalar slicing", match slice(joined, 0, 1)
            | Just(item) -> decodeUtf8(item) == "λ"
            | Nothing -> False);
        c41_assert("repr round trip", (("λ😀" as Utf8) as String) == "λ😀");
        c41_assert("semantic hash parity", hash(portable) == hash("λ"));
        c41_assert("semantic ordering parity", portable < encodeUtf8("😀"));
        c41_assert("canonical show parity", show(portable) == show("λ"));
    };
};
