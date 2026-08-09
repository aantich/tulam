/// Unicode String behavior composed through higher-order and collection code.

function c40_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function c40_map_text(transform:String -> String, item:String) : String =
    transform(item);

function c40_head(item:String) : Maybe(Char) = charAt(item, 0);

function c40_is_char(item:Maybe(Char), expected:Char) : Bool = match
    | Nothing, expected -> False
    | Just(actual), expected -> actual == expected;

function c40_middle(item:String) : Maybe(String) =
    slice(item, 1, length(item) - 1);

function c40_is_text(item:Maybe(String), expected:String) : Bool = match
    | Nothing, expected -> False
    | Just(actual), expected -> actual == expected;

function run_all() : Eff { console:Console } Unit = action {
    c40_assert("higher-order ASCII mapping",
        c40_map_text(toAsciiUpper, "aλz") == "AλZ");
    c40_assert("supplementary head", c40_is_char(c40_head("😀tail"), '😀'));
    c40_assert("dependent range calculation",
        c40_is_text(c40_middle("Aλ😀Z"), "λ😀"));
    c40_assert("startsWith scalar sequence", startsWith("λ😀tail", "λ😀"));
    c40_assert("endsWith embedded NUL", endsWith("head\0tail\0", "tail\0"));
    c40_assert("empty replacement pattern is stable", replace("abc", "", "x") == "abc");
    c40_assert("empty split delimiter is singleton", match split("λ😀", "")
        | Cons(item, Nil) -> item == "λ😀"
        | _ -> False);
    c40_assert("empty join identity", join(Nil, "|") == "");
    c40_assert("fromChar supplementary", fromChar('😀') == "😀");
    c40_assert("zero scalar is printable canonically", show("\0") == "\"\\0\"");
};
