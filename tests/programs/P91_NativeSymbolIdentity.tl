/// Distinct legal names must remain distinct native symbols.
function p91_name'(x:Int) : Int = match | 0 -> 111 | _ -> 112;
function p91_name_(x:Int) : Int = match | 0 -> 222 | _ -> 223;
function p91_α(x:Int) : Int = match | 0 -> 31 | _ -> 32;
function p91_β(x:Int) : Int = match | 0 -> 41 | _ -> 42;
function p91_tail'(x:Int) : Int = match | 0 -> 51 | _ -> 52;
function p91_tail_(x:Int) : Int = match | 0 -> 61 | _ -> 62;
function p91_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition then putStrLn(concat("  PASS: ", name)) else putStrLn(concat("  FAIL: ", name));
};
function run_all() : Eff { console:Console } Unit = action {
    p91_assert("apostrophe and underscore", p91_name'(0) + p91_name_(0) == 333);
    p91_assert("Unicode function identity", p91_α(0) + p91_β(0) == 72);
    p91_assert("escape-like ordinary name", p91_tail'(0) + p91_tail_(0) == 112);
};
