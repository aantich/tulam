/// Effects, handlers, handler installation, actions, and scoped overrides.

function c06_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

effect C06Read = {
    function c06_read() : Int
};

handler C06Constant(constant:Int) : C06Read = {
    function c06_read() = resume(constant)
};

function c06_read_twice() : Eff { read:C06Read } Int = action {
    left <- c06_read();
    right <- c06_read();
    left + right
};

action c06_named() : Eff { console:Console } Unit = {
    handle putStrLn("hidden") with SilentConsole;
    Unit
};

function run_all() : Eff { console:Console } Unit = action {
    putStrLn("  PASS: direct default Console operation");
    c06_assert("parameterized handler", (handle c06_read() with C06Constant(21)) == 21);
    c06_assert("action bind", (handle c06_read_twice() with C06Constant(20)) == 40);
    c06_assert("deep action scope", (handle action { x <- c06_read(); x + 2 } with C06Constant(40)) == 42);
    c06_assert("standard silent handler", (handle readLine() with SilentConsole) == "");
    c06_assert("lexical handler override",
        (handle putStrLn("hidden") with SilentConsole) == Unit);
    c06_assert("forward application sequences effects",
        (handle (readLine() |> putStrLn) with SilentConsole) == Unit);
    c06_named();
};
