/// Effect parameters participate in operation and handler typing. Independent
/// installations may instantiate the same handler family at different types.

effect F35Read(a:Type) = {
    function f35_read() : a
};

handler F35Constant(constant:a) : F35Read(a) = {
    function f35_read() = resume(constant)
};

function f35_read_int() : Eff { read:F35Read(Int) } Int = f35_read();
function f35_read_string() : Eff { read:F35Read(String) } String = f35_read();

function f35_scoped_int() : Eff { read:F35Read(Int) } Int = action {
    inner <- handle f35_read_int() with F35Constant(42);
    outer <- f35_read_int();
    inner + outer
};

function f35_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    f35_assert("parameterized Int effect",
        (handle f35_read_int() with F35Constant(42)) == 42);
    f35_assert("parameterized String effect",
        (handle f35_read_string() with F35Constant("typed")) == "typed");
    f35_assert("nearest parameterized installation",
        (handle f35_scoped_int() with F35Constant(0)) == 42);
};
