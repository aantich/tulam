/// Handling removes exactly the handled effect and retains effects performed
/// by the handler implementation. The outer handler then closes the row.

effect F27Read = {
    function f27_read() : Int
};

effect F27Trace = {
    function f27_trace(message:String) : Unit
};

handler F27TracedRead : F27Read = {
    function f27_read() =
        let ignored = f27_trace("read") in resume(41)
};

handler F27SilentTrace : F27Trace = {
    function f27_trace(message:String) = Unit
};

function f27_program() : Eff { read:F27Read } Int = f27_read();

function f27_traced() : Eff { trace:F27Trace } Int =
    handle f27_program() with F27TracedRead;

function f27_assert(name:String, condition:Bool) : Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Unit = action {
    f27_assert("handler effect transformation",
        handle f27_traced() with F27SilentTrace == 41);
};
