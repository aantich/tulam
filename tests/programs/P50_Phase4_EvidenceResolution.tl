/// Phase 4 evidence resolution: specificity, multi-parameter heads,
/// constrained higher-order values, and explicit named alternatives.

algebra P50Describe(a:Type) = {
    function p50_describe(item:a) : String
};

instance P50Describe(List(a)) = {
    function p50_describe(item:List(a)) = "generic-list"
};

instance P50Describe(List(Int)) = {
    function p50_describe(item:List(Int)) = "int-list"
};

instance P50Describe(Int) = {
    function p50_describe(item:Int) = show(item)
};

instance P50Describe(Int) as hexadecimal = {
    function p50_describe(item:Int) = concat("hex:", show(item))
};

morphism P50Convert(a:Type, b:Type) = {
    function p50_convert(item:a) : b
};

instance P50Convert(Int, String) = {
    function p50_convert(item:Int) = show(item)
};

instance P50Convert(Bool, String) = {
    function p50_convert(item:Bool) = if item then "yes" else "no"
};

type P50Renderer(a:Type) = render:a -> String;

function p50_renderer[a:Type]() : P50Renderer(a)
    requires P50Describe(a) =
    P50Renderer(fn(item:a) : String = p50_describe(item));

function p50_apply[a:Type](renderer:P50Renderer(a), item:a) : String =
    renderer.render(item);

function p50_forward[a:Type, b:Type](item:a) : b
    requires P50Convert(a, b) = p50_convert(item);

function p50_int_text() : String = p50_forward(21);

function p50_bool_text() : String = p50_forward(True);

function p50_compose[a:Type](item:a, consumer:String -> String) : String
    requires P50Describe(a) = consumer(p50_describe(item));

function p50_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    putStrLn("=== Phase 4 Evidence Resolution ===");
    p50_assert("specific head wins", p50_describe(Cons(1, Nil)) == "int-list");
    p50_assert("generic head remains available", p50_describe(Cons(True, Nil)) == "generic-list");
    p50_assert("unnamed canonical selection", p50_describe(12) == "12");
    p50_assert("explicit named selection", p50_describe[hexadecimal](12) == "hex:12");
    p50_assert("returned constrained record", p50_apply(p50_renderer(), 17) == "17");
    p50_assert("returned nested evidence", p50_apply(p50_renderer(), Cons(False, Nil)) == "generic-list");
    p50_assert("multi-parameter Int head", p50_int_text() == "21");
    p50_assert("multi-parameter Bool head", p50_bool_text() == "yes");
    p50_assert("higher-order constrained call", p50_compose(5, fn(text:String) : String = concat(text, "!")) == "5!");
    putStrLn("=== Done ===");
};
