/// Comprehensive Phase 4 acceptance: coherent evidence, requires closure,
/// higher-order capture, returned dictionaries, named evidence, and laws.

algebra C13Display(a:Type) = {
    function c13_display(item:a) : String;
    law stable(item:a) = c13_display(item) === c13_display(item)
};

instance C13Display(Int) = {
    function c13_display(item:Int) = show(item)
};

instance C13Display(Int) as alternate = {
    function c13_display(item:Int) = concat("alt:", show(item))
};

instance C13Display(Bool) = {
    function c13_display(item:Bool) = if item then "true" else "false"
};

type C13Dictionary(a:Type) = apply:a -> String;

function c13_dictionary[a:Type]() : C13Dictionary(a)
    requires C13Display(a) =
    C13Dictionary(fn(item:a) : String = c13_display(item));

function c13_use[a:Type](dictionary:C13Dictionary(a), item:a) : String =
    dictionary.apply(item);

function c13_renderer[a:Type]() : a -> String
    requires C13Display(a) =
    fn(item:a) : String = c13_display(item);

function c13_apply[a:Type](renderer:a -> String, item:a) : String =
    renderer(item);

function c13_pair[a:Type, b:Type](left:a, right:b) : String
    requires C13Display(a), C13Display(b) =
    concat(c13_display(left), c13_display(right));

function c13_head[a:Type](items:List(a)) : String
    requires C13Display(a) = match items
    | Nil -> "empty"
    | Cons * head * tail -> c13_display(head);

function c13_assert(name:String, condition:Bool) : Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Unit = action {
    putStrLn("=== Phase 4 Evidence and Laws ===");
    c13_assert("canonical evidence", c13_display(42) == "42");
    c13_assert("named evidence", c13_display[alternate](42) == "alt:42");
    c13_assert("second carrier", c13_display(True) == "true");
    c13_assert("returned dictionary", c13_use(c13_dictionary(), 7) == "7");
    c13_assert("returned closure", c13_apply(c13_renderer(), False) == "false");
    c13_assert("two requires obligations", c13_pair(4, True) == "4true");
    c13_assert("nested argument type", c13_head(Cons(9, Cons(8, Nil))) == "9");
    c13_assert("higher-order composition", c13_apply(c13_renderer(), 11) == "11");
    putStrLn("=== Done ===");
};
