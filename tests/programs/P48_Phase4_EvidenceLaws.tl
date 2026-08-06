/// Phase 4 source acceptance: coherent evidence, requires closure,
/// higher-order capture, returned dictionaries, named evidence, and laws.

algebra P48Display(a:Type) = {
    function p48_display(item:a) : String;
    law stable(item:a) = p48_display(item) === p48_display(item)
};

instance P48Display(Int) = {
    function p48_display(item:Int) = show(item)
};

instance P48Display(Int) as alternate = {
    function p48_display(item:Int) = concat("alt:", show(item))
};

instance P48Display(Bool) = {
    function p48_display(item:Bool) = if item then "true" else "false"
};

type P48Dictionary(a:Type) = apply:a -> String;

function p48_dictionary[a:Type]() : P48Dictionary(a)
    requires P48Display(a) =
    P48Dictionary(fn(item:a) : String = p48_display(item));

function p48_use[a:Type](dictionary:P48Dictionary(a), item:a) : String =
    dictionary.apply(item);

function p48_renderer[a:Type]() : a -> String
    requires P48Display(a) =
    fn(item:a) : String = p48_display(item);

function p48_apply[a:Type](renderer:a -> String, item:a) : String =
    renderer(item);

function p48_pair[a:Type, b:Type](left:a, right:b) : String
    requires P48Display(a), P48Display(b) =
    concat(p48_display(left), p48_display(right));

function p48_head[a:Type](items:List(a)) : String
    requires P48Display(a) = match items
    | Nil -> "empty"
    | Cons * head * tail -> p48_display(head);

function p48_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    putStrLn("=== Phase 4 Evidence and Laws ===");
    p48_assert("canonical evidence", p48_display(42) == "42");
    p48_assert("named evidence", p48_display[alternate](42) == "alt:42");
    p48_assert("second carrier", p48_display(True) == "true");
    p48_assert("returned dictionary", p48_use(p48_dictionary(), 7) == "7");
    p48_assert("returned closure", p48_apply(p48_renderer(), False) == "false");
    p48_assert("two requires obligations", p48_pair(4, True) == "4true");
    p48_assert("nested argument type", p48_head(Cons(9, Cons(8, Nil))) == "9");
    p48_assert("higher-order composition", p48_apply(p48_renderer(), 11) == "11");
    putStrLn("=== Done ===");
};
