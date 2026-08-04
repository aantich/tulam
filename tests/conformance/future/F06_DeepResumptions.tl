/// Row-polymorphic effects, deep handlers, and scoped resumptions.

type Many = F06Many;
algebra Resumption(a:Type) = {};
instance Resumption(Many) = {};

effect F06Choice requires Resumption(Many) = {
    function f06_choose[a:Type](options:List(a)) : a
};

handler F06First : F06Choice = {
    function f06_choose[a:Type](options:List(a)) = match options
        | Nil -> resume(Nothing)
        | Cons * head * tail -> resume(head)
};

handler F06Default : F06Choice = default {
    function f06_choose[a:Type](options:List(a)) = match options
        | Cons * head * tail -> head
};

function f06_assert(name:String, condition:Bool) : Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Unit = action {
    f06_assert("deep resumption", handle f06_choose(Cons(42, Nil)) with F06First == 42);
};
