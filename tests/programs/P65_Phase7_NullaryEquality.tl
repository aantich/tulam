/// Phase 7B: structural equality must understand the native null representation
/// selected for a sum type's sole nullary constructor.

instance Eq(Maybe(a)) = derive;
instance Eq(List(a)) = derive;

function p65_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function p65_nothing() : Maybe(Int) = Nothing;

function p65_same_maybe(left:Maybe(Int), right:Maybe(Int)) : Bool = left == right;

function p65_nil() : List(Int) = Nil;

function p65_same_list(left:List(Int), right:List(Int)) : Bool = left == right;

function run_all() : Eff { console:Console } Unit = action {
    p65_assert("Maybe nullary equals itself",
        (Nothing : Maybe(Int)) == (Nothing : Maybe(Int)));
    p65_assert("Maybe payload differs from nullary",
        Just(1) != (Nothing : Maybe(Int)));
    p65_assert("List nullary equals itself",
        (Nil : List(Int)) == (Nil : List(Int)));
    p65_assert("List payload differs from nullary",
        Cons(1, Nil) != (Nil : List(Int)));
    p65_assert("returned Maybe nullary", p65_nothing() == Nothing);
    p65_assert("Maybe nullary parameters",
        p65_same_maybe(p65_nothing(), Nothing));
    p65_assert("returned List nullary", p65_nil() == Nil);
    p65_assert("List nullary parameters", p65_same_list(p65_nil(), Nil));
};
