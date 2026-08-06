/// Phase 3 acceptance: matching Refl refines arbitrary equality indices.

function p47_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function p47_score(proof:PropEq(a, x, x)) : Int = match proof
    | Refl -> 1;

function p47_symmetry(proof:PropEq(a, x, y)) : PropEq(a, y, x) = match proof
    | Refl -> Refl;

function p47_transitivity(
    first:PropEq(a, x, y),
    second:PropEq(a, y, z)
) : PropEq(a, x, z) = match first
    | Refl -> match second | Refl -> Refl;

function p47_transport(
    container:Type -> Type,
    proof:PropEq(Type, a, b),
    item:container(a)
) : container(b) = match proof
    | Refl -> item;

function p47_unwrap(item:Maybe(Int)) : Int = match item
    | Nothing -> 0
    | Just(element) -> element;

function p47_rewrite_zero(
    n:Nat,
    proof:PropEq(Nat, n, Z)
) : PropEq(Nat, n, Z) = match proof
    | Refl -> Refl;

function run_all() : Eff { console:Console } Unit = action {
    p47_assert("equality symmetry", p47_score(p47_symmetry(Refl)) == 1);
    p47_assert("equality transitivity", p47_score(p47_transitivity(Refl, Refl)) == 1);
    p47_assert("dependent transport", p47_unwrap(p47_transport(Maybe, Refl, Just(42))) == 42);
    p47_assert("index rewriting", p47_score(p47_rewrite_zero(Z, Refl)) == 1);
};
