/// Phase 2 source acceptance: dependent Pi application and universes.

function p41_assert_int(name:String, actual:Int, expected:Int) : Eff { console:Console } Unit = action {
    if actual == expected
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function p41_proof_score(p:PropEq(a, x, x)) : Int = match p
    | Refl -> 1;

function p41_refl_at(x:a) : PropEq(a, x, x) = Refl;

function p41_apply_dependent(
    f:(x:Nat) -> PropEq(Nat, x, x),
    argument:Nat
) : PropEq(Nat, argument, argument) = f(argument);

function p41_capture_safe(
    x:Nat,
    f:(x:Nat) -> PropEq(Nat, x, x)
) : PropEq(Nat, x, x) = f(x);

function p41_keep_constructor(f:Type -> Type, item:f(Int)) : f(Int) = item;

function p41_from_maybe(item:Maybe(Int)) : Int = match item
    | Nothing -> 0
    | Just(x) -> x;

function p41_test_maybe() : Int = p41_from_maybe(Just(17));

function p41_test_first_class_constructor() : Int =
    p41_from_maybe(p41_keep_constructor(Maybe, Just(19)));

function p41_apply_arrow(f:Int -> Int, argument:Int) : Int = f(argument);

function p41_apply_nested(f:Int -> Int -> Int, x:Int, y:Int) : Int = f(x, y);

function p41_transparent_succ(n:Nat) : Nat = Succ(n);

function p41_transparent_proof() : PropEq(
    Nat,
    p41_transparent_succ(Z),
    Succ(Z)
) = Refl;

function p41_plus(n:Nat, m:Nat) : Nat = match
    | Z, y -> y
    | Succ(previous), y -> Succ(p41_plus(previous, y));

function p41_nat_to_int(n:Nat) : Int = match n
    | Z -> 0
    | Succ(previous) -> 1 + p41_nat_to_int(previous);

function p41_recursive_proof() : PropEq(
    Nat,
    p41_plus(Succ(Succ(Z)), Succ(Z)),
    Succ(Succ(Succ(Z)))
) = Refl;

function run_all() : Eff { console:Console } Unit = action {
    putStrLn("=== Phase 2 Pi and Universes ===");
    p41_assert_int("polymorphic dependent identity", p41_proof_score(p41_refl_at(42)), 1);
    p41_assert_int("dependent accepted term", p41_proof_score(p41_apply_dependent(p41_refl_at, Succ(Z))), 1);
    p41_assert_int("capture-safe substitution", p41_proof_score(p41_capture_safe(Succ(Succ(Z)), p41_refl_at)), 1);
    p41_assert_int("higher-universe declaration", p41_test_maybe(), 17);
    p41_assert_int("first-class type constructor", p41_test_first_class_constructor(), 19);
    p41_assert_int("non-dependent Pi", p41_apply_arrow(fn(x) = x + 1, 9), 10);
    p41_assert_int("right-associated Pi", p41_apply_nested(fn(x, y) = x * y, 6, 7), 42);
    p41_assert_int("transparent normalization", p41_nat_to_int(p41_transparent_succ(Z)), 1);
    p41_assert_int("terminating recursive normalization", p41_nat_to_int(p41_plus(Succ(Succ(Z)), Succ(Z))), 3);
    putStrLn("=== Done ===");
};
