/// Regression: explicit polymorphic schemes preserve named term applications
/// in dependent results across repeated instantiation.

type P84Equiv(a:Type) =
    forward:(a -> a)
  * backward:(a -> a)
  * leftInverse:((x:a) -> PropEq(a, backward(forward(x)), x))
  * rightInverse:((x:a) -> PropEq(a, forward(backward(x)), x));

function p84_forward[a:Type](item:a) : a = item;
function p84_backward[a:Type](item:a) : a = item;

function p84_left_inverse[a:Type](item:a)
    : PropEq(a, p84_backward(p84_forward(item)), item) = Refl;

function p84_right_inverse[a:Type](item:a)
    : PropEq(a, p84_forward(p84_backward(item)), item) = Refl;

function p84_equivalence[a:Type]() : P84Equiv(a) =
    P84Equiv(
        p84_forward,
        p84_backward,
        p84_left_inverse,
        p84_right_inverse
    );

function p84_apply_int(equivalence:P84Equiv(Int), item:Int) : Int =
    equivalence.forward(item);

function p84_apply_nat(equivalence:P84Equiv(Nat), item:Nat) : Nat =
    equivalence.backward(item);

function p84_nat_to_int(item:Nat) : Int = match item
    | Z -> 0
    | Succ(previous) -> 1 + p84_nat_to_int(previous);

function p84_assert(name:String, actual:Int, expected:Int) : Eff { console:Console } Unit = action {
    if actual == expected
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    p84_assert("polymorphic named scheme at Int",
        p84_apply_int(p84_equivalence(), 42), 42);
    p84_assert("polymorphic named scheme at Nat",
        p84_nat_to_int(p84_apply_nat(p84_equivalence(), Succ(Succ(Succ(Z))))), 3);
};
