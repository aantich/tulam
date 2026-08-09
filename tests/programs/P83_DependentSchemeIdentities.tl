/// Regression: named term identities in dependent signatures survive scheme
/// closure and use-site instantiation.

type P83Equiv(a:Type, b:Type) =
    forward:(a -> b)
  * backward:(b -> a)
  * leftInverse:((x:a) -> PropEq(a, backward(forward(x)), x))
  * rightInverse:((y:b) -> PropEq(b, forward(backward(y)), y));

function p83_forward(x:Nat) : Nat = x;
function p83_backward(x:Nat) : Nat = x;

function p83_left_inverse(x:Nat)
    : PropEq(Nat, p83_backward(p83_forward(x)), x) = Refl;

function p83_right_inverse(x:Nat)
    : PropEq(Nat, p83_forward(p83_backward(x)), x) = Refl;

function p83_named_equivalence() : P83Equiv(Nat, Nat) =
    P83Equiv(
        p83_forward,
        p83_backward,
        p83_left_inverse,
        p83_right_inverse
    );

function p83_nat_to_int(item:Nat) : Int = match item
    | Z -> 0
    | Succ(previous) -> 1 + p83_nat_to_int(previous);

function p83_apply_forward(equivalence:P83Equiv(Nat, Nat), item:Nat) : Nat =
    equivalence.forward(item);

function p83_proof_score(proof:PropEq(Nat, item, item)) : Int = match proof
    | Refl -> 1;

function p83_assert(name:String, actual:Int, expected:Int) : Eff { console:Console } Unit = action {
    if actual == expected
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    p83_assert("named dependent scheme identities",
        p83_nat_to_int(p83_apply_forward(p83_named_equivalence(), Succ(Succ(Z)))), 2);
    p83_assert("named proof remains callable",
        p83_proof_score(p83_left_inverse(Succ(Z))), 1);
};
