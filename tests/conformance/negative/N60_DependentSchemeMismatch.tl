type N60Equiv(a:Type) =
    forward:(a -> a)
  * backward:(a -> a)
  * leftInverse:((x:a) -> PropEq(a, backward(forward(x)), x))
  * rightInverse:((x:a) -> PropEq(a, forward(backward(x)), x));

function n60_successor(item:Nat) : Nat = Succ(item);
function n60_identity(item:Nat) : Nat = item;

function n60_identity_left(item:Nat)
    : PropEq(Nat, n60_identity(n60_identity(item)), item) = Refl;

function n60_identity_right(item:Nat)
    : PropEq(Nat, n60_identity(n60_identity(item)), item) = Refl;

// The helper proves the identity pair, not successor followed by identity.
function n60_invalid() : N60Equiv(Nat) = N60Equiv(
    n60_successor,
    n60_identity,
    n60_identity_left,
    n60_identity_right
);
