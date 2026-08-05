type N15Vec(a:Type, n:Nat) =
    N15Nil : N15Vec(a, Z)
  + N15Cons * head:a * tail:N15Vec(a, n) : N15Vec(a, Succ(n));

function n15_bad_index() : N15Vec(Int, Z) =
    N15Cons(1, N15Nil);
