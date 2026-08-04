/// Must fail: distinct Nat values are not definitionally equal.
function badRefl() : PropEq(Nat, Z, Succ(Z)) = Refl;
