function f14_pair(n:Nat, items:List(Int)) : (size:Nat) * List(Int) =
    {n, items};

function f14_assert(name:String, condition:Bool) : Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Unit = action {
    f14_assert("dependent Sigma introduction", f14_pair(Succ(Z), Cons(1, Nil)) == {Succ(Z), Cons(1, Nil)});
};
