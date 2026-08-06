/// Phase 3 source acceptance: GADT result refinement and dependent records.

type P46Vec(a:Type, n:Nat) =
    P46Nil : P46Vec(a, Z)
  + P46Cons * head:a * tail:P46Vec(a, n) : P46Vec(a, Succ(n));

type P46Sized(a:Type) = size:Nat * values:P46Vec(a, size);

function p46_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function p46_nat_to_int(number:Nat) : Int = match number
    | Z -> 0
    | Succ(previous) -> 1 + p46_nat_to_int(previous);

function p46_length(vector:P46Vec(a, n)) : Int = match vector
    | P46Nil -> 0
    | P46Cons * head * tail -> 1 + p46_length(tail);

function p46_head(vector:P46Vec(a, Succ(n))) : a = match vector
    | P46Cons * head * tail -> head;

function p46_map(f:a -> b, vector:P46Vec(a, n)) : P46Vec(b, n) = match vector
    | P46Nil -> P46Nil
    | P46Cons * head * tail -> P46Cons(f(head), p46_map(f, tail));

function p46_map_sized(f:a -> b, sized:P46Sized(a)) : P46Sized(b) =
    P46Sized(sized.size, p46_map(f, sized.values));

function p46_sized_length(sized:P46Sized(a)) : Int =
    p46_length(sized.values);

function p46_one() : P46Sized(Int) =
    P46Sized(Succ(Z), P46Cons(7, P46Nil));

function p46_mapped_one() : P46Sized(Int) =
    p46_map_sized(fn(x:Int) = x + 1, p46_one());

function p46_identity_one() : P46Sized(Int) =
    p46_map_sized(fn(x:Int) = x, p46_one());

function run_all() : Eff { console:Console } Unit = action {
    putStrLn("=== Phase 3 GADT Refinement ===");
    p46_assert("empty result index", p46_length(P46Nil : P46Vec(Int, Z)) == 0);
    p46_assert("constructor result index", p46_length(P46Cons(42, P46Nil)) == 1);
    p46_assert("impossible branch excluded", p46_head(P46Cons(42, P46Nil)) == 42);
    p46_assert("recursive result refinement", p46_length(p46_map(fn(x:Int) = x + 1, P46Cons(1, P46Cons(2, P46Nil)))) == 2);
    p46_assert("mapped head type", p46_head(p46_map(fn(x:Int) = show(x), P46Cons(42, P46Nil))) == "42");
    p46_assert("dependent record construction", p46_sized_length(p46_one()) == 1);
    p46_assert("dependent record mapping", p46_sized_length(p46_mapped_one()) == 1);
    p46_assert("dependent projection", p46_nat_to_int(p46_identity_one().size) == 1);
    putStrLn("=== Done ===");
};
