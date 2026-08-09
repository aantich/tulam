/// Phase 7C: repeated construction, traversal, and shape-preserving mapping is
/// the source-level workload for bounded-memory and reclamation-counter gates.

function p75_build(n:Int, seed:Int) : List(Int) =
    if n <= 0 then Nil else Cons(seed + n, p75_build(n - 1, seed));

function p75_map(items:List(Int)) : List(Int) = match items
    | Nil -> Nil
    | Cons(head, tail) -> Cons(head + 1, p75_map(tail));

function p75_sum(items:List(Int)) : Int = match items
    | Nil -> 0
    | Cons(head, tail) -> head + p75_sum(tail);

function p75_soak(rounds:Int, width:Int, total:Int) : Int =
    if rounds <= 0 then total
    else let values = p75_map(p75_build(width, rounds)) in
        p75_soak(rounds - 1, width, total + p75_sum(values));

/// Kept out of run_all so routine conformance stays fast. The dedicated
/// memory gate executes two million short-lived list nodes and samples RSS.
function p75_memory_soak() : Int = p75_soak(2000, 500, 0);

function p75_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    p75_assert("single allocation round", p75_soak(1, 5, 0) == 25);
    p75_assert("repeated allocation rounds", p75_soak(20, 50, 0) == 37000);
    p75_assert("empty allocation rounds", p75_soak(100, 0, 7) == 7);
};
