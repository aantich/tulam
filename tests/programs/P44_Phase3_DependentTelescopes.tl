/// Phase 3 source acceptance: dependent telescope formation and elimination.

function p44_assert_int(name:String, actual:Int, expected:Int) : Eff { console:Console } Unit = action {
    if actual == expected
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function p44_nat_score(number:Nat) : Int = match number
    | Z -> 0
    | Succ(Z) -> 1
    | Succ(Succ(previous)) -> 2;

function p44_proof_score(proof:PropEq(a, x, x)) : Int = match proof
    | Refl -> 1;

function p44_packet(number:Nat) : (n:Nat) * (proof:PropEq(Nat, n, n)) =
    {n=number, proof=Refl};

function p44_packet_score(packet:(n:Nat) * (proof:PropEq(Nat, n, n))) : Int =
    p44_nat_score(packet.n) + p44_proof_score(packet.proof);

function p44_extend(
    packet:(n:Nat) * (proof:PropEq(Nat, n, n))
) : (n:Nat) * (copy:Nat) * (proof:PropEq(Nat, n, n)) =
    {n=packet.n, copy=packet.n, proof=Refl};

function p44_extended_score(
    packet:(n:Nat) * (copy:Nat) * (proof:PropEq(Nat, n, n))
) : Int = p44_nat_score(packet.n) + p44_nat_score(packet.copy) + p44_proof_score(packet.proof);

function p44_map_value(
    f:Nat -> Nat,
    packet:(n:Nat) * (proof:PropEq(Nat, n, n))
) : (n:Nat) * (proof:PropEq(Nat, n, n)) =
    p44_packet(f(packet.n));

function p44_select_proof_score(
    packet:(n:Nat) * (proof:PropEq(Nat, n, n))
) : Int = p44_proof_score(packet.proof);

function run_all() : Eff { console:Console } Unit = action {
    putStrLn("=== Phase 3 Dependent Telescopes ===");
    p44_assert_int("dependent construction", p44_packet_score(p44_packet(Succ(Z))), 2);
    p44_assert_int("dependent projection", p44_select_proof_score(p44_packet(Succ(Succ(Z)))), 1);
    p44_assert_int("dependent field projection", p44_select_proof_score(p44_packet(Z)), 1);
    p44_assert_int("three-field dependency", p44_extended_score(p44_extend(p44_packet(Succ(Z)))), 3);
    p44_assert_int("higher-order composition", p44_packet_score(p44_map_value(fn(n) = Succ(n), p44_packet(Z))), 2);
    p44_assert_int("dependency after mapping", p44_select_proof_score(p44_map_value(fn(n) = Succ(Succ(n)), p44_packet(Z))), 1);
    p44_assert_int("dependent literal through constructor", p44_packet_score(p44_packet(Succ(Succ(Z)))), 3);
    p44_assert_int("nested dependent calls", p44_packet_score(p44_map_value(fn(n) = Succ(n), p44_map_value(fn(n) = Succ(n), p44_packet(Z)))), 3);
    putStrLn("=== Done ===");
};
