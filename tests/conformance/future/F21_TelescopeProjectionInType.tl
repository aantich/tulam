/// Normative future-valid syntax: value projections are terms in dependent types.

function f21_packet(number:Nat) : (n:Nat) * (proof:PropEq(Nat, n, n)) =
    {n=number, proof=Refl};

function f21_select_proof(
    packet:(n:Nat) * (proof:PropEq(Nat, n, n))
) : PropEq(Nat, packet.n, packet.n) = packet.proof;

function run_all() : Unit = action {
    putStrLn("=== Telescope Projection In Type ===");
    f21_select_proof(f21_packet(Succ(Z)));
    putStrLn("  PASS: projection term accepted in dependent result type");
    putStrLn("=== Done ===");
};
