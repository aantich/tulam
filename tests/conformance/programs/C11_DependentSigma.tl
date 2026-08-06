function f14_pair(number:Nat) : (size:Nat) * (proof:PropEq(Nat, size, size)) =
    {size=number, proof=Refl};

function f14_proof_score(packet:(size:Nat) * (proof:PropEq(Nat, size, size))) : Int =
    match packet.proof | Refl -> 1;

function f14_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    f14_assert("dependent Sigma introduction", f14_proof_score(f14_pair(Succ(Z))) == 1);
};
