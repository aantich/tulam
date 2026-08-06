function f23_score(packet:(size:Nat) * (proof:PropEq(Nat, size, size))) : Int =
    match packet.proof | Refl -> 1;

function f23_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    f23_assert(
        "expected dependent telescope introduction",
        f23_score({size=Succ(Z), proof=Refl}) == 1
    );
};
