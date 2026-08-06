/// Phase 1 regression: semantic calls inside class methods must close before CLM.

class P40B_Counter(seed:Int) = {
    function advance(self:P40B_Counter, amount:Int) : Int =
        self.seed + amount
};

function run_all() : Eff { console:Console } Unit = action {
    if P40B_Counter.new(40).advance(2) == 42
    then putStrLn("  PASS: algebra dispatch inside class method")
    else putStrLn("  FAIL: algebra dispatch inside class method");
};
