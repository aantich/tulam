/// Known implementation gap: this well-typed program currently reaches the
/// CLM class-method path with unresolved algebra dispatch.
class P40GapCounter(seed:Int) = {
    function advance(self:P40GapCounter, amount:Int) : Int =
        self.seed + amount
};

function run_all() : Int = P40GapCounter.new(1).advance(2);
