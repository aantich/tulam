/// `implements` uses explicit class-owned behavior; it never silently selects
/// structural derivation.

class C36Key(item:Int) implements Eq(C36Key) = {
    function (==)(self:C36Key, other:C36Key) : Bool = self.item == other.item
};

function c36_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    c36_assert("class-owned equality", C36Key.new(4) == C36Key.new(4));
    c36_assert("class-owned inequality", C36Key.new(4) != C36Key.new(5));
};
