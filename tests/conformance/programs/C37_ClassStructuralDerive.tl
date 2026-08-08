/// Structural class behavior is requested by an explicit derive instance and
/// is restricted to a sealed leaf shape.

sealed class C37Point(x:Int, y:Int) = {
    function sum(self:C37Point) : Int = self.x + self.y
};

instance Eq(C37Point) = derive;
instance Show(C37Point) = derive;

function c37_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    c37_assert("structural fields equal",
        C37Point.new(2, 3) == C37Point.new(2, 3));
    c37_assert("structural fields differ",
        C37Point.new(2, 3) != C37Point.new(3, 2));
    c37_assert("structural class show",
        show(C37Point.new(2, 3)) == "C37Point(2, 3)");
};
