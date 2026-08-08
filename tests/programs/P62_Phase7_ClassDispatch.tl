/// Phase 7B: portable object layout and dispatch remain correct through
/// inheritance, base-typed values, closures, super, static calls, and casts.

class P62Base(name:String) = {
    function speak(self:Self) : String = self.name;
    function score(self:Self, amount:Int) : Int = amount
};

class P62Child(level:Int) extends P62Base = {
    override function speak(self:Self) : String = "child";
    override function score(self:Self, amount:Int) : Int = amount + self.level;
    function inherited(self:Self) : String = self.name;
    static function category() : String = "portable"
};

class P62Grand(extra:Int) extends P62Child = {
    override function speak(self:Self) : String = super.speak();
    override function score(self:Self, amount:Int) : Int =
        super.score(amount) + self.extra
};

function p62_as_base(item:P62Child) : P62Base = item;
function p62_grand_as_base() : P62Base = P62Grand.new("Grace", 5, 3);
function p62_speak(item:P62Base) : String = item.speak();
function p62_score(item:P62Base, amount:Int) : Int = item.score(amount);

function p62_capture(item:P62Base) : Unit -> String =
    fn(_unit:Unit) : String = item.speak();

function p62_downcast_name(item:Maybe(P62Child)) : String = match item
    | Just(child) -> child.name
    | Nothing -> "none";

function p62_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    child <- P62Child.new("Ada", 7);
    grand <- P62Grand.new("Grace", 5, 3);
    p62_assert("inherited field", child.name == "Ada");
    p62_assert("own field", child.level == 7);
    p62_assert("base-typed dynamic dispatch", p62_speak(p62_as_base(child)) == "child");
    p62_assert("dynamic method arguments", p62_score(p62_as_base(child), 5) == 12);
    p62_assert("lexical super dispatch", grand.speak() == "child");
    p62_assert("nested super dispatch", grand.score(2) == 10);
    p62_assert("object captured by closure",
        (let captured = p62_capture(p62_as_base(child)) in captured(Unit)) == "child");
    p62_assert("static dispatch", P62Child.category() == "portable");
    p62_assert("safe descendant downcast",
        p62_downcast_name(downcast(P62Child, p62_grand_as_base())) == "Grace");
};
