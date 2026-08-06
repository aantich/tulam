/// Complete class surface: construction, inheritance, modifiers, Self, and algebra evidence.

algebra C08Described(a:Type) = {
    function c08_describe(item:a) : String
};

abstract class C08Entity(name:String) = {
    function describe(self:Self) : String
};

sealed class C08User(level:Int) extends C08Entity("user") implements C08Described(C08User) = {
    override function describe(self:Self) : String = self.name;
    final function rank(self:Self) : Int = self.level;
    static function category() : String = "account";
    function c08_describe(self:C08User) : String = self.describe()
};

function c08_as_entity(item:C08User) : C08Entity = item;

function c08_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    c08_assert("construction and field", C08User.new("Ada", 7).level == 7);
    c08_assert("override dispatch", c08_as_entity(C08User.new("Ada", 7)).describe() == "Ada");
    c08_assert("final method", C08User.new("Ada", 7).rank() == 7);
    c08_assert("static method", C08User.category() == "account");
    c08_assert("implements algebra", c08_describe(C08User.new("Ada", 7)) == "Ada");
};
