/// Independent coverage for literal, precedence, spread, primitive, and
/// class-implements contracts.

primitive C15Opaque;

type C15Point = x:Int * y:Int;
type C15Point3 = ..C15Point * z:Int;

algebra C15Named(a:Type) = {
    function c15_name(item:a) : String
};

class C15Item(code:Int) implements C15Named(C15Item) = {
    function c15_name(self:C15Item) : String = "item"
};

function c15_apply(operation:(Int * Bool) -> Int,
                   pair:Int * Bool) : Int = operation(pair);

function c15_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    c15_assert("literal composition", concat("answer:", show(42)) == "answer:42");
    c15_assert("type precedence", c15_apply(fn(pair:Int * Bool) : Int = pair.0, {7, True}) == 7);
    c15_assert("field spread", C15Point3(2, 3, 4).x == 2);
    c15_assert("spread extension", C15Point3(2, 3, 4).z == 4);
    c15_assert("class implements algebra", c15_name(C15Item.new(42)) == "item");
};
