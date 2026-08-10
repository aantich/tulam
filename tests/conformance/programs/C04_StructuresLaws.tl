/// General structures, aliases, inheritance, requirements, instances, and laws.

structure C04Named(a:Type) = {
    function c04_name(item:a) : String
};

algebra C04Identity(a:Type) = {
    function c04_identity(item:a) : a;
    law identity(item:a) = c04_identity(item) === item
};

trait C04Twice(a:Type) extends C04Identity(a) = {
    function c04_twice(item:a) : a;
    law twice(item:a) = c04_twice(item) === c04_identity(c04_identity(item))
};

morphism C04Forward(a:Type, b:Type) = {
    function c04_forward(item:a) : b
};

bridge C04RoundTrip(a:Type, b:Type) = {
    function c04_backward(item:b) : a;
    law roundTrip(item:a) = c04_backward(c04_forward(item)) === item
};

instance C04Named(Int) = {
    function c04_name(item:Int) = show(item)
};

instance C04Identity(Int) = {
    function c04_identity(item:Int) = item
};

instance C04Twice(Int) = {
    function c04_identity(item:Int) = item;
    function c04_twice(item:Int) = item
};

type C04InheritedCarrier = C04InheritedValue * payload:Int;

// No C04Identity(C04InheritedCarrier) declaration exists. The C04Twice
// evidence must provide its inherited C04Identity contract canonically.
instance C04Twice(C04InheritedCarrier) = {
    function c04_identity(item:C04InheritedCarrier) = item;
    function c04_twice(item:C04InheritedCarrier) = item
};

function c04_inherited_value(item:C04InheritedCarrier) : Int = match
    | C04InheritedValue(payload) -> payload;

instance C04Forward(Int, String) as decimal = {
    function c04_forward(item:Int) = show(item)
};

instance C04Forward(Int, String) = {
    function c04_forward(item:Int) = show(item)
};

instance C04RoundTrip(Int, String) = {
    function c04_forward(item:Int) = show(item);
    function c04_backward(item:String) = 42
};

function c04_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    c04_assert("general structure", c04_name(9) == "9");
    c04_assert("algebra instance", c04_identity(7) == 7);
    c04_assert("trait alias", c04_twice(6) == 6);
    c04_assert("inherited evidence projection",
        c04_inherited_value(c04_identity(C04InheritedValue(13))) == 13);
    c04_assert("named morphism instance", c04_forward[decimal](12) == "12");
    c04_assert("bridge alias", c04_backward("ignored") == 42);
};
