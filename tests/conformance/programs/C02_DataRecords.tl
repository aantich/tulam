/// ADTs, products, field spread, named construction, update, and GADTs.

function c02_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

type C02Void;
type C02Color = C02Red + C02Green + C02Blue;
type C02Maybe(a:Type) = C02Nothing + C02Just * payload:a;
type C02Point = x:Int * y:Int;
type C02Point3 = ..C02Point * z:Int;

type C02Vec(a:Type, n:Nat) =
    C02VNil : C02Vec(a, Z)
  + C02VCons * head:a * tail:C02Vec(a, n) : C02Vec(a, Succ(n));

type C02Sized(a:Type) = size:Nat * values:C02Vec(a, size);

function c02_color_code(color:C02Color) : Int = match color
    | C02Red -> 1
    | C02Green -> 2
    | C02Blue -> 3;

function c02_maybe_value(item:C02Maybe(Int)) : Int = match item
    | C02Nothing -> 0
    | C02Just * payload -> payload;

function c02_vec_size(vector:C02Vec(a, n)) : Int = match vector
    | C02VNil -> 0
    | C02VCons * head * tail -> 1 + c02_vec_size(tail);

function run_all() : Eff { console:Console } Unit = action {
    c02_assert("enumeration", c02_color_code(C02Green) == 2);
    c02_assert("sum field", c02_maybe_value(C02Just(9)) == 9);
    c02_assert("implicit constructor", C02Point(3, 4).x == 3);
    c02_assert("named construction", C02Point { y = 8, x = 7 }.y == 8);
    c02_assert("record update", C02Point(1, 2) { x = 5 }.x == 5);
    c02_assert("field spread", C02Point3(2, 3, 4).z == 4);
    c02_assert("GADT construction", c02_vec_size(C02VCons(1, C02VNil)) == 1);
    c02_assert("dependent field", C02Sized(Succ(Z), C02VCons(4, C02VNil)).size == Succ(Z));
};
