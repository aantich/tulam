/// Phase 3 source acceptance: flat finite tuple values and labelled telescopes.

function p43_assert_int(name:String, actual:Int, expected:Int) : Eff { console:Console } Unit = action {
    if actual == expected
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function p43_assert_str(name:String, actual:String, expected:String) : Eff { console:Console } Unit = action {
    if actual == expected
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function p43_accept_anonymous(tuple:Int * String * Bool) : Int = 3;

function p43_make_named() : (number:Int) * (label:String) * (ready:Bool) =
    {number=42, label="telescope", ready=True};

function p43_number(tuple:(number:Int) * (label:String) * (ready:Bool)) : Int =
    tuple.number;

function p43_label(tuple:(number:Int) * (label:String) * (ready:Bool)) : String =
    tuple.label;

function p43_nested() : (pair:(left:Int) * (right:Int)) * (label:String) =
    {pair={left=20, right=22}, label="nested"};

function p43_nested_sum(tuple:(pair:(left:Int) * (right:Int)) * (label:String)) : Int =
    tuple.pair.left + tuple.pair.right;

function p43_reorder(tuple:(x:Int) * (y:Int) * (z:Int)) : (z:Int) * (x:Int) * (y:Int) =
    {z=tuple.z, x=tuple.x, y=tuple.y};

function p43_sum(tuple:(x:Int) * (y:Int) * (z:Int)) : Int =
    tuple.x + tuple.y + tuple.z;

function p43_sum_reordered(tuple:(z:Int) * (x:Int) * (y:Int)) : Int =
    tuple.z + tuple.x + tuple.y;

function run_all() : Eff { console:Console } Unit = action {
    putStrLn("=== Phase 3 Telescope Values ===");
    p43_assert_int("anonymous flat arity", p43_accept_anonymous({1, "two", True}), 3);
    p43_assert_int("first labelled projection", p43_number(p43_make_named()), 42);
    p43_assert_str("middle labelled projection", p43_label(p43_make_named()), "telescope");
    p43_assert_int("explicit nested product", p43_nested_sum(p43_nested()), 42);
    p43_assert_str("outer field after nesting", p43_nested().label, "nested");
    p43_assert_int("three-field sum", p43_sum({x=10, y=12, z=20}), 42);
    p43_assert_int("three-field reorder", p43_sum_reordered(p43_reorder({x=12, y=20, z=10})), 42);
    p43_assert_int("composition preserves arity", p43_number({number=p43_sum({x=1, y=2, z=39}), label="ok", ready=True}), 42);
    putStrLn("=== Done ===");
};
