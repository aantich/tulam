/// Normative future-valid syntax: anonymous tuple fields use numeric projection.

function f22_third(tuple:Int * Int * Int) : Int = tuple.2;

function run_all() : Unit = action {
    if f22_third({7, 11, 42}) == 42
    then putStrLn("  PASS: numeric tuple projection")
    else putStrLn("  FAIL: numeric tuple projection");
};
