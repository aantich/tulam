/// Anonymous tuple fields use zero-based numeric projection.

function f22_third(tuple:Int * Int * Int) : Int = tuple.2;

function run_all() : Eff { console:Console } Unit = action {
    if f22_third({7, 11, 42}) == 42
    then putStrLn("  PASS: numeric tuple projection")
    else putStrLn("  FAIL: numeric tuple projection");
};
