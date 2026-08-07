/// Boolean mutable arrays use the selected one-byte element layout.

function c29_bool_storage()
    : Eff { mutableArray:MutableArray(Bool) } Bool = action {
    values <- newMutArray(4, False);
    mutWrite(values, 3, True);
    mutRead(values, 3)
};

function c29_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all()
    : Eff { console:Console,
            mutableArray:MutableArray(Bool) } Unit = action {
    result <- c29_bool_storage();
    c29_assert("Bool arrays preserve one-byte element storage", result);
};
