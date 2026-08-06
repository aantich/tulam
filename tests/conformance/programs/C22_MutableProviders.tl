/// Native target providers must implement parameterized mutable effects with
/// the same typed surface contract as portable handlers.

function c22_ref_roundtrip()
    : Eff { mutableRef:MutableRef(Int) } Int = action {
    r <- newRef(4);
    writeRef(r, 11);
    readRef(r)
};

function c22_triple(x:Int) : Int = x * 3;

function c22_ref_higher_order()
    : Eff { mutableRef:MutableRef(Int) } Int = action {
    r <- newRef(5);
    modifyRef(r, c22_triple);
    readRef(r)
};

function c22_array_roundtrip()
    : Eff { mutableArray:MutableArray(Int) } Int = action {
    values <- newMutArray(3, 1);
    mutWrite(values, 1, 9);
    item <- mutRead(values, 1);
    length <- mutLength(values);
    item + length
};

function c22_parameterized_float()
    : Eff { mutableRefFloat:MutableRef(Float64),
            mutableArrayFloat:MutableArray(Float64) } Float64 = action {
    r <- newRef(1.5);
    writeRef(r, 2.5);
    values <- newMutArray(2, 0.5);
    item <- readRef(r);
    mutWrite(values, 1, item);
    mutRead(values, 1)
};

function c22_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all()
    : Eff { console:Console, mutableRef:MutableRef(Int),
            mutableArray:MutableArray(Int), mutableRefFloat:MutableRef(Float64),
            mutableArrayFloat:MutableArray(Float64) } Unit = action {
    ref_result <- c22_ref_roundtrip();
    c22_assert("native mutable reference round trip", ref_result == 11);
    higher_order_result <- c22_ref_higher_order();
    c22_assert("native mutable reference accepts an update lambda", higher_order_result == 15);
    array_result <- c22_array_roundtrip();
    c22_assert("native mutable array preserves values and length", array_result == 12);
    float_result <- c22_parameterized_float();
    c22_assert("mutable providers preserve their Float64 parameter", float_result == 2.5);
};
