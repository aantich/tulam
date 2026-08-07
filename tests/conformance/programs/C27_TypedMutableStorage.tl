/// Native mutable storage derives element width and representation from the
/// checked provider plan, including narrow scalars and pointer-valued ADTs.

function c27_float32(x:Float64) : Float32 =
    (convert(x) : Float32);

function c27_increment32(x:Float32) : Float32 =
    x + c27_float32(0.25);

function c27_float32_storage()
    : Eff { mutableRef:MutableRef(Float32),
            mutableArray:MutableArray(Float32) } Float32 = action {
    reference <- newRef(c27_float32(1.25));
    modifyRef(reference, c27_increment32);
    current <- readRef(reference);
    values <- newMutArray(3, c27_float32(0.5));
    mutWrite(values, 2, current);
    mutRead(values, 2)
};

function c27_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all()
    : Eff { console:Console,
            mutableRef:MutableRef(Float32),
            mutableArray:MutableArray(Float32) } Unit = action {
    float_result <- c27_float32_storage();
    c27_assert("Float32 refs and arrays preserve compact values",
        float_result == c27_float32(1.5));
};
