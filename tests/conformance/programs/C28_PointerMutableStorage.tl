/// Aggregate array elements use the provider's pointer representation while
/// retaining the same generic MutableArray surface API.

type C28Cell = C28Empty + C28Value * stored:Int;

function c28_pointer_storage()
    : Eff { mutableArray:MutableArray(C28Cell) } Int = action {
    values <- newMutArray(2, C28Empty);
    mutWrite(values, 1, C28Value(42));
    cell <- mutRead(values, 1);
    match cell
        | C28Empty -> 0
        | C28Value(storedValue) -> storedValue
};

function c28_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all()
    : Eff { console:Console,
            mutableArray:MutableArray(C28Cell) } Unit = action {
    pointer_result <- c28_pointer_storage();
    c28_assert("ADT arrays preserve pointer-valued elements",
        pointer_result == 42);
};
