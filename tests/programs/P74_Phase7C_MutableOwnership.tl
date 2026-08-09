/// Phase 7C: pointer-valued Ref and MutArray updates retain new values, release
/// replaced values safely, and support cycle-candidate graphs.

type P74Cell = P74Empty + P74Value * stored:Int;
type P74Node = P74Node * item:Int * link:Ref(Maybe(P74Node));

function p74_cell_value(cell:P74Cell) : Int = match cell
    | P74Empty -> 0
    | P74Value(stored) -> stored;

function p74_cycle_value()
    : Eff { nodeRef:MutableRef(Maybe(P74Node)) } Int = action {
    link <- newRef(Nothing);
    writeRef(link, Just(P74Node(42, link)));
    stored <- readRef(link);
    match stored
        | Nothing -> 0
        | Just(found) -> found.item
};

function p74_ref_overwrite()
    : Eff { cellRef:MutableRef(P74Cell) } Int = action {
    reference <- newRef(P74Value(10));
    old <- readRef(reference);
    writeRef(reference, P74Value(32));
    current <- readRef(reference);
    p74_cell_value(old) + p74_cell_value(current)
};

function p74_array_overwrite()
    : Eff { cells:MutableArray(P74Cell) } Int = action {
    values <- newMutArray(2, P74Empty);
    mutWrite(values, 0, P74Value(12));
    alias <- mutRead(values, 0);
    mutWrite(values, 0, P74Value(30));
    current <- mutRead(values, 0);
    p74_cell_value(alias) + p74_cell_value(current)
};

function p74_string_ref()
    : Eff { labelRef:MutableRef(String) } Int = action {
    reference <- newRef("literal");
    prior <- readRef(reference);
    writeRef(reference, concat("dyn", "amic"));
    current <- readRef(reference);
    if prior == "literal"
    then if current == "dynamic" then 1 else 0
    else 0
};

function p74_string_array()
    : Eff { labels:MutableArray(String) } Int = action {
    values <- newMutArray(2, "static");
    prior <- mutRead(values, 0);
    mutWrite(values, 0, concat("man", "aged"));
    current <- mutRead(values, 0);
    if prior == "static"
    then if current == "managed" then 1 else 0
    else 0
};

function p74_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all()
    : Eff { console:Console, nodeRef:MutableRef(Maybe(P74Node)),
            cellRef:MutableRef(P74Cell), cells:MutableArray(P74Cell),
            labelRef:MutableRef(String), labels:MutableArray(String) } Unit = action {
    cycle <- p74_cycle_value();
    p74_assert("cycle-candidate mutable graph", cycle == 42);
    refSum <- p74_ref_overwrite();
    p74_assert("reference overwrite keeps prior alias valid", refSum == 42);
    arraySum <- p74_array_overwrite();
    p74_assert("array overwrite keeps prior alias valid", arraySum == 42);
    stringRef <- p74_string_ref();
    p74_assert("checked string reference owns static and managed values", stringRef == 1);
    stringArray <- p74_string_array();
    p74_assert("checked string array owns static and managed values", stringArray == 1);
    p74_assert("pointer mutable operations remain independent", cycle + refSum + arraySum == 126);
};
