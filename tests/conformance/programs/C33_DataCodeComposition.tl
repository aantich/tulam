/// Independent DataCode coverage: field TypeCode replacement, constructor
/// removal, and constructor addition compose without exposing target layout.

type C33Source = C33Old * payload:Int + C33Gone;

function c33_schema(code:DataCode(Unit, Z)) : DataCode(Unit, Z) =
    addNullaryConstructor(
        dropConstructor(
            replaceFieldType(
                renameConstructor(
                    renameDataType(code, "C33Generated"),
                    "C33Old", "C33Text"),
                "C33Text", "payload", typeCode(reflect(String))),
            "C33Gone"),
        "C33Empty");

type C33Generated = c33_schema(dataCode(reflect(C33Source)));

instance Eq(C33Generated) = derive;

function c33_payload(item:C33Generated) : String = match item
    | C33Text(text) -> text
    | C33Empty -> "empty";

function c33_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    c33_assert("replaced field type", c33_payload(C33Text("hello")) == "hello");
    c33_assert("added constructor", c33_payload(C33Empty) == "empty");
    c33_assert("generated equality", C33Text("x") == C33Text("x"));
    c33_assert("generated inequality", C33Text("x") != C33Text("y"));
    c33_assert("constructor inequality", C33Text("empty") != C33Empty);
};
