/// Proper Sigma introduction/elimination and existential witness inference.

type F01Showable = exists (a:Type).
    { item:a, display:a -> String };

function f01_item() : F01Showable =
    { item = 42, display = fn(item:Int) : String = show(item) };

function f01_display(item:F01Showable) : String =
    unpack item as (a, payload) in payload.display(payload.item);

function f01_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    f01_assert("existential unpack", f01_display(f01_item()) == "42");
};
