/// Phase 1 source acceptance: every used expression must cross closed Stage-R.

function p40_bool_eq(a:Bool, b:Bool) : Bool = match
    | True, True -> True
    | False, False -> True
    | _, _ -> False;

function p40_assert_int(name:String, actual:Int, expected:Int) : Eff { console:Console } Unit = action {
    if actual == expected
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function p40_assert_bool(name:String, actual:Bool, expected:Bool) : Eff { console:Console } Unit = action {
    if p40_bool_eq(actual, expected)
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function p40_assert_str(name:String, actual:String, expected:String) : Eff { console:Console } Unit = action {
    if actual == expected
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

type P40Envelope(a:Type) = P40Envelope * payload:a * sequence:Int;

function p40_map_envelope(f:a -> b, item:P40Envelope(a)) : P40Envelope(b) = match item
    | P40Envelope(element, sequence) -> P40Envelope(f(element), sequence);

function p40_payload(item:P40Envelope(a)) : a = match item
    | P40Envelope(element, _) -> element;

class P40Counter(seed:Int) = {
    function read(self:P40Counter) : Int = self.seed;
    function advance(self:P40Counter, amount:Int) : Int = amount
};

class P40DoubleCounter() extends P40Counter = {
    override function advance(self:P40DoubleCounter, amount:Int) : Int =
        super.advance(amount)
};

function p40_apply(f:Int -> Int, argument:Int) : Int = f(argument);

function p40_choose(flag:Bool, left:Int, right:Int) : Int =
    match flag | True -> left | False -> right;

function p40_recursive(n:Int) : Int =
    if n <= 0 then 0 else 2 + p40_recursive(n - 1);

function p40_test_direct() : Int = p40_apply(fn(x) = x + 1, 41);
function p40_test_intrinsic() : Int = 20 + 22;
function p40_test_evidence() : Bool = (17 : Int) == 17;
function p40_test_return_dispatch() : String = show(123 : Int);
function p40_test_constructor() : Int = p40_payload(P40Envelope(9, 4));
function p40_test_polymorphic() : Int =
    p40_payload(p40_map_envelope(fn(x) = x * 3, P40Envelope(7, 1)));
function p40_test_match() : Int = p40_choose(False, 10, 20);
function p40_test_typed() : Int = (40 : Int) + 2;
function p40_test_local() : Int =
    let { x = 5; twice(n:Int) : Int = n * 2; y = twice(x) } in y;
function p40_test_class_field() : Int = P40Counter.new(12).read();
function p40_test_method() : Int = P40Counter.new(12).advance(8);
function p40_test_super() : Int = P40DoubleCounter.new(10).advance(6);
function p40_test_capture() : Int =
    let offset : Int = 30 in p40_apply(fn(x) = x + offset, 12);
function p40_test_nested() : Bool = p40_choose(True, 1, 0) == 1;

function run_all() : Eff { console:Console } Unit = action {
    putStrLn("=== Phase 1 Closed Elaboration ===");
    p40_assert_int("direct call", p40_test_direct(), 42);
    p40_assert_int("semantic intrinsic call", p40_test_intrinsic(), 42);
    p40_assert_bool("evidence dispatch", p40_test_evidence(), True);
    p40_assert_str("return-directed dispatch", p40_test_return_dispatch(), "123");
    p40_assert_int("constructor", p40_test_constructor(), 9);
    p40_assert_int("polymorphic higher-order", p40_test_polymorphic(), 21);
    p40_assert_int("match expression", p40_test_match(), 20);
    p40_assert_int("typed expression", p40_test_typed(), 42);
    p40_assert_int("sequential local declarations", p40_test_local(), 10);
    p40_assert_int("recursive direct intent", p40_recursive(5), 10);
    p40_assert_int("class field", p40_test_class_field(), 12);
    p40_assert_int("method call", p40_test_method(), 8);
    p40_assert_int("override and super", p40_test_super(), 6);
    p40_assert_int("captured lambda", p40_test_capture(), 42);
    p40_assert_bool("nested elaboration", p40_test_nested(), True);
    putStrLn("=== Done ===");
};
