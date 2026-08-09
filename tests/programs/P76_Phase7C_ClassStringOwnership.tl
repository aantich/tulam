/// Phase 7C: dynamic strings remain owned through class fields, inheritance,
/// base-typed dispatch, aliases, closures, and repeated short-lived objects.

class P76Label(prefix:String, text:String) = {
    function render(self:Self) : String = concat(self.prefix, self.text)
};

class P76Decorated(suffix:String) extends P76Label = {
    override function render(self:Self) : String =
        concat(super.render(), self.suffix)
};

function p76_as_label(item:P76Decorated) : P76Label = item;

function p76_capture(item:P76Label) : Unit -> String =
    fn(_unit:Unit) : String = item.render();

function p76_object_total(n:Int) : Int =
    if n <= 0 then 0
    else let item = P76Decorated.new("item=", show(n), "!") in
        if item.render() == concat(concat("item=", show(n)), "!")
        then n + p76_object_total(n - 1)
        else 10000;

function p76_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit =
    let dynamic = concat("tuple", "-lambda") in
    let item = P76Decorated.new("<", dynamic, ">") in
    let base = p76_as_label(item) in
    let captured = p76_capture(base) in action {
    p76_assert("dynamic string composition", dynamic == "tuple-lambda");
    p76_assert("class retains dynamic string field", item.text == "tuple-lambda");
    p76_assert("derived dispatch builds managed result", base.render() == "<tuple-lambda>");
    p76_assert("class captured with string fields", captured(Unit) == "<tuple-lambda>");
    p76_assert("repeated class and string reclamation", p76_object_total(12) == 78);
    };
