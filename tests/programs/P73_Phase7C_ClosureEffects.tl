/// Phase 7C: captured aggregates and handler continuations preserve ownership
/// across higher-order calls, recursive effects, return, and finalization.

type P73Payload = P73Payload * label:String * values:List(Int);

function p73_sum(items:List(Int)) : Int = match items
    | Nil -> 0
    | Cons(head, tail) -> head + p73_sum(tail);

function p73_reader(payload:P73Payload) : Int -> String =
    fn(offset:Int) : String = concat(payload.label, show(p73_sum(payload.values) + offset));

function p73_apply_twice(f:Int -> String, first:Int, second:Int) : String =
    concat(f(first), f(second));

effect P73Tick requires Resumption(Linear) = {
    function p73_tick(payload:P73Payload) : P73Payload
};

handler P73TickHandler : P73Tick = {
    return(payload) = payload;
    finally() = putStrLn("  closure/effect ownership finalized");
    function p73_tick(payload) = resume(payload)
};

function p73_effect_loop(n:Int, payload:P73Payload)
    : Eff { tick:P73Tick } P73Payload =
    if n <= 0 then payload else action {
        next <- p73_tick(payload);
        p73_effect_loop(n - 1, next)
    };

function p73_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit =
    let payload = P73Payload("value=", Cons(10, Cons(20, Cons(12, Nil)))) in
    let reader = p73_reader(payload) in action {
    p73_assert("captured aggregate first call", reader(0) == "value=42");
    p73_assert("captured aggregate retained", reader(1) == "value=43");
    p73_assert("captured closure passed higher order",
        p73_apply_twice(reader, 0, 1) == "value=42value=43");
    handled <- handle p73_effect_loop(4, payload) with P73TickHandler;
    p73_assert("aggregate crosses recursive handler", p73_sum(handled.values) == 42);
    p73_assert("source survives handler alias", p73_sum(payload.values) == 42);
    };
