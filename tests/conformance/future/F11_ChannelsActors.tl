/// Channels, parallel combinators, and actors are ordinary typed APIs.

function f11_channel(scope:s) : Int =
    let {
        endpoints = channel(scope, 1);
        sender = endpoints.send;
        receiver = endpoints.receive;
        producer = spawn(scope, fn() = send(sender, 42));
        received = receive(receiver)
    } in received;

function f11_parallel(values:List(Int)) : Int =
    parFold(values, 0, fn(left, right) = left + right);

function f11_actor(scope:s) : ActorRef(Int) =
    actor(scope, 0, fn(state, message) = state + message);

function f11_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    f11_assert("channel in task scope", withScope(fn(scope) = f11_channel(scope)) == 42);
    f11_assert("parallel fold", f11_parallel(Cons(20, Cons(22, Nil))) == 42);
};
