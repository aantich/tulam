/// Scope-indexed tasks, STM, channels, parallel combinators, and actors compose
/// as ordinary typed library APIs.

function f26_transaction(cell:TVar(Int)) : Int =
    atomically(fn(tx) =
        let current = readTVar(tx, cell) in
        let ignored = writeTVar(tx, cell, current + 1) in
        current + 1);

function f26_scoped() : Int = withScope(fn(scope) =
    let {
        endpoints = channel(scope, 1);
        producer = spawn(scope, fn() = send(endpoints.send, 40));
        received = receive(endpoints.receive);
        worker = actor(scope, 0, fn(state, message) = state + message)
    } in received + await(spawn(scope, fn() = parFold(Cons(1, Cons(1, Nil)), 0,
        fn(left, right) = left + right))));

function f26_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    f26_assert("concurrency composition", f26_scoped() == 42);
};
