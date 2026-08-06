/// Concurrency remains ordinary, scope-indexed, effectful library code.

function f07_parallel() : Int =
    withScope(fn(scope) =
        let {
            left = spawn(scope, fn() = 20);
            right = spawn(scope, fn() = 22)
        } in await(left) + await(right));

function f07_transaction(cell:TVar(Int)) : Int =
    atomically(fn(tx) =
        let currentValue = readTVar(tx, cell) in
        let changed = currentValue + 1 in
        let ignored = writeTVar(tx, cell, changed) in
        changed);

function f07_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    f07_assert("structured task scope", f07_parallel() == 42);
};
