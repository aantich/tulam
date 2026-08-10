/// Portable state effect and mutable-reference handler.
module Effect.State;

/// One installation owns one value type. Every state operation resumes exactly
/// once; abortive state behavior requires a different effect contract.
effect State(s:Type) requires Resumption(Linear) = {
    function get() : s;
    function put(item:s) : Unit;
    function modify(transform:s -> s) : Unit
};

handler RefState(initial:s) : State(s) = {
    let cell = newRef(initial);
    function get() = action {
        current <- readRef(cell);
        resume(current)
    };
    function put(item) = action {
        writeRef(cell, item);
        resume(Unit)
    };
    function modify(transform) = action {
        modifyRef(cell, transform);
        resume(Unit)
    }
};
