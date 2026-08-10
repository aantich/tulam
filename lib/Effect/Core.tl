/// Core sequencing effect and its strict portable handler.
module Effect.Core;

/// Sequential execution of effectful computations.
/// In strict evaluation, sequencing evaluates the value before applying the
/// continuation. Explicit Lazy values are never forced implicitly.
effect Sequence = {
    function effectSeq(a:a, f:a -> b) : b;
    function effectBind(a:a, f:a -> b) : b
};

/// Explicit strict sequencing handler. The compiler normally closes action
/// sequencing directly, so this is not a default deployment handler.
handler StrictSequence : Sequence = {
    function effectSeq(a, f) = f(a);
    function effectBind(a, f) = f(a)
};
