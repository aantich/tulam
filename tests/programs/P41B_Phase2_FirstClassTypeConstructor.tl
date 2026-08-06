/// Phase 2 regression: higher-kinded arguments remain semantic but erase at runtime.

function p41b_keep_constructor(f:Type -> Type, item:f(Int)) : f(Int) = item;

function p41b_unwrap(item:Maybe(Int)) : Int = match item
    | Nothing -> 0
    | Just(element) -> element;

function run_all() : Eff { console:Console } Unit = action {
    if p41b_unwrap(p41b_keep_constructor(Maybe, Just(42))) == 42
    then putStrLn("  PASS: first-class type constructor")
    else putStrLn("  FAIL: first-class type constructor");
};
