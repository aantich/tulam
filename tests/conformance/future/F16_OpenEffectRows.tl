function f16_twice(f:a -> Eff { | e } a, item:a) : Eff { | e } a =
    f(f(item));

function run_all() : Unit = Unit;
