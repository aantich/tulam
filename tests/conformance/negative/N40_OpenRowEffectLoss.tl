/// A higher-order function cannot discard its callback's open effect tail.

function n40_drops_row(f:a -> Eff { | e } a, item:a) : a = f(item);
