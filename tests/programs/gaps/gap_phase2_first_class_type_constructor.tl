/// Known implementation gap: higher-kinded declarations check, but passing a
/// type constructor as a first-class runtime-reachable argument is incomplete.
function p41_gap_keep_constructor(f:Type1, item:f(Int)) : f(Int) = item;

function run_all() : Maybe(Int) =
    p41_gap_keep_constructor(Maybe, Just(17));
