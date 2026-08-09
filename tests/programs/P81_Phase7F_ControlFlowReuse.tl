/// Native ownership optimization: independently owned values selected across
/// branches remain one linear token at the merge and can back later rebuilds.

type P81Box = P81Box * stored:Int * delta:Int;

function p81_rebuild(flag:Int, seed:Int) : P81Box =
    let selected = if flag == 0
        then P81Box(seed, 1)
        else P81Box(seed, 2) in
    match selected
        | P81Box(stored, delta) -> P81Box(stored + delta, delta);

function p81_stored(box:P81Box) : Int = match box
    | P81Box(stored, _delta) -> stored;

function p81_delta(box:P81Box) : Int = match box
    | P81Box(_stored, delta) -> delta;

function p81_loop(remaining:Int, flag:Int, total:Int) : Int =
    if remaining <= 0 then total else
    p81_loop(remaining - 1, 1 - flag,
        p81_stored(p81_rebuild(flag, total)));

function p81_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit =
    let first = p81_rebuild(0, 10) in
    let second = p81_rebuild(1, 10) in action {
    p81_assert("left branch rebuild", p81_stored(first) == 11);
    p81_assert("right branch rebuild", p81_stored(second) == 12);
    p81_assert("branch payload survives merge",
        p81_delta(first) + p81_delta(second) == 3);
    p81_assert("repeated merged ownership", p81_loop(2000, 0, 0) == 3000);
    p81_assert("independent rebuilt values compose",
        p81_stored(first) + p81_stored(second) == 23);
    };
