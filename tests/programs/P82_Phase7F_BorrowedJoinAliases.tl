/// Native ownership optimization: branch joins over borrowed inputs must not
/// consume either source alias while constructing an independent result.

type P82Cell = P82Cell * stored:Int;

function p82_selected_stored(depth:Int, flag:Int,
                             left:P82Cell, right:P82Cell) : Int =
    if depth <= 0 then
        let selected = if flag == 0 then left else right in
        match selected | P82Cell(stored) -> stored
    else p82_selected_stored(depth - 1, flag, left, right);

function p82_stored(cell:P82Cell) : Int = match cell
    | P82Cell(stored) -> stored;

function p82_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit =
    let left = P82Cell(10) in
    let right = P82Cell(20) in action {
    p82_assert("left source alias survives", p82_stored(left) == 10);
    p82_assert("right source alias survives", p82_stored(right) == 20);
    p82_assert("left borrowed join selects without consuming",
        p82_selected_stored(2, 0, left, right) == 10);
    p82_assert("right borrowed join selects without consuming",
        p82_selected_stored(2, 1, left, right) == 20);
    p82_assert("borrowed joins compose with surviving aliases",
        p82_selected_stored(1, 0, left, right)
            + p82_selected_stored(1, 1, left, right)
            + p82_stored(left) + p82_stored(right) == 60);
    };
