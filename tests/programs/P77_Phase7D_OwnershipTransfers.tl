/// Phase 7D: ordinary mutable-array programs exercise direct slot ownership
/// transfer while preserving aliases and replacement semantics.

type P77Cell = P77Empty + P77Value * stored:Int;

function p77_value(cell:P77Cell) : Int = match cell
    | P77Empty -> 0
    | P77Value(stored) -> stored;

function p77_move_once()
    : Eff { cells:MutableArray(P77Cell) } Int = action {
    cells <- newMutArray(3, P77Empty);
    mutWrite(cells, 0, P77Value(42));
    moved <- mutRead(cells, 0);
    mutWrite(cells, 0, P77Empty);
    mutWrite(cells, 1, moved);
    source <- mutRead(cells, 0);
    destination <- mutRead(cells, 1);
    p77_value(source) + p77_value(destination)
};

function p77_rotate(remaining:Int, source:Int, destination:Int,
                    cells:MutArray(P77Cell))
    : Eff { cells:MutableArray(P77Cell) } Unit =
    if remaining == 0 then Unit else action {
        moved <- mutRead(cells, source);
        mutWrite(cells, source, P77Empty);
        mutWrite(cells, destination, moved);
        p77_rotate(remaining - 1, destination, source, cells)
    };

function p77_repeated_moves()
    : Eff { cells:MutableArray(P77Cell) } Int = action {
    cells <- newMutArray(2, P77Empty);
    mutWrite(cells, 0, P77Value(21));
    p77_rotate(200, 0, 1, cells);
    left <- mutRead(cells, 0);
    right <- mutRead(cells, 1);
    p77_value(left) + p77_value(right)
};

function p77_alias_survives()
    : Eff { cells:MutableArray(P77Cell) } Int = action {
    cells <- newMutArray(1, P77Value(9));
    alias <- mutRead(cells, 0);
    mutWrite(cells, 0, P77Value(33));
    current <- mutRead(cells, 0);
    p77_value(alias) + p77_value(current)
};

function p77_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all()
    : Eff { console:Console, cells:MutableArray(P77Cell) } Unit = action {
    once <- p77_move_once();
    repeated <- p77_repeated_moves();
    aliased <- p77_alias_survives();
    p77_assert("owned slot moves exactly once", once == 42);
    p77_assert("repeated ownership moves preserve value", repeated == 21);
    p77_assert("replaced slot keeps prior alias alive", aliased == 42);
    p77_assert("transfer and alias paths compose", once + aliased == 84);
    p77_assert("long move sequence remains bounded", repeated + once == 63);
};
