// Source module loaded by the compiled REPL acceptance transcript.
type ReplChoice = ReplLeft * item:Int + ReplRight * item:Int;

function replChoose(flag:Bool, input:Int) : ReplChoice = match flag
    | True -> ReplLeft(input)
    | False -> ReplRight(input);

function replFoldChoice(choice:ReplChoice) : Int = match choice
    | ReplLeft(item) -> item
    | ReplRight(item) -> item + 1;

function replTupleTotal(items:{left:Int, middle:Int, right:Int}) : Int =
    items.left + items.middle + items.right;
