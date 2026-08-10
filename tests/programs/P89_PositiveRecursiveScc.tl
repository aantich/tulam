/// Recursive positivity acceptance: mutual SCCs and certified positive
/// container parameters must remain ordinary, executable Tulam programs.

type P89Even = P89EvenZero + P89EvenStep * previous:P89Odd;
type P89Odd = P89OddStep * previous:P89Even;

type P89Rose = P89RoseNode * children:Array(P89Rose);

function p89_is_zero(item:P89Even) : Bool = match
    | P89EvenZero -> True
    | P89EvenStep(_) -> False;

function p89_is_leaf(item:P89Rose) : Bool = match
    | P89RoseNode(children) -> size(children) == 0;

function p89_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    p89_assert("mutually recursive positive SCC", p89_is_zero(P89EvenZero));
    p89_assert("certified positive Array parameter",
        p89_is_leaf(P89RoseNode([])));
};
