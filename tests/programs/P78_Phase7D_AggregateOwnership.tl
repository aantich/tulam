/// Phase 7D: local immediate aggregates, nested constructors, and recursive
/// projection exercise scalar replacement and owned-open fallbacks.

type P78Point = P78Point * x:Int * y:Int * z:Int;
type P78Tree = P78Leaf * label:String * item:Int
    + P78Branch * label:String * left:P78Tree * right:P78Tree;

function p78_point_sum(seed:Int) : Int =
    let point = P78Point(seed, seed + 1, seed + 2) in
    point.x + point.y + point.z;

function p78_tree_sum(tree:P78Tree) : Int = match tree
    | P78Leaf(_label, item) -> item
    | P78Branch(_label, left, right) ->
        p78_tree_sum(left) + p78_tree_sum(right);

function p78_label_size(tree:P78Tree) : Int = match tree
    | P78Leaf(label, _value) -> length(label)
    | P78Branch(label, left, right) ->
        length(label) + p78_label_size(left) + p78_label_size(right);

function p78_map(tree:P78Tree) : P78Tree = match tree
    | P78Leaf(label, item) -> P78Leaf(concat(label, "!"), item + 1)
    | P78Branch(label, left, right) ->
        P78Branch(concat(label, "!"), p78_map(left), p78_map(right));

function p78_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit =
    let tree = P78Branch("r", P78Leaf("a", 10),
        P78Branch("b", P78Leaf("c", 20), P78Leaf("d", 12))) in
    let mapped = p78_map(tree) in action {
    p78_assert("local immediate aggregate", p78_point_sum(5) == 18);
    p78_assert("recursive owned projection", p78_tree_sum(tree) == 42);
    p78_assert("managed fields remain valid", p78_label_size(tree) == 5);
    p78_assert("reconstruction keeps source valid",
        p78_tree_sum(tree) + p78_tree_sum(mapped) == 87);
    p78_assert("managed reconstruction transforms every label",
        p78_label_size(mapped) == 10);
    };
