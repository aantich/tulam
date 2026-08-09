/// Phase 7C: owned aggregates remain valid through aliases, n-ary products,
/// repeated reads, and branch-local consumption.

type P71Tree = P71Leaf * item:Int
    + P71Branch * left:P71Tree * item:Int * right:P71Tree;

type P71Aliases = P71Aliases * first:P71Tree * second:P71Tree * third:P71Tree;

function p71_sum(tree:P71Tree) : Int = match tree
    | P71Leaf(item) -> item
    | P71Branch(left, item, right) -> p71_sum(left) + item + p71_sum(right);

function p71_size(tree:P71Tree) : Int = match tree
    | P71Leaf(_value) -> 1
    | P71Branch(left, _value, right) -> 1 + p71_size(left) + p71_size(right);

function p71_choose(tree:P71Tree, takeLeft:Bool) : Int = match tree
    | P71Leaf(item) -> item
    | P71Branch(left, item, right) ->
        if takeLeft then p71_sum(left) + item else p71_sum(right) + item;

function p71_alias_score(aliases:P71Aliases) : Int =
    p71_sum(aliases.first) + p71_size(aliases.second) + p71_sum(aliases.third);

function p71_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit =
    let tree = P71Branch(P71Leaf(10), 20, P71Branch(P71Leaf(5), 6, P71Leaf(1))) in action {
    p71_assert("recursive aggregate sum", p71_sum(tree) == 42);
    p71_assert("same owner observed twice", p71_sum(tree) + p71_sum(tree) == 84);
    p71_assert("branch-local left borrow", p71_choose(tree, True) == 30);
    p71_assert("branch-local right borrow", p71_choose(tree, False) == 32);
    p71_assert("same value retained in n-ary aggregate",
        p71_alias_score(P71Aliases(tree, tree, tree)) == 89);
    };
