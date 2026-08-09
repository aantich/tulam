/// Phase 7C: recursive same-shape and shape-changing reconstruction must remain
/// semantically correct whether uniqueness reuse fires or allocation is used.

type P72Tree = P72Leaf * item:Int
    + P72Branch * left:P72Tree * item:Int * right:P72Tree;

function p72_map_tree(f:Int -> Int, tree:P72Tree) : P72Tree = match tree
    | P72Leaf(item) -> P72Leaf(f(item))
    | P72Branch(left, item, right) ->
        P72Branch(p72_map_tree(f, left), f(item), p72_map_tree(f, right));

function p72_sum_tree(tree:P72Tree) : Int = match tree
    | P72Leaf(item) -> item
    | P72Branch(left, item, right) ->
        p72_sum_tree(left) + item + p72_sum_tree(right);

function p72_map_list(f:Int -> Int, items:List(Int)) : List(Int) = match items
    | Nil -> Nil
    | Cons(head, tail) -> Cons(f(head), p72_map_list(f, tail));

function p72_filter_even(items:List(Int)) : List(Int) = match items
    | Nil -> Nil
    | Cons(head, tail) ->
        if mod(head, 2) == 0
        then Cons(head, p72_filter_even(tail))
        else p72_filter_even(tail);

function p72_sum_list(items:List(Int)) : Int = match items
    | Nil -> 0
    | Cons(head, tail) -> head + p72_sum_list(tail);

function p72_length(items:List(Int)) : Int = match items
    | Nil -> 0
    | Cons(_head, tail) -> 1 + p72_length(tail);

function p72_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit =
    let tree = P72Branch(P72Leaf(1), 2, P72Branch(P72Leaf(3), 4, P72Leaf(5))) in
    let items = Cons(1, Cons(2, Cons(3, Cons(4, Cons(5, Nil))))) in action {
    p72_assert("same-shape tree reconstruction",
        p72_sum_tree(p72_map_tree(fn(x:Int) : Int = x + 1, tree)) == 20);
    p72_assert("source survives shared reconstruction", p72_sum_tree(tree) == 15);
    p72_assert("same-shape list reconstruction",
        p72_sum_list(p72_map_list(fn(x:Int) : Int = x * 2, items)) == 30);
    p72_assert("shape-changing reconstruction", p72_sum_list(p72_filter_even(items)) == 6);
    p72_assert("shape-changing length", p72_length(p72_filter_even(items)) == 2);
    };
