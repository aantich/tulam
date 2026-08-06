/// Closed rows are unordered, effects compose by union, and a computation with
/// fewer effects may be used where a wider row is allowed.

effect F28Left = {
    function f28_left(item:Int) : Int
};

effect F28Right = {
    function f28_right(item:Int) : Int
};

handler F28LeftOne : F28Left = {
    function f28_left(item) = resume(item + 1)
};

handler F28RightOne : F28Right = {
    function f28_right(item) = resume(item + 1)
};

function f28_declared_right_first(item:Int)
    : Eff { right:F28Right, left:F28Left } Int = action {
    left <- f28_left(item);
    f28_right(left)
};

function f28_declared_left_first(item:Int)
    : Eff { left:F28Left, right:F28Right } Int =
    f28_declared_right_first(item);

function f28_branch(flag:Bool, item:Int)
    : Eff { left:F28Left, right:F28Right } Int =
    if flag then f28_left(item) else f28_right(item);

function f28_widen_pure(item:Int) : Eff { left:F28Left } Int = item;

function f28_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    f28_assert("closed rows normalize by label",
        (handle (handle f28_declared_left_first(40) with F28LeftOne)
            with F28RightOne) == 42);
    f28_assert("branch rows use their union",
        (handle (handle f28_branch(True, 41) with F28LeftOne)
            with F28RightOne) == 42);
    f28_assert("pure computation widens into effect context",
        (handle f28_widen_pure(42) with F28LeftOne) == 42);
};
