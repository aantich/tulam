/// Exact row labels distinguish repeated installations of one effect contract.
/// Qualified operations remain exact when passed as higher-order values.

effect C44Transform = {
    function c44_transform(item:Int) : Int
};

handler C44Add(amount:Int) : C44Transform = {
    function c44_transform(item) = resume(item + amount)
};

function c44_pair()
    : Eff { left:C44Transform, right:C44Transform } Int = action {
    leftValue <- left.c44_transform(3);
    rightValue <- right.c44_transform(1);
    leftValue * 10 + rightValue
};

function c44_higher_order()
    : Eff { left:C44Transform, right:C44Transform } Int = action {
    leftValue <- 3 |> left.c44_transform;
    rightValue <- 1 |> right.c44_transform;
    leftValue * 10 + rightValue
};

function c44_one() : Eff { selected:C44Transform } Int =
    selected.c44_transform(40);

function c44_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    c44_assert("same contract uses exact labels",
        (handle c44_pair() with {
            left = C44Add(1),
            right = C44Add(1)
        }) == 42);
    c44_assert("qualified operation values retain their slots",
        (handle c44_higher_order() with {
            left = C44Add(1),
            right = C44Add(1)
        }) == 42);
    c44_assert("single labelled installation",
        (handle c44_one() with { selected = C44Add(2) }) == 42);
};
