/// Independent nullary-layout coverage through parameters, returned values,
/// and nested parameterized sums.

instance Eq(Maybe(a)) = derive;

function c31_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function c31_none() : Maybe(Maybe(Int)) = Just(Nothing);

function c31_same(left:Maybe(Maybe(Int)), right:Maybe(Maybe(Int))) : Bool =
    left == right;

function run_all() : Eff { console:Console } Unit = action {
    c31_assert("returned nested nullary", c31_none() == Just(Nothing));
    c31_assert("nested nullary parameters", c31_same(c31_none(), Just(Nothing)));
    c31_assert("mixed nested parameters", not(c31_same(c31_none(), Just(Just(1)))));
    c31_assert("outer nullary differs", c31_none() != Nothing);
    c31_assert("nested nullaries",
        (Just(Nothing) : Maybe(Maybe(Int))) == Just(Nothing));
    c31_assert("nested nullary and payload differ",
        (Just(Nothing) : Maybe(Maybe(Int))) != Just(Just(1)));
};
