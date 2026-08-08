type P67Box(a:Type) = P67Box * item:a;
type P67Pair(a:Type, b:Type) = P67Pair * left:a * right:b;

instance Eq(P67Box(a)) = derive;
instance Eq(P67Pair(a, b)) = derive;
instance Show(P67Box(a)) = derive;
instance Ord(P67Box(a)) = derive;
instance Hashable(P67Box(a)) = derive;

function p67_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    p67_assert("inferred Eq field evidence", P67Box(2) == P67Box(2));
    p67_assert("multiple inferred requirements",
        P67Pair(2, "x") == P67Pair(2, "x"));
    p67_assert("derived show", show(P67Box(4)) == "P67Box(4)");
    p67_assert("derived order", compare(P67Box(1), P67Box(2)) == LessThan);
    p67_assert("derived hash", hash(P67Box(5)) == hash(P67Box(5)));
};
