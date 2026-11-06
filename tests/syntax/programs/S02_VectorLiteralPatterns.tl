/// Canonical literal patterns: vector literals inside a flat telescope pattern.
function vectorCase(input) = match input
| <1,2> -> 12
| _ -> 0;
function tupleCase(input) = match input
| {<3,4>, 5} -> 39
| _ -> 0;
function syntaxAssert(label:String, ok:Bool):Eff { console:Console } Unit = action {
    if ok then putStrLn(concat("  PASS: ",label)) else putStrLn(concat("  FAIL: ",label))
};
function run_all():Eff { console:Console } Unit = action {
    syntaxAssert("vector literals and fallback", vectorCase(<1,2>) + vectorCase(<9,8>) == 12);
    syntaxAssert("literal in flat tuple pattern", tupleCase({<3,4>,5}) == 39)
};
