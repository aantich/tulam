/// Canonical literal patterns: ordinary cases and composition with constructors.
function listCase(xs:List(Int)):Int = match xs
| [] -> 0
| [1,2] -> 12
| _ -> 99;
function nestedCase(xs:Maybe(List(Int))):Int = match xs
| Just * [3,4] -> 34
| _ -> 0;
function syntaxAssert(label:String, ok:Bool):Eff { console:Console } Unit = action {
    if ok then putStrLn(concat("  PASS: ",label)) else putStrLn(concat("  FAIL: ",label))
};
function run_all():Eff { console:Console } Unit = action {
    syntaxAssert("list literals and fallback", listCase([]) + listCase([1,2]) + listCase([7]) == 111);
    syntaxAssert("literal pattern inside constructor", nestedCase(Just([3,4])) == 34)
};
