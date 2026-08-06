/// Phase 3 source acceptance: existential packages, hidden witness layouts,
/// multiple witnesses, and higher-order abstraction.

type P45Opaque = exists (a:Type). a;

type P45Rendered = exists (a:Type).
    { item:a, render:a -> String };

type P45Pair = exists (a:Type) (b:Type).
    { left:a, right:b, render:a -> b -> String };

function p45_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function p45_opaque() : P45Opaque = 42;

function p45_discard(package:P45Opaque) : Int =
    unpack package as (a, item) in 1;

function p45_rendered(input:Int) : P45Rendered =
    { item=input, render=fn(item:Int) : String = show(item) };

function p45_render(package:P45Rendered) : String =
    unpack package as (a, payload) in payload.render(payload.item);

function p45_identity(package:P45Rendered) : P45Rendered = package;

function p45_pair(left:Int, right:Int) : P45Pair =
    {
        left=left,
        right=right,
        render=fn(x:Int, y:Int) : String = show(x + y)
    };

function p45_render_pair(package:P45Pair) : String =
    unpack package as (a, payload) in payload.render(payload.left, payload.right);

function p45_apply(consumer:P45Pair -> String, package:P45Pair) : String =
    consumer(package);

function run_all() : Eff { console:Console } Unit = action {
    putStrLn("=== Phase 3 Existential Packages ===");
    p45_assert("scalar payload witness", p45_discard(p45_opaque()) == 1);
    p45_assert("record payload", p45_render(p45_rendered(42)) == "42");
    p45_assert("package returned through function", p45_render(p45_identity(p45_rendered(7))) == "7");
    p45_assert("multiple hidden witnesses", p45_render_pair(p45_pair(20, 22)) == "42");
    p45_assert("higher-order package consumer", p45_apply(p45_render_pair, p45_pair(40, 2)) == "42");
    putStrLn("=== Done ===");
};
