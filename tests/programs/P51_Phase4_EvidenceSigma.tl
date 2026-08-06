/// Phase 4 evidence captured into existential packages and carried through
/// fields, returns, higher-order consumers, and multiple hidden carriers.

algebra P51Render(a:Type) = {
    function p51_render(item:a) : String
};

instance P51Render(Int) = {
    function p51_render(item:Int) = show(item)
};

instance P51Render(Bool) = {
    function p51_render(item:Bool) = if item then "true" else "false"
};

type P51EvidencePackage = exists (a:Type).
    { item:a, render:a -> String };

type P51EvidencePair = exists (a:Type) (b:Type).
    { left:a, right:b, renderLeft:a -> String, renderRight:b -> String };

function p51_package[a:Type](item:a) : P51EvidencePackage
    requires P51Render(a) =
    { item=item, render=fn(element:a) : String = p51_render(element) };

function p51_pair[a:Type, b:Type](left:a, right:b) : P51EvidencePair
    requires P51Render(a), P51Render(b) = {
        left=left,
        right=right,
        renderLeft=fn(element:a) : String = p51_render(element),
        renderRight=fn(element:b) : String = p51_render(element)
    };

function p51_show(package:P51EvidencePackage) : String =
    unpack package as (a, payload) in payload.render(payload.item);

function p51_show_pair(package:P51EvidencePair) : String =
    unpack package as (a, payload) in
        concat(payload.renderLeft(payload.left), payload.renderRight(payload.right));

function p51_identity(package:P51EvidencePackage) : P51EvidencePackage = package;

function p51_consume(consumer:P51EvidencePackage -> String,
                     package:P51EvidencePackage) : String = consumer(package);

function p51_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    putStrLn("=== Phase 4 Evidence Sigma ===");
    p51_assert("Int evidence package", p51_show(p51_package(42)) == "42");
    p51_assert("Bool evidence package", p51_show(p51_package(True)) == "true");
    p51_assert("package returned", p51_show(p51_identity(p51_package(7))) == "7");
    p51_assert("higher-order package consumer", p51_consume(p51_show, p51_package(False)) == "false");
    p51_assert("multiple hidden carriers", p51_show_pair(p51_pair(4, True)) == "4true");
    putStrLn("=== Done ===");
};
