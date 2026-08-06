/// Lazy expression sugar composes with lazy fields and lazy binders without
/// implicit forcing.

primitive Lazy(a:Type);
function force(item:Lazy(a)) : a = intrinsic;

type F24Stream(a:Type) =
    F24End
  + F24Next * head:a * ~tail:F24Stream(a);

function f24_head(~stream:F24Stream(a)) : Maybe(a) =
    match force(stream)
    | F24End -> Nothing
    | F24Next * head * tail -> Just(head);

function run_all() : Eff { console:Console } Unit = action {
    if f24_head(~F24Next(42, ~F24End)) == Just(42)
    then putStrLn("  PASS: lazy composition")
    else putStrLn("  FAIL: lazy composition");
};
