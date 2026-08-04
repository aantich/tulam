primitive Lazy(a:Type);
function force(item:Lazy(a)) : a = intrinsic;

type F15Stream(a:Type) =
    F15Empty
  + F15More * head:a * ~tail:F15Stream(a);

function f15_head(~stream:F15Stream(a)) : Maybe(a) =
    match force(stream)
    | F15Empty -> Nothing
    | F15More * head * tail -> Just(head);

function run_all() : Unit = Unit;
