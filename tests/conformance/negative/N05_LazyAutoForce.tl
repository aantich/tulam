primitive Lazy(a:Type);
function delay(body:Unit -> a) : Lazy(a) = intrinsic;

function n05_bad(item:Lazy(Int)) : Int = item + 1;
