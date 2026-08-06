/// An explicit evidence tag selects that alternative; it cannot fall back.

algebra N20Render(a:Type) = {
    function n20_render(item:a) : String
};

instance N20Render(Int) = {
    function n20_render(item:Int) = show(item)
};

function n20_missing_named() : String = n20_render[hexadecimal](15);
