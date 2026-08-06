/// A constrained operation cannot be called when no canonical evidence exists.

algebra N19Render(a:Type) = {
    function n19_render(item:a) : String
};

instance N19Render(Bool) = {
    function n19_render(item:Bool) = if item then "true" else "false"
};

function n19_missing() : String = n19_render(1);
