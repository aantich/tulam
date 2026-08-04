algebra N12Named(a:Type) = {
    function n12_name(item:a) : String
};

instance N12Named(Int) = {
    function n12_name(item:Int) = "first"
};

instance N12Named(Int) = {
    function n12_name(item:Int) = "second"
};

function n12_ambiguous() : String = n12_name(1);
