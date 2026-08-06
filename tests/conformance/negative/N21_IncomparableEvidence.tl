/// Overlapping heads are invalid when neither is strictly more specific.

structure N21Select(a:Type, b:Type) = {
    function n21_select(left:a, right:b) : String
};

instance N21Select(a, Int) = {
    function n21_select(left:a, right:Int) = "right"
};

instance N21Select(Int, b) = {
    function n21_select(left:Int, right:b) = "left"
};
