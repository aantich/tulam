/// A semantic type may not have two defaults in one selection context.

type N17Digit = N17Zero + N17One;

repr N17Digit as Int default where {
    function toRepr(item:N17Digit) : Int = 0;
    function fromRepr(encoded:Int) : N17Digit = N17Zero
};

repr N17Digit as String default where {
    function toRepr(item:N17Digit) : String = "zero";
    function fromRepr(encoded:String) : N17Digit = N17Zero
};
