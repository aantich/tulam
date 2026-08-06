/// A repr conversion must connect exactly the declared endpoint types.

type N16Digit = N16Zero + N16One;

repr N16Digit as Int where {
    function toRepr(item:Int) : Int = item;
    function fromRepr(encoded:Int) : N16Digit = N16Zero
};
