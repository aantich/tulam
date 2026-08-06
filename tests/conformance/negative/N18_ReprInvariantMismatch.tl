/// A restricted repr invariant accepts storage and returns Bool.

type N18Digit = N18Zero + N18One;

repr N18Digit as Int where {
    function toRepr(item:N18Digit) : Int = 0;
    function fromRepr(encoded:Int) : N18Digit = N18Zero;
    invariant(item:N18Digit) = 0
};
