/// A semantic representation edge may be declared only once.

type N24Digit = N24Zero + N24One;

repr N24Digit as Int where {
    function toRepr(item:N24Digit) : Int = 0;
    function fromRepr(encoded:Int) : N24Digit = N24Zero
};

repr N24Digit as Int where {
    function toRepr(item:N24Digit) : Int = 1;
    function fromRepr(encoded:Int) : N24Digit = N24One
};
