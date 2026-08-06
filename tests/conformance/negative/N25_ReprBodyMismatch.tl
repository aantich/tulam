/// Conversion bodies are checked against their declared endpoint signatures.

type N25Digit = N25Zero + N25One;

repr N25Digit as Int where {
    function toRepr(item:N25Digit) : Int = N25Zero;
    function fromRepr(encoded:Int) : N25Digit = N25Zero
};
