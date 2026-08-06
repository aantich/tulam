/// Repr edges do not compose implicitly: A->B and B->C do not create A->C.

type N23A = N23A * item:Int;
type N23B = N23B * item:Int;
type N23C = N23C * item:Int;

repr N23A as N23B where {
    function toRepr(item:N23A) : N23B = match item
        | N23A * content -> N23B(content);
    function fromRepr(item:N23B) : N23A = match item
        | N23B * content -> N23A(content)
};

repr N23B as N23C where {
    function toRepr(item:N23B) : N23C = match item
        | N23B * content -> N23C(content);
    function fromRepr(item:N23C) : N23B = match item
        | N23C * content -> N23B(content)
};

function n23_forbidden(item:N23A) : N23C = item as N23C;
