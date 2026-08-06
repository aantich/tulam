/// `resume` is scoped to the handler operation implementation. Capturing it
/// in a returned closure would let the continuation outlive that scope.

effect N28Capture = {
    function n28_capture() : Int
};

handler N28Escaping : N28Capture = {
    function n28_capture() = fn(item:Int) : Int = resume(item)
};
