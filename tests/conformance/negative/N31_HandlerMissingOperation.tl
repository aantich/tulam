/// A handler must implement every operation required by its effect.

effect N31Pair = {
    function n31_left() : Int;
    function n31_right() : Int
};

handler N31Incomplete : N31Pair = {
    function n31_left() = resume(1)
};
