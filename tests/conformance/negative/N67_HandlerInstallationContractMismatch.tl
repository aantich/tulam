effect N67Left = {
    function n67_left() : Int
};

effect N67Right = {
    function n67_right() : Int
};

handler N67LeftValue : N67Left = {
    function n67_left() = resume(1)
};

function n67_right_value() : Eff { right:N67Right } Int = right.n67_right();

function invalid() : Int = handle n67_right_value() with {
    right = N67LeftValue
};
