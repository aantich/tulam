/// Handling removes exactly one label; every other effect remains in the row.

effect N38Left = {
    function n38_left() : Int
};

effect N38Right = {
    function n38_right() : Int
};

handler N38HandleLeft : N38Left = {
    function n38_left() = resume(1)
};

function n38_both() : Eff { left:N38Left, right:N38Right } Int =
    n38_left() + n38_right();

function n38_drops_right() : Int =
    handle n38_both() with N38HandleLeft;
