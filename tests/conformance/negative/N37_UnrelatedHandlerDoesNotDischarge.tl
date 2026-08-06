/// Installing a handler for another effect cannot erase the actual residual row.

effect N37Left = {
    function n37_left() : Int
};

effect N37Right = {
    function n37_right() : Int
};

handler N37HandleLeft : N37Left = {
    function n37_left() = resume(1)
};

function n37_claims_pure() : Int =
    handle n37_right() with N37HandleLeft;
