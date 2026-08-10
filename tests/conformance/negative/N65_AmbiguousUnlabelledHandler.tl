effect N65Read = {
    function n65_read() : Int
};

handler N65Value : N65Read = {
    function n65_read() = resume(1)
};

function n65_both() : Eff { left:N65Read, right:N65Read } Int =
    left.n65_read() + right.n65_read();

function invalid() : Int = handle n65_both() with N65Value;
