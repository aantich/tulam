/// A qualified operation must name a row label in the current effect contract.

effect N49Read = {
    function n49_read() : Int
};

function n49_unknown() : Eff { known:N49Read } Int =
    missing.n49_read();
