effect N66Read = {
    function n66_read() : Int
};

handler N66Value : N66Read = {
    function n66_read() = resume(1)
};

function n66_one() : Eff { source:N66Read } Int = source.n66_read();

function invalid() : Int = handle n66_one() with {
    source = N66Value,
    source = N66Value
};
