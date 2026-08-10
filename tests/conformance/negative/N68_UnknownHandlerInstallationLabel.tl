effect N68Read = {
    function n68_read() : Int
};

handler N68Value : N68Read = {
    function n68_read() = resume(1)
};

function n68_one() : Eff { source:N68Read } Int = source.n68_read();

function invalid() : Int = handle n68_one() with {
    missing = N68Value
};
