/// Default handlers must be coherent in one deployment context.

effect N29Read = {
    function n29_read() : Int
};

handler N29First : N29Read = default {
    function n29_read() = 1
};

handler N29Second : N29Read = default {
    function n29_read() = 2
};

