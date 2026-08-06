/// One handler cannot provide two competing implementations of one operation.

effect N41Read = {
    function n41_read() : Int
};

handler N41Duplicate : N41Read = {
    function n41_read() = resume(1);
    function n41_read() = resume(2)
};
