/// A handler has at most one normal-return transformation.

effect N43Read = {
    function n43_read() : Int
};

handler N43DuplicateReturn : N43Read = {
    return(item) = item;
    return(item) = item;
    function n43_read() = resume(1)
};
