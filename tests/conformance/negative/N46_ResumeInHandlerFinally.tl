/// A finalizer cannot capture or invoke the handled continuation.

effect N46Read = {
    function n46_read() : Int
};

handler N46BadFinally : N46Read = {
    finally() = resume(Unit);
    function n46_read() = resume(1)
};
