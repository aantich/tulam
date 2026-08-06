/// Finalization is cleanup and must produce Unit.

effect N47Read = {
    function n47_read() : Int
};

handler N47BadFinally : N47Read = {
    finally() = 42;
    function n47_read() = resume(1)
};
