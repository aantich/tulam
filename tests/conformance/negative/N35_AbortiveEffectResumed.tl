/// An effect restricted to Abort cannot resume its source continuation.

effect N35Abort requires Resumption(Abort) = {
    function n35_abort() : Int
};

handler N35IllegalResume : N35Abort = {
    function n35_abort() = resume(42)
};
