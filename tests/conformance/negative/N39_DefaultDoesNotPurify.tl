/// A default handler is deployment evidence; it does not remove the effect from
/// a source declaration's type.

effect N39Read = {
    function n39_read() : Int
};

handler N39Default : N39Read = default {
    function n39_read() = resume(42)
};

function n39_claims_pure() : Int = n39_read();
