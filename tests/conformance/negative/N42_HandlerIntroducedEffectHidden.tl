/// Effects performed by a handler implementation are added to the result row.

effect N42Read = {
    function n42_read() : Int
};

effect N42Trace = {
    function n42_trace() : Unit
};

handler N42TracedRead : N42Read = {
    function n42_read() = action {
        n42_trace();
        resume(42)
    }
};

function n42_claims_pure() : Int =
    handle n42_read() with N42TracedRead;
