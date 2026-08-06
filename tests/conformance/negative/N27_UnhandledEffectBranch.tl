/// An effect hidden in one branch still prevents a pure result type.

effect N27Read = {
    function n27_read() : Int
};

function n27_claims_pure(flag:Bool) : Int =
    if flag then n27_read() else 0;
