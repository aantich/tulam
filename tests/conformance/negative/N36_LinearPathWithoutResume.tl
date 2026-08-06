/// Linear handlers must resume exactly once on every control-flow path.

effect N36Linear requires Resumption(Linear) = {
    function n36_linear(continue:Bool) : Int
};

handler N36MissingPath : N36Linear = {
    function n36_linear(continue) =
        if continue then resume(42) else 0
};
