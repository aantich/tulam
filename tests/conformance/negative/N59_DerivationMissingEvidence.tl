algebra N59Requirement(a:Type) = {
    function witness(x:a) : Bool
};

algebra N59CheckedEq(a:Type) = {
    function checkedEq(x:a, y:a) : Bool;

    derive {
        function checkedEq(x:a, y:a) : Bool =
            let missing = requireEvidence(N59Requirement(Int)) in
            structuralEq(reflect(x), x, y)
    }
};

type N59Value = N59Value * item:Int;
instance N59CheckedEq(N59Value) = derive;
