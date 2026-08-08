algebra N58Refuses(a:Type) = {
    function inspect(x:a) : String;

    derive {
        function inspect(x:a) : String =
            let refused = rejectDerivation(
                DeriveUnsupported("N58 refuses structural generation")) in
            structuralShow(reflect(x), x)
    }
};

type N58Value = N58Value * item:Int;
instance N58Refuses(N58Value) = derive;
