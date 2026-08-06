/// A closure whose type retains the hidden witness cannot escape unpack.

type N26HiddenFunction = exists (a:Type). { apply:a -> a };

function n26_escape(package:N26HiddenFunction) =
    unpack package as (a, payload) in payload.apply;
