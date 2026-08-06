/// A law body must have proposition or Bool type.

algebra N22InvalidLaw(a:Type) = {
    function n22_identity(item:a) : a;
    law notAProposition(item:a) = item
};
