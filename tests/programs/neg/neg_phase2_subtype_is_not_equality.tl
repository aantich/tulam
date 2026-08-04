/// Must fail: nominal subtyping does not make class types definitionally equal.
class P42NegativeParent() = {};
class P42NegativeChild() extends P42NegativeParent = {};
function subtypeIsEquality() : PropEq(Type, P42NegativeChild, P42NegativeParent) = Refl;
