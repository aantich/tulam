/// Must fail: intrinsic declarations are opaque to definitional conversion.
function p42OpaqueIdentity(x:Nat) : Nat = intrinsic;
function opaqueIsTransparent() : PropEq(Nat, p42OpaqueIdentity(Z), Z) = Refl;
