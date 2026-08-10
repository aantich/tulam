/// Negative test: a recursive occurrence under an unknown applied type
/// constructor has no positivity certificate and must be rejected.

primitive OpaqueBox(a:Type);

type NestedBad = NestedBadValue * payload:OpaqueBox(NestedBad);
