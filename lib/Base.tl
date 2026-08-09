/// Curated stable standard-library facade.
///
/// Loading Base.tl brings the stable, executable library surface into scope.
/// Preview and experimental modules remain available through explicit imports.
/// Target-provider overlays are selected and loaded by the compiler rather than
/// re-exported through this portable facade.
///
/// Layer order:
///   0. Prelude      — primitive type declarations (loaded separately)
///   1. Byte         — stable Int/Byte conversions
///   2. Core         — algebraic data types + combinators
///   3. Reflection   — typed semantic reflection, data codes, derive plans
///   4. Algebra      — core algebraic structures (typeclasses)
///   5. Repr         — representation mappings (Nat as Int, etc.)
///   6. String       — string algebras (StringOps, StringExt, StringLike)
///   7. Morphism     — type conversion patterns
///   8. Instances    — algebra instances for all types
///   9. Categorical  — category theory (Category, Arrow, Functor, Applicative, Monad)
///  10. Collection   — container algebras (Foldable through Sliceable)
///  11. Effect       — effect declarations and handlers
///  12. Mutable      — mutable state primitives
///  13. System.Time  — monotonic clock and durations
module Base;

export Byte;
export Core;
export Algebra;
export Repr;
export Reflection;
export String;
export Morphism;
export Instances;
export Categorical;
export Collection;
export Effect;
export Mutable;
export System.Time;
