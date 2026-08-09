/// Curated stable standard-library facade.
///
/// Loading Base.tl brings the stable, executable library surface into scope.
/// Preview and experimental modules remain available through explicit imports.
/// Target-provider overlays are selected and loaded by the compiler rather than
/// re-exported through this portable facade.
///
/// Layer order:
///   0. Prelude      — primitive type declarations (loaded separately)
///   1. Core         — algebraic data types + combinators
///   2. Reflection   — typed semantic reflection, data codes, derive plans
///   3. Algebra      — core algebraic structures (typeclasses)
///   4. Repr         — representation mappings (Nat as Int, etc.)
///   5. String       — string algebras (StringOps, StringExt, StringLike)
///   6. Morphism     — type conversion patterns
///   7. Instances    — algebra instances for all types
///   8. Categorical  — category theory (Category, Arrow, Functor, Applicative, Monad)
///   9. Collection   — container algebras (Foldable through Sliceable)
///  10. Effect       — effect declarations and handlers
///  11. Mutable      — mutable state primitives
///  12. System.Time  — monotonic clock and durations
module Base;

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
