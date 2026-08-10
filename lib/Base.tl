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
///   6. String       — Unicode scalar and Textual contracts
///   7. Utf8         — portable validated canonical UTF-8
///   8. Morphism     — type conversion patterns
///   9. Instances    — algebra instances for all types
///  10. Categorical  — category theory (Category, Arrow, Functor, Applicative, Monad)
///  11. Collection   — container algebras (Foldable through Sliceable)
///  12. Effect       — effect declarations and handlers
///  13. Mutable      — mutable state primitives
///  14. System.Path  — validated portable filesystem paths
///  15. System.Time  — monotonic clock and durations
module Base;

// Base is a facade, but Utf8 is also a dependency root: importing it ensures
// the portable text implementation and its transitive String contract are
// loaded before the facade is exposed.
import Utf8;

export Byte;
export Core;
export Algebra;
export Repr;
export Reflection;
export String;
export Utf8;
export Morphism;
export Instances;
export Categorical;
export Collection;
export Effect;
export Mutable;
export System.Path;
export System.Time;
