/// Portable, validated filesystem paths.
///
/// Path preserves the exact semantic text supplied by the programmer. It does
/// not normalize separators, case, Unicode, relative components, or symbolic
/// links because those policies belong to a filesystem and target environment.
module System.Path;
import Core;
import Algebra;
import String;

/// The representation is hidden so backend path values cannot be constructed
/// without passing the portable validation boundary.
opaque type Path = String;

type PathErrorKind = PathContainsNul;
type PathError = PathError * input:String * kind:PathErrorKind;

/// Provider conversion used only after portable validation succeeds.
private function pathAssumeValid(item:String) : Path = intrinsic;

/// Recover the exact text used to construct a path.
function pathText(item:Path) : String = intrinsic;

/// Construct a path when its text is representable on every supported target.
/// Target-specific restrictions are reported by filesystem operations.
function pathFromString(item:String) : Either(PathError, Path) =
    match indexOf(item, "\0")
    | Nothing -> Right(pathAssumeValid(item))
    | Just(_) -> Left(PathError(item, PathContainsNul));

instance Eq(Path) = {
    function (==)(left:Path, right:Path) : Bool = pathText(left) == pathText(right)
};

instance Ord(Path) = {
    function compare(left:Path, right:Path) : Ordering =
        compare(pathText(left), pathText(right))
};

instance Show(Path) = {
    function show(item:Path) : String = show(pathText(item))
};

instance Hashable(Path) = {
    function hash(item:Path) : Int = hash(pathText(item))
};
