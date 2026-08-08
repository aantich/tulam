/// Typed semantic reflection and compile-time data-code transformation.
///
/// TypeRep, TypeCode, and DataCode describe target-neutral checked semantics.
/// They never expose object offsets, ABI details, or target instructions.
/// Layout reflection belongs to a selected target provider, not this module.
module Reflection;
import Core;

/// An unforgeable semantic witness for the checked type a.
primitive TypeRep(a:Type);

/// A universe- and scope-indexed semantic type description.
primitive TypeCode(context:Type, level:Nat);

/// A transformable description of a transparent data declaration.
primitive DataCode(context:Type, level:Nat);

/// A target-neutral classification of a checked nominal type.
primitive TypeView(context:Type, level:Nat);

/// The transparent n-ary constructor telescope of a data declaration.
primitive DataShape(context:Type, level:Nat);

/// Runtime reflection is explicit and separate from compile-time TypeRep.
primitive RuntimeTypeRep(a:Type);

type DeriveError =
    DeriveUnsupported * message:String
  + DeriveMissingEvidence * message:String
  + DeriveOpaqueType * message:String
  + DeriveInvalidCode * message:String;

/// Compiler-handled derivation capability. Every operation must disappear
/// before RuntimeCore is verified.
effect Derivation = {
    function requireEvidence(goal:Type) : goal;
    function rejectDerivation(error:DeriveError) : Unit
};

/// Checked semantic reflection. In ordinary expressions the type is inferred
/// from a representative value; computed declarations also accept reflect(T)
/// for a checked type term T without constructing a value.
function reflect(item:a) : TypeRep(a) = intrinsic;
function typeCode(rep:TypeRep(a)) : TypeCode(Unit, Z) = intrinsic;
function typeView(rep:TypeRep(a)) : TypeView(Unit, Z) = intrinsic;
function dataShape(rep:TypeRep(a)) : DataShape(Unit, Z) = intrinsic;
function dataCode(rep:TypeRep(a)) : DataCode(Unit, Z) = intrinsic;

/// Total DataCode transformations understood by the compile-time kernel.
function renameDataType(code:DataCode(c, l), name:String) : DataCode(c, l) = intrinsic;
function renameConstructor(code:DataCode(c, l), oldName:String, newName:String) : DataCode(c, l) = intrinsic;
function dropConstructor(code:DataCode(c, l), name:String) : DataCode(c, l) = intrinsic;
function addNullaryConstructor(code:DataCode(c, l), name:String) : DataCode(c, l) = intrinsic;
function replaceFieldType(code:DataCode(c, l), constructorName:String,
                          fieldName:String, replacement:TypeCode(c, l))
    : DataCode(c, l) = intrinsic;

/// Explicit runtime metadata requests. This is semantic metadata, not layout.
function runtimeTypeRep(item:a) : RuntimeTypeRep(a) = intrinsic;
function runtimeTypeName(rep:RuntimeTypeRep(a)) : String = intrinsic;

/// Compiler-only structural plan primitives used by algebra-owned recipes.
function structuralEq(rep:TypeRep(a), x:a, y:a) : Bool = intrinsic;
function structuralCompare(rep:TypeRep(a), x:a, y:a) : Ordering = intrinsic;
function structuralShow(rep:TypeRep(a), x:a) : String = intrinsic;
function structuralHash(rep:TypeRep(a), x:a) : Int = intrinsic;
