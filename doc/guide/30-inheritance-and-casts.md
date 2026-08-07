# Inheritance and safe casts

tulam classes have single implementation inheritance, explicit overriding, and
checked nominal subtyping.

## Extending a class

```tulam
class Dog(breed:String) extends Animal("unknown", 0) = {
    override function describe(self:Self) : String = self.breed;
    final function species(self:Self) : String = "Canis familiaris";
    static function family() : String = "Canidae"
};
```

The child declares only its own fields; inherited fields are laid out parent
first. `override` is required when replacing a virtual parent method. `final`
prevents further replacement.

## Parent calls

```tulam
super.describe()
```

`super` invokes the parent implementation rather than performing dynamic
selection on the receiver.

## Upcasts

If `Dog extends Animal`, then `Dog <: Animal`. Passing a dog where an animal is
expected elaborates an explicit upcast coercion. Dependent Pi results substitute
the accepted coerced term, preserving type correctness.

## Downcasts

```tulam
downcast(Dog, animal) : Maybe(Dog)
```

A downcast is checked and may fail, so it returns `Maybe`. `as` is never class
downcasting; it is reserved for declared representation conversion.

## Matching classes

Sealed hierarchies can participate in exhaustive matching. An open class
hierarchy needs a fallback because another subclass may exist. Portable
dispatch and downcasting use class identity/tag information even when a target
maps the class to its native object model.

## Extern inheritance

Interop can reuse ordinary class syntax when a provider has checked foreign
metadata and can preserve construction, layout, virtual dispatch, nullability,
and ownership contracts. There is no separate unchecked subclass language.

Normative details: [Language Reference §12.3–12.6](../LanguageReference.md#123-inheritance).

