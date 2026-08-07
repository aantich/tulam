# Laws and deriving

Laws record algebraic propositions. Deriving builds ordinary instances from
checked derivation logic. Neither feature creates proof or optimization trust by
assertion alone.

## Declaring laws

```tulam
law associativity(x:a, y:a, z:a) =
    combine(combine(x,y),z) === combine(x,combine(y,z));

law transitivity(x:a, y:a, z:a) =
    (x <= y) === True ==>
    (y <= z) === True ==>
    (x <= z) === True;
```

`===` forms propositional equality. `==>` is right-associative implication. A
law must type-check and is inherited with its structure.

## What declaration does not mean

A law declaration does not automatically:

- construct an equality proof;
- make the proposition true at runtime;
- authorize a compiler rewrite; or
- bypass floating-point exceptional cases.

Law status may be declared, tested, proven, trusted by build policy, or
compiler-validated according to the semantic design. The default surface law
is a well-typed, testable proposition.

## Derive blocks

```tulam
algebra Show(a:Type) = {
    function show(item:a) : String;
    derive {
        function show(item:a) = ...
    }
};
```

Reflection used by derivation is compile-time and typed. A data declaration can
request the result:

```tulam
type Color = Red + Green + Blue deriving Eq, Show;
```

Each algebra must provide valid derivation logic. The generated instance goes
through ordinary member, evidence, coherence, and law checks.

## Laws versus tests

A test observes selected values; a law states a proposition over all values in
its binders. Property testing may sample a law when generator evidence exists,
but successful samples are not a proof. Both remain useful and honestly named.

## Common mistakes

Do not treat a declared law as `Refl`, an optimizer permission, or proof that
floating arithmetic obeys exact field identities. A derived instance still has
to satisfy ordinary typing, coherence, and law policy.

## Recap

Laws preserve named propositions; deriving supplies checked implementation
logic. Proof, testing, trust, and optimization eligibility remain explicit
separate statuses.

Normative details: [Language Reference §9.6 and §10](../LanguageReference.md#10-laws).
