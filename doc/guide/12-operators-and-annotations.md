# Operators, fixity, and annotations

Operators are functions with symbolic names. Fixity declarations tell the
parser how an infix expression groups; types and annotations then tell the
checker what it means.

## Declaring an operator

```tulam
function (+++)(left:Int, right:Int) : Int = left + right;
infixl 6 (+++);
```

Call it in either form:

```tulam
1 +++ 2
(+++)(1, 2)
```

The parenthesized name identifies the function itself.

## Forward application pipelines

`Base` exports the generic forward-application operator `|>`:

```tulam
item |> next
```

This is ordinary function application with the value written first:

```tulam
item |> next
next(item)
```

It associates to the left at precedence 1, so a pipeline reads in evaluation
order:

```tulam
text |> trim |> parse
```

This means `parse(trim(text))`. Parenthesize a complete pipeline when combining
it with higher-precedence comparison or arithmetic operators:

```tulam
(10 |> double |> increment) == 21
```

Because `|>` is generic application rather than monadic bind, it works for pure
functions and for effectful functions whose result carries an `Eff` row:

```tulam
readLine() |> putStrLn
```

Here `putStrLn` has no parentheses because it is passed as a function value.
The effects of reading and writing are preserved by ordinary application.

## Associativity and precedence

```tulam
infixl 6 (+);
infixr 5 (++);
infix 4 (==);
```

- `infixl` groups repeated uses to the left;
- `infixr` groups to the right;
- `infix` forbids unparenthesized chaining at the same precedence.

Precedence ranges from `0` to `9`; higher numbers bind more tightly. Function
application and projection bind more tightly than infix operators.

Published modules should declare non-standard fixity. The interactive recovery
default for an unknown operator is left-associative precedence 9, but portable
source should not rely on that fallback.

## Parentheses communicate intent

```tulam
2 + 3 * 4
(2 + 3) * 4
```

Fixity makes the first expression conventional; parentheses make the second
grouping explicit. Add parentheses whenever mixed custom operators would make
a reader reconstruct a precedence table.

## Type-expression precedence

From loosest to tightest:

1. `forall` and `exists`;
2. `->`, right associative;
3. `+`;
4. `*`;
5. type application, projection, and parentheses.

Thus `A -> B -> C` is `A -> (B -> C)`, and type application binds before the
arrow.

## Expression annotations

```tulam
value answer = (40 : Int) + 2;
```

`expression : Type` checks an expression against an expected type. It helps
choose overloaded literals, constructors, existential witnesses, or a
higher-order argument.

An annotation does not convert the value. These are distinct operations:

- `x : T` checks that `x` already has type `T`;
- `x as T` performs an explicit declared representation conversion;
- `downcast(T, x)` performs a checked class downcast returning `Maybe(T)`.

## Prefix operators

Prefix use binds below application/projection and above infix operations.
Numeric negation is the common example. Parenthesize when a prefix operator and
application could be read in more than one way.

## Stable numerical meaning

Operator notation does not authorize approximate rewrites. In particular,
floating division must preserve the selected numerical contract, and fused
multiply-add contraction is controlled artifact-wide by `--fp-contract`, not by
operator spelling.

## Common mistakes

Do not depend on the recovery fixity for a published custom operator. Remember
that an annotation checks, `as` uses a representation mapping, and `downcast`
checks a class relationship—these forms are not interchangeable.

## Recap

Operators are ordinary functions plus declared grouping information. `|>` is
the standard forward-application operator; it changes expression order, not
effect or evaluation semantics. Parentheses remain the clearest answer when
either expression or type precedence would make the intended tree uncertain.

Normative details: [Language Reference §7.7, §8.4, and §4.8](../LanguageReference.md#77-application-and-operators).
