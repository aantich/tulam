# Handlers and resumptions

A handler interprets one effect installation. It may resume an operation's
continuation, abort it, transform normal return values, and guarantee observable
finalization.

## A basic handler

```tulam
handler SilentConsole : Console = {
    function readLine() = "";
    function putStrLn(text) = Unit
};
```

Install it with:

```tulam
handle computation with SilentConsole
```

`Console` is the effect contract. `SilentConsole` is a handler value, not the
effect name. Evaluating the `handle` expression creates one dynamic, lexical
installation of that handler around `computation`.

When the row contains repeated contracts, select the exact slots:

```tulam
handle conversation() with {
    input = TerminalInput,
    output = BufferedOutput("conversation.log")
}
```

The braces contain a flat installation telescope. Fields install in source
order from outermost to innermost, so a later handler may use an effect already
installed by an earlier field. Normal-return transformations and finalizers
unwind in the reverse order. Duplicate, unknown, or contract-mismatched labels
are static errors. Unlabelled installation is only a shorthand for the unique
compatible row slot.

The handler implements every required operation exactly once. Operation types
are inherited from the effect after substituting handler parameters.

## Parameters and initialization

A handler declaration is a recipe for installations. Handler parameters are
supplied at the installation site, and handler-local bindings are initialized
once for each installation:

```tulam
handler RefState(initial:s) : State(s) = {
    let cell = newRef(initial);
    function get() = resume(readRef(cell));
    function put(item) = {
        writeRef(cell, item);
        resume(Unit)
    }
};

handle computation with RefState(0)
```

Each evaluation of `RefState(0)` creates a distinct scoped cell. The caller
chooses the handler and supplies its parameters; the handler author owns the
initialization policy.

The `handle` boundary should match the intended resource lifetime. A database
pool, cache, or event loop is normally installed around a service, request
batch, or application scope rather than around each individual operation:

```tulam
handle serve() with {
    database = ManagedDatabasePool(config),
    console = StdConsole
}
```

Every database request inside `serve()` reuses that one installation. A
handler may instead receive an already managed pool as a parameter; in that
case it borrows the pool and does not finalize ownership it did not acquire.
There is no implicit global handler cache: sharing is expressed by choosing a
wider lexical installation scope or by passing an explicitly managed resource.

## Normal return transformation

```tulam
handler RaiseToEither : Raise(Error) = {
    return(item) = Right(item);
    function raise(error) = Left(error)
};
```

`return` is a contextual clause name. It transforms normal completion from the
computation's result into the handler result. When omitted, it is identity.

## Finalization

Resource-owning handlers pair installation-local initialization with a
`finally` clause:

```tulam
handler ManagedFile(path:String) : FileOps = {
    let file = open(path);
    function read() = resume(readFile(file));
    finally() = close(file)
};

handle consumeFile() with ManagedFile("input.txt")
```

A handler may contain at most one `finally` clause. It returns `Unit`, cannot
use `resume`, and runs once when the dynamic installation exits by a
language-observable path: success, abortive operation, exception effect,
cancellation, or recoverable target failure. Forced process destruction and
hardware loss cannot be guaranteed observable.

Lifecycle responsibility is divided deliberately:

- the handler author writes parameters, installation-local initialization, and
  `finally` cleanup;
- the caller chooses where the dynamic scope begins and ends with `handle`;
- the compiler checks the handler, retains its lifecycle in typed core, and
  prevents invalid resumption or resource duplication;
- the selected target provider/runtime performs observable unwinding and must
  run the finalizer exactly once.

Effects used by initialization, operation clauses, the normal-return clause,
or finalization remain in the handled expression's residual effect row. A
handler cannot hide the capabilities needed to manage its resource.

## Resumption

```tulam
handler FirstChoice : Choice = {
    function choose[a:Type](options:List(a)) =
        resume(head(options))
};
```

`resume` is a scoped function supplied inside a resumable operation clause. The
compiler checks continuation use against the effect's affine or multi-shot
bound. It is not a global keyword.

Handlers are deep: resumed computation remains under the same handler unless a
library combinator establishes another scope.

## Defaults

```tulam
handler StdConsole : Console = default { ... };
```

A default handler is deployment convenience. It does not remove `Console` from
the declared function type and must be coherent in the target context.

## Current lowering

Statically known acyclic handler scopes specialize to direct code. Recursive
and mutually recursive effectful components use one handler-local worker with
a flat tuple payload and explicit success/abort continuations. Both paths
preserve deep scope, return transformation, and finalization.

## Common mistakes

Do not omit a required operation, use `resume` outside its clause, duplicate an
affine continuation, or install a handler under the wrong row label. `return`
and `finally` clauses have different jobs; finalization must produce `Unit` and
cannot resume. Install resource-owning handlers at the scope that should own
the resource, rather than manufacturing an implicit global cache.

## Recap

A handler declaration is a reusable lifecycle recipe; each `handle` expression
creates a scoped installation. Parameters and local bindings initialize it,
`finally` cleans it up, and deep scope keeps resumed work under the same
interpretation.

Normative details: [Language Reference §13.3–13.5](../LanguageReference.md#133-handlers).
