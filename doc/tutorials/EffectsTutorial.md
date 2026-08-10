# Effects Tutorial

The clean mental model is:

- `effect` defines a set of operations.
- `Eff` describes which effects a computation may request and what it returns.
- `action` is sequential syntax for writing that computation.
- A `handler` decides what those requests actually do.

Tulam's design is a row-typed algebraic effect system.

## `effect`: defining an interface

```tulam
effect Console = {
    function readLine() : String;
    function putStrLn(text:String) : Unit
};
```

This defines the `Console` effect contract. It says:

- A `Console` implementation must understand a `readLine` request.
- Handling that request supplies a `String`.
- It must understand a `putStrLn` request carrying a `String`.
- Handling that request supplies `Unit`.

These are operation declarations, not implementations.

An important subtlety: this declaration:

```tulam
function putStrLn(text:String) : Unit;
```

does not mean calling `putStrLn` is pure. Here, `Unit` is the response produced
when the operation is handled. The fact that it is a console effect comes from
`putStrLn` belonging to the `Console` contract.

You can think of an effect as an interface whose methods are requests rather
than ordinary direct calls.

## `Eff`: the computation's type

```tulam
Eff { console:Console } Unit
```

Break it into three pieces:

```text
Eff    { console : Console }    Unit
       └──── effect row ────┘   └ result
```

It means:

> A computation that may request the `Console` installation named `console`,
> and ultimately produces `Unit`.

The lowercase `console` is the installation-requirement label. The uppercase
`Console` is the effect contract. The label does not itself construct a handler
or refer to a runtime string.

Labels give requirements stable identities and disambiguate operations exposed
by different effect contracts or by repeated installations of one contract:

```tulam
left.read()
right.read()
```

Install repeated contracts by naming the exact row slots:

```tulam
handle conversation() with {
    input = TerminalInput,
    output = BufferedOutput("conversation.log")
}
```

This is one ordered installation telescope. `input` installs first as the
outer scope, then `output` installs inside it. The unlabelled
`handle computation with Handler` spelling remains convenient when exactly one
compatible slot exists; ambiguity is a static error.

Effect rows can contain multiple effects:

```tulam
Eff { console:Console, file:FileIO } Unit
```

An empty row is pure:

```tulam
Eff {} Int
```

and is generally observationally equivalent to an ordinary pure `Int`
computation.

## `action`: writing the computation

```tulam
action main() : Eff { console:Console } Unit = {
    putStrLn("Hello from tulam!")
};
```

`action` provides convenient sequential syntax for an effectful computation.

Line by line:

```tulam
action main()
```

Declares a named, zero-argument action.

```tulam
: Eff { console:Console } Unit
```

Says that `main` can request console operations and returns `Unit`.

```tulam
putStrLn("Hello from tulam!")
```

Issues the `Console.putStrLn` request. It is unqualified because the compiler
can uniquely identify the `Console` installation in the effect row.

The handler responds with `Unit`, which becomes the final result of `main`.

Actions also support binding results:

```tulam
action greet() : Eff { console:Console } Unit = {
    name <- readLine();
    putStrLn(name)
};
```

Here:

1. `readLine()` issues a request.
2. The handler supplies a `String`.
3. `<-` binds that response to `name`.
4. `putStrLn(name)` issues another request.
5. The action finally produces `Unit`.

For a straight unary flow, `Base` also provides generic forward application:

```tulam
readLine() |> putStrLn
```

This is ordinary function application written in data-flow order, not monadic
bind. It preserves both operations' effects through ordinary application. The
name `putStrLn` has no parentheses because it is passed as a function value.

Conceptually, `action` is sequencing syntax. It desugars into Tulam's typed
effect sequencing; it does not create a separate imperative execution model.

You can also write an effectful ordinary function using an action expression:

```tulam
function greet() : Eff { console:Console } Unit =
    action {
        putStrLn("Hello")
    };
```

So `action` is primarily syntax, while `Eff` is the actual type.

## Handlers: giving requests meaning

Nothing in the `Console` declaration says whether output goes to:

- an LLVM runtime console,
- `.NET`'s console,
- JavaScript's console,
- a test buffer,
- nowhere at all.

That is the handler's job.

Conceptually:

```tulam
handler SilentConsole : Console = {
    ...
};
```

could handle `putStrLn` by discarding the text and resuming with `Unit`.

`Console` is the effect contract; `SilentConsole` is a handler value. The
caller creates a dynamic installation by evaluating:

```tulam
handle greet() with SilentConsole
```

A handler can accept installation parameters and initialize local state once:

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

Each `handle` evaluation creates a separate scoped cell. For owned resources,
the handler author adds a `finally` clause:

```tulam
handler ManagedFile(path:String) : FileOps = {
    let file = open(path);
    function read() = resume(readFile(file));
    finally() = close(file)
};
```

The handler author defines initialization and cleanup. The caller chooses the
scope. The compiler checks and preserves the lifecycle, and the target runtime
must run `finally` exactly once on every language-observable exit.

For an expensive reusable resource such as a database pool, put the `handle`
around the whole service or request batch. Operations within that scope reuse
one installation. To use a pool owned elsewhere, pass it into a borrowing
handler and leave cleanup with its owner. Tulam does not silently cache handler
installations globally.

A native handler could instead call the LLVM runtime, while .NET and JavaScript
providers could use their native console facilities. The program's public type
remains:

```tulam
Eff { console:Console } Unit
```

The target-specific implementation stays outside that portable contract.

Handling a computation removes the handled requirement from its effect row. If
the handler itself uses other effects, those effects remain or are added.

## The complete relationship

```text
effect Console
      │
      │ defines available requests
      ▼
Eff { console:Console } Unit
      │
      │ records the requirement in the type
      ▼
action { putStrLn(...) }
      │
      │ sequences and issues requests
      ▼
Console handler
      │
      │ interprets those requests
      ▼
LLVM console / .NET console / JS console / test implementation
```

The shortest useful summary is:

> `effect` says what can be requested.
>
> `Eff` says what a computation requires.
>
> `action` sequences those requests.
>
> A `handler` says what the requests actually do.

The confusing part of the guide is likely that `putStrLn` is written as
returning `Unit`, without immediately explaining that this is the operation's
response type—not a claim that the operation is pure.
