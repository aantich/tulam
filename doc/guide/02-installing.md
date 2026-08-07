# Installing tulam and editor support

tulam is currently built from source. A normal installation therefore has two
layers: the Haskell toolchain builds the compiler, and a C++ toolchain turns
the compiler's generated LLVM into native executables.

This chapter uses the repository checkout directly. That keeps the commands
reproducible while the compiler is under active development.

## What you need

Install these tools before building tulam:

- **Git**, to obtain and update the repository;
- **Stack**, the Haskell build tool used by this project; and
- **`clang++`**, with C++17 and link-time optimization support, for the LLVM
  native target.

Stack resolves and installs the matching GHC compiler and Haskell dependencies.
You do not need an existing Haskell development environment beyond Stack.

Check that the commands are visible:

```bash
git --version
stack --version
clang++ --version
```

The exact installation command for these tools depends on your operating
system. Use the official package or installer for each tool. If `stack build`
succeeds but native compilation later reports `clang++` as missing, the Haskell
compiler is installed correctly and only the native host toolchain still needs
attention.

> **Platform status:** LLVM native is the current reference backend. Building
> the tulam compiler and using tulam's planned .NET target are different things;
> installing a .NET SDK does not currently add a .NET backend. The same applies
> to Node.js and the planned JavaScript provider.

## Get the source

Clone the repository and enter it:

```bash
git clone https://github.com/aantich/tulam.git
cd tulam
```

If you already have a checkout, use that directory instead. Commands in this
guide assume that the current directory is the repository root unless a chapter
explicitly creates a separate example project.

## Build the compiler

Run:

```bash
stack build
```

The first build can take longer because Stack may download the selected GHC
toolchain and package snapshot. Later builds are incremental.

Ask the built compiler for its command summary:

```bash
stack exec tulam -- --help
```

You should see commands including `check`, `run`, `build`, `test`, `lock`, and
`project` operations. The two `--` tokens serve different purposes: the first
belongs to `stack exec`, and the second is the `--help` argument passed to
`tulam`.

For a stronger repository-level verification, run the Haskell unit suite:

```bash
stack test
```

This tests the compiler itself. It is not required before every tulam program,
but it is useful after a fresh checkout or toolchain change.

## Running the compiler from another directory

During development, the simplest command is always:

```bash
stack exec tulam -- COMMAND
```

from the repository root. To work in another project directory without
installing the executable globally, tell Stack which project to use:

```bash
stack --stack-yaml /path/to/tulam/stack.yaml exec tulam -- check
```

Replace `/path/to/tulam` with the absolute path of your checkout. The compiler
will discover the nearest `tulam.project.tl` from your current directory.

You may also use `stack install` to place `tulam` in Stack's local binary
directory:

```bash
stack install
tulam --help
```

Whether the second command is immediately available depends on whether Stack's
binary directory is on your `PATH`. Stack can report that directory with:

```bash
stack path --local-bin
```

The guide continues to spell commands as `stack exec tulam -- ...` so that it
never depends on a machine-specific `PATH` setup.

## Syntax highlighting

The canonical TextMate grammar lives at:

```text
editors/vscode-tulam/syntaxes/tulam.tmLanguage.json
```

The repository also contains a lightweight Visual Studio Code extension in:

```text
editors/vscode-tulam
```

It contributes the `.tl` and `.tulam` file types, bracket and comment behavior,
and syntax highlighting. Because the extension currently contains only editor
metadata and grammar files, it does not require a JavaScript build step.

For development directly from the checkout, copy or link that directory into
your Visual Studio Code extensions directory under a name such as:

```text
tulam-lang.tulam-0.2.0
```

The usual user extension directories are:

| Platform | Directory |
|---|---|
| Linux and macOS | `~/.vscode/extensions/` |
| Windows | `%USERPROFILE%\.vscode\extensions\` |

Restart Visual Studio Code after adding it. Opening a `.tl` file should then
select the **tulam** language mode. A symlink is convenient for compiler
contributors because grammar updates in the checkout become visible after an
editor restart.

Editors that accept TextMate grammars can use the JSON grammar directly. The
[tulam website](https://aantich.github.io/tulam/) also offers the synchronized
grammar as a download. Installation details vary by editor; the source grammar
above is authoritative.

Syntax highlighting is deliberately not a parser. A highlighted program can
still be invalid, and a newly supported construct may compile before an old
editor session reloads its grammar. `tulam check` is the authority.

## Optional: confirm native compilation

Create a temporary file named `install-check.tl` in the repository root:

```tulam
function main() : Int = 0;
```

Then compile and run it:

```bash
stack exec tulam -- check install-check.tl
stack exec tulam -- run install-check.tl
```

The first command exercises parsing, module loading, elaboration, and strict
checking. The second additionally lowers the checked program through
RuntimeCore and LLVM, invokes `clang++`, and runs the produced executable. An
output line containing `0` is the expected result; the current native entry
wrapper prints supported scalar return values.

You may delete `install-check.tl` afterward. Chapter 3 replaces it with a
program that prints a visible greeting.

## Troubleshooting the first build

### `stack` is not found

Stack is either not installed or its executable directory is not on `PATH`.
Open a new terminal after installation and repeat `stack --version`.

### Stack cannot download a compiler or packages

The initial build requires network access to the configured package snapshot.
Check proxy, certificate, and firewall settings, then rerun `stack build`.

### `clang++` is not found

Install an LLVM/Clang toolchain and confirm `clang++ --version`. tulam invokes
that command by name for native linking.

### Native linking reports unsupported LTO options

The current native provider asks Clang for link-time optimization. Ensure the
selected Clang installation includes a compatible linker and LTO support.

### The compiler cannot find its standard library or native runtime

When using `stack exec`, run it against the tulam repository's `stack.yaml` as
shown above. The checkout supplies `lib/` and `runtime/LLVM/`, which are compiler
resources rather than packages fetched by a tulam source project.

### The shell starts when you expected a build

Running `stack exec tulam` with no tulam command opens the front-end shell.
Interactive expression execution is intentionally unavailable at present. Use
`check`, `run`, or `build` for complete programs.

## Recap

At this point you should be able to:

- build the compiler with `stack build`;
- display its help with `stack exec tulam -- --help`;
- find both Stack and `clang++` on `PATH`;
- optionally run the compiler's tests; and
- open `.tl` files with tulam syntax highlighting.

Next: [Your first program](03-first-program.md).
