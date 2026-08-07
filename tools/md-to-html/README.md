# Markdown documentation renderer

`tools/md-to-html.hs` turns authoritative Markdown sources into website pages.
It is independent of the tulam compiler and requires only `runghc` and Pandoc.

Render the language reference:

```bash
./tools/md-to-html.hs \
  --output docs/language-reference.html \
  doc/LanguageReference.md
```

Render an ordered, multi-chapter guide:

```bash
./tools/md-to-html.hs \
  --output-dir docs/guide \
  doc/guide/01-getting-started.md \
  doc/guide/02-values-and-types.md \
  doc/guide/03-functions.md
```

Input order determines previous/next chapter navigation. Links between inputs
in the same invocation become generated `.html` links; links to other repository
sources lead to their authoritative GitHub versions.

Use fenced code languages normally:

````markdown
```tulam
function id[a:Type](x:a) : a = x;
```

```haskell
main = putStrLn "hello"
```
````

Pandoc handles standard languages. The maintained `tulam.xml` definition adds
Tulam keywords, types, functions, literals, operators, strings, and comments.
Generated HTML uses `docs/style.css` and `docs/document.css`; edit the Markdown,
renderer, or stylesheets rather than editing generated pages by hand.

