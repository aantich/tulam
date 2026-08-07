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
  doc/guide/SUMMARY.md \
  doc/guide/01-welcome.md \
  doc/guide/02-installing.md \
  doc/guide/03-first-program.md \
  doc/guide/04-commands.md \
  doc/guide/05-language-tour.md
```

Input order determines previous/next chapter navigation. Links between inputs
in the same invocation become generated `.html` links; links to other repository
sources lead to their authoritative GitHub versions. Keep `SUMMARY.md` first so
the generated `docs/guide/summary.html` is the guide contents page. The renderer
also derives each guide page's full sidebar from `SUMMARY.md`: rendered chapters
are links, planned chapters remain visible, and the current chapter expands its
own heading tree.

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
