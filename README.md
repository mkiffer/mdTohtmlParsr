# MarkdownToHtml

A Markdown-to-HTML converter written in Haskell.

This is a personal learning project: the goal is to build a small but real
compiler pipeline (parse → AST → render) in idiomatic Haskell, and to use it as
a vehicle for getting comfortable with algebraic data types, pattern matching,
parser combinators, and functional decomposition.

## Status

Work in progress. The project is being built up in phases:

1. **Inline elements** — bold, italic, inline code, links
2. **Block elements** — headings, paragraphs, code blocks, blockquotes, lists
3. **Rendering** — AST → HTML
4. **Edge cases & error handling** — `Maybe` / `Either` for graceful failure
5. **CLI** — read a `.md` file, write an `.html` file

Currently implemented: a block parser for headings, fenced code blocks,
unordered lists, and paragraphs, plus an HTML renderer for the supported AST
nodes.

## Project layout

```
app/
  Main.hs       -- CLI entry point (stub)
  Types.hs      -- MarkdownElement AST + heading-level helpers
  Parser.hs     -- Line-based block parsers, combined via MonadPlus
  Renderer.hs   -- AST -> HTML string
test/
  Spec.hs       -- hspec test suite
MarkdownToHtml.cabal
```

The library exposes `Parser`, `Renderer`, and `Types`; the executable and the
test suite both depend on it.

## Building and running

Requires GHC and `cabal-install` (cabal-version 3.0+).

```sh
cabal build
cabal run MarkdownToHtml
cabal test
```

