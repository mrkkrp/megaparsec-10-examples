# Megaparsec 10 examples

Parsers that show two additions of Megaparsec 10: indentation-sensitive
parsing with [`Text.Megaparsec.Layout`][layout] and parsing the tokens of an
external lexer with [`Text.Megaparsec.TokenStream`][token-stream].

## The parsers

* [`Python`](src/Python.hs) parses a Python-like language. Statements are
  grouped by indentation, a suite is an indented block or a simple statement
  on the same line as its header, `elif` and `else` belong to the `if` at
  their column (`Layout.clause`), and brackets lift the offside rule
  (`Layout.exempt`).
* [`Haskell`](src/Haskell.hs) parses a Haskell-like language from
  characters. `where`, `let`, `of`, and `do` open blocks that may start on
  the same line as their keyword, continuation lines are indented, `then`
  and `else` may align with `if` in a `do` block, and comments nest.
* [`HaskellTokens`](src/HaskellTokens.hs) parses the same language from the
  tokens of an [Alex][alex] lexer, [`HaskellLexer`](src/HaskellLexer.x). The
  grammar mirrors `Haskell` token for token, and the layout combinators work
  unchanged, since the token stream knows where each token starts and ends.

Each parser renders what it parsed with explicit braces and semicolons, so
the effect of the layout rule is visible.

## Running

`cabal run examples` parses a set of sample programs, valid and invalid, and
prints either the rendering or the error. For example:

```
=== python: dedent to a column that matches no block
  1 | def f(x):
  2 |     if x:
  3 |         y = 1
  4 |       z = 2
---
input.py:4:7:
  |
4 |       z = 2
  |       ^
unexpected 'z'
expecting "elif", "else", end of input, or indentation equal to 1, 5, or at least 9

=== haskell, alex tokens: do statement less indented than the block
  1 | main = do
  2 |     print 1
  3 |   print 2
---
input.hs:3:3:
  |
3 |   print 2
  |   ^^^^^
unexpected variable print
expecting "where", end of input, indentation equal to 1 or at least 5, or operator
```

`cabal test` checks the renderings and the error messages of all three
parsers, and that `Haskell` and `HaskellTokens` agree.

## License

Copyright © 2026–present Mark Karpov

Distributed under BSD 3 clause license.

[layout]: https://github.com/mrkkrp/megaparsec/blob/master/Text/Megaparsec/Layout.hs
[token-stream]: https://github.com/mrkkrp/megaparsec/blob/master/Text/Megaparsec/TokenStream.hs
[alex]: https://haskell-alex.readthedocs.io
