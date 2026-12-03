<p align="center"><strong>⟴ circuits-parser</strong></p>

Parser combinators for the circuits ecosystem. A `Parser` is a fused `Step` whose channel is the stream being parsed. Primitive peels and composite parses share the `These` result boundary, with successful values, failure streams, and leftovers kept explicit.

The neutral stream interfaces (`These`, `Uncons`, `Cons`, and `Snoc`) live in `Circuit.Uncons`; `Circuit.Parser.Stream` re-exports them and supplies the `ByteString` and `Text` instances.

## the shape

Start from what it means to take a coinductive thing apart one element at a time. One peel yields *at least one of* {head, tail} — never neither, since neither is no observation at all. So the codomain is an inclusive-or-with-witness, and that is exactly `These`:

```haskell
data These a b = This a | That b | These a b
```

For a stream `f` of elements `s`, one peel is a `These s`-step over `f`:

```haskell
uncons :: f -> These s f
```

Read the right argument as the carrier and partially apply the bifunctor on the left: `These s f` is `(These s) f`. Then `G = These s` is an endofunctor, and

```haskell
uncons :: f -> G f
```

is a **coalgebra for `G`**. Nothing more, nothing less. The class `Uncons f s` is the statement "`f` carries a `These s`-coalgebra." The final coalgebra `ν(These s)` is the free stream-of-`s`-that-knows-how-it-ends; `uncons` is its structure map, and finality hands you the anamorphism `f -> ν(These s)` for free. That is the canonical recipe for anything that decomposes one element at a time — pick the base functor, and a coalgebra for it *is* the coinductive stream.

The three constructors are forced by the functor, not chosen:

| constructor | meaning |
|-------------|---------|
| `That f`      | nil — no element, carrier intact (no progress) |
| `These s f`   | a `cons` — element `s`, carrier shrinks to `f` |
| `This s`      | the final element — carrier now spent |

## why not `Maybe (s, f)`

`Maybe (s, f)` is the coalgebra for a *different* functor, `H x = 1 + s × x` — the inductive `ListF`. Same objects, wrong arrows. `H` cannot emit-and-terminate in a single step, so:

- `This` is unnameable. Head-without-tail has nowhere to live.
- End arrives a peel late. You consume `(x, [])`, peek again, and *then* get `Nothing`. Termination is a separate nullary observation reached *after* the last element.

`These` fuses termination into the productive step: `This x` announces "this was the last one" *at* extraction — one observation, maximally informative per peel. That is what "defined by how it is deconstructed" buys. `Maybe` is the inductive recipe (μ, base functor `ListF`); `These` is the coinductive recipe (ν). You would never build a stream on `1 + s × X`, and you should not build `uncons` on it either.

The contract permits `This` when the representation can expose the final-token boundary; it does not require every stream to do so. `That` alone still provides the empty observation, while `These` can carry a token with an empty remainder.

Lists defer the final announcement to the next observation, so a singleton is still `These x []`:

```haskell
instance Uncons [a] a where
  uncons []       = That []
  uncons (x : xs) = These x xs
```

For strict, measured streams (`ByteString`, `Text`) the end is known in O(1), so their instances use `This x` when the remainder is empty. `This` therefore announces a final token only where the representation exposes that boundary; it is not a uniform list guarantee. Construction and emptiness belong to `Cons` or `Snoc`, not to `Uncons`.

## parser execution

Whole-stream parsing is one fused step with the stream as its channel:

```haskell
newtype Parser m f s a = Parser
  { unParser :: Step (,) (,) f f (K m) () (These a f)
  }

runParser :: (Monad m) => Parser m f s a -> f -> m (These a f)
```

The initial stream is supplied once. `This a` is a final result, `These a rest` is a result with leftover, and `That rest` is failure with the stream available to an alternative. `try` restores the branch-start stream after a consumed failure. Effects and dependent binds stay in this whole-stream semantics.

`Circuit.Parser.Syntax` reifies the same operations as `ParserSyntax`. `runParserSyntax` interprets a tree into `Parser`, and `runParserSyntaxIdentity` directly returns its `These` result and leftover.

`Circuit.Parser.ProcessCompiler` is the distinct tokenwise execution route. `compileProcess` is a visible Moore channel whose state is the current Brzozowski derivative:

```haskell
compileProcess ::
  (Eq s, Uncons f s, Cons f s) =>
  Moore (,) (ParserSyntax f s a) (->) s (Maybe a)
```

The runner supplies the original parser once as the seed and owns an external token tape: `scanM p compileProcess tokens` emits the empty-prefix observation followed by one observation per token, while `foldM p compileProcess tokens` observes only the final prefix. Neither reports a leftover stream. Whole-stream result-and-leftover execution remains with `runParserSyntax` and `runParser`; there is no second captured input tape.

## running

`runParserIdentity` returns the raw `These`; the constructor tells you what happened.

```haskell
runParserIdentity (char 'a') "abc"      -- These 'a' "bc"    consumed, more left
runParserIdentity (char 'x') "abc"      -- That "abc"        no progress, stream intact
runParserIdentity (string "abc") "abc"  -- These "abc" ""    consumed to the end
runParserIdentity (string "abc") "abcd" -- These "abc" "d"   consumed, "d" left
runParserIdentity endOfInput ""         -- These () ""       uncons returned That
```

The stream representation determines whether consuming its final token produces `This` immediately or `These` with an empty remainder. `pure` does not inspect the stream, so `runParserIdentity (many (char 'a')) "aaa"` is `These "aaa" ""` from the raw runner.

- `This a`    — `a` is a final result with no remaining input.
- `That f`    — failure carries `f` into the next alternative; use `try` when a composite that may consume input must restore its branch-start stream.
- `These a f` — `a` with remainder `f`; an empty `f` means the input was exhausted.

Extractors specialise the raw result at the point of consumption:

```haskell
runParserMaybe :: (Monad m) => Parser m f s a -> f -> m (Maybe a)
runParserError :: (Monad m) => Parser m f s a -> f -> m a
```

### errors

The combinator runner has no position channel — a failure is just 'That'
carrying the stream supplied to the next alternative, so boundary extractors
report a flat failure. For positioned or structured errors, change the base
monad: `StateT s (ExceptT e n)` carries offsets, `LogicT n` supports
nondeterminism. The lexer layer (`Circuit.Parser.Lexer`,
`Circuit.Parser.Json.Lexer`, `Circuit.Parser.Csv.Lexer`) keeps byte offsets and
is the right place to report "unexpected X at offset Y".

## package map

| layer | modules | role |
|-------|---------|------|
| **core** | `Circuit.Parser`, `.Syntax`, `.ProcessCompiler`, `.Lexer`, `.Token`, `.Primitives` | whole-stream parsing, derivative machines, and fast lexers |
| **dialects** | `Circuit.Parser.Json*`, `Circuit.Parser.Csv*` | canonical domain parsers on the core — the worked examples of the coalgebra claim |
| **specialty** | `Data.Markup*` (chart-svg) | HTML/XML-ish tokenize → gather → render |
| **examples** | `examples/deck.md` | domain dialects (card/deck marks) — not library API |

External consumers (huihua, chart-svg-dev, …) depend on **core** (and
`Data.Markup` from chart-svg when needed). They own their dialects; this
package does not ship them.

### core

`Circuit.Parser.Primitives` — numeric parsers (`digit`, `int`, `double`, `signed`) and UTF-8 conversions.

`Circuit.Parser.Token` — word/number/punctuation tokenisers and vocabulary building over `[Text]`.

`Circuit.Parser.Lexer` — fast imperative `ByteString` lexers (zero-copy slices), complementary to the combinator path: they trade compositionality for raw speed, and the markup lexer doubles as a state machine that morphs into a `Circuit` when composition is needed.

### specialty

`Data.Markup` (chart-svg) — HTML/XML-ish markup pipeline on the combinators
above. Formerly `Circuit.Markup` in this package.

### examples

`examples/deck.md` — mark/elab **card** dialect (former `Circuit.Deck`), paste-into-repl card.
