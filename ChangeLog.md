# Revision history for circuits-parser

## unreleased

- `Circuit.Parser.ProcessCompiler.compileProcess` is now the visible
  external-tape Moore channel itself; supply the original parser once as the
  `scanM`/`foldM` seed. Removed `compileProcessWithInput` and its independent
  captured/scanned input sources. Whole-stream results, backtracking, and
  leftovers remain with `runParserSyntax`/`runParser`.
- Added `Circuit.Parser.Framing`: strict JSON/JSONL framing for stamped text
  posts. `TimedPost` composes the `Post`, `Stamped`, and `UTCTime` JSON codecs,
  keeping the timestamp as a flat `ts` field. `encodeRow`/`decodeRow` and
  `encodeLog`/`decodeLog` keep logs oldest-first and reject a malformed row
  with its row number, offset and reason rather than dropping it. Rows carry
  sender, audience, ancestry, and body without a separate channel field. Empty
  names round trip as ordinary text rather than being normalised or rejected.
- Added `span`, `span1`, and `peek` to `Circuit.Parser`.
- `sepBy1` now commits: a trailing separator is a parse failure rather than
  being silently swallowed. Use `try` around the separator if you genuinely
  want the old trailing-separator behaviour.
- `Circuit.Parser` module haddock now states the intact-stream law and the
  role of `try`.
- `Circuit.Stream` now warns that the `Uncons ByteString Char` instance
  exposes raw bytes as `Char`s, not decoded UTF-8.
- Readme error-path signpost: combinator failures are flat; positioned errors
  belong in the lexer layer or a different base monad.
- Added `Circuit.Parser.Json*` and `Circuit.Parser.Csv*` dialects.
- Renamed `Circuit.Stream` to `Circuit.Parser.Stream` to avoid the module-name
  clash with `circuits` and eliminate `PackageImports`.
