-- | Coalgebraic compiler: parser syntax trees become Moore machines over an
-- external token tape.
--
-- A parser in 'Circuit.Parser.Syntax' is already a relation. This module turns
-- that relation into a coalgebra by Brzozowski derivation:
--
-- * machine state = a parser syntax tree;
-- * input token   = the next tape element;
-- * transition    = Brzozowski derivative of the current tree;
-- * output        = the nullable value of the current tree, if any.
--
-- The regular/applicative fragment is fully supported: primitives, '@<|>@',
-- '@<*@', 'fmap', and 'many'. 'CombBind' is rejected because it is dependent
-- composition. Explicit 'SigCompose' nodes are also rejected; use the
-- 'Functor'/'Applicative'/'Alternative' constructors instead.
--
-- The runner supplies the original parser as the channel seed and owns the
-- external tape. Prefix observations do not carry stream leftovers. For
-- whole-stream parsing with a result and leftover, use
-- 'Circuit.Parser.Syntax.runParserSyntax' and 'Circuit.Parser.runParser'.
--
-- === doctests
--
-- >>> import Circuit.Channel (scanM, foldM)
-- >>> import Circuit.Parser.Syntax (charS, stringS, manyS)
-- >>> import Control.Applicative ((<|>))
--
-- >>> let p = stringS "ab" <|> stringS "a" :: ParserSyntax String Char String
-- >>> scanM p compileProcess "ab"
-- [Nothing,Just "a",Just "ab"]
--
-- >>> foldM p compileProcess "ab"
-- Just "ab"
--
-- >>> let p = manyS (charS 'a') :: ParserSyntax String Char String
-- >>> scanM p compileProcess "aaab"
-- [Just "",Just "a",Just "aa",Just "aaa",Nothing]
module Circuit.Parser.ProcessCompiler
  ( -- * External-tape Moore compiler
    compileProcess,
  )
where

import Circuit.Channel (Channel (..), Moore)
import Circuit.Parser (Cons, Uncons)
import Circuit.Parser.Syntax (ParserSyntax, derive, nullableValue)
import Prelude

-- $setup
-- >>> import Circuit.Channel (scanM, foldM)
-- >>> import Circuit.Parser.Syntax (ParserSyntax, charS, stringS, manyS)
-- >>> import Control.Applicative ((<|>))

-- | A recurrent Moore machine over parser derivatives. Supply the original
-- parser as the seed to 'scanM' or 'foldM'; its initial observation is the
-- empty-prefix result. Each commit derives the current parser from one token
-- supplied by the external tape, and each emit observes the fresh derivative.
--
-- >>> let p = stringS "ab" <|> stringS "a" :: ParserSyntax String Char String
-- >>> scanM p compileProcess "ab"
-- [Nothing,Just "a",Just "ab"]
compileProcess ::
  (Eq s, Uncons f s, Cons f s) =>
  Moore (,) (ParserSyntax f s a) (->) s (Maybe a)
compileProcess =
  Channel
    (\(p, c) -> derive c p)
    (\p -> ((), nullableValue p))
