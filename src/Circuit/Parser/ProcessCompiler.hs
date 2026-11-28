{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Coalgebraic compiler: parser syntax trees become Process state machines.
--
-- A parser in 'Circuit.Parser.Syntax' is already a relation. This module turns
-- that relation into a coalgebra by Brzozowski derivation:
--
-- * machine state = a parser syntax tree;
-- * input token   = the next stream element;
-- * transition    = Brzozowski derivative of the current tree;
-- * output        = the nullable value of the current tree, if any.
--
-- The regular/applicative fragment is fully supported: primitives, '@<|>@',
-- '@<*@', 'fmap', and 'many'. 'CombBind' is rejected because it is dependent
-- composition. Explicit 'SigCompose' nodes are also rejected; use the
-- 'Functor'/'Applicative'/'Alternative' constructors instead.
--
-- === doctests
--
-- >>> import Circuit.Channel (scanM, foldM)
-- >>> import Circuit.Parser.Syntax (charS, stringS, manyS)
-- >>> import Control.Applicative ((<|>))
--
-- >>> let p = stringS "ab" <|> stringS "a" :: ParserSyntax String Char String
-- >>> scanM p (compileProcess p) "ab"
-- [Nothing,Just "a",Just "ab"]
--
-- >>> foldM p (compileProcess p) "ab"
-- Just "ab"
--
-- >>> let p = manyS (charS 'a') :: ParserSyntax String Char String
-- >>> scanM p (compileProcess p) "aaab"
-- [Just "",Just "a",Just "aa",Just "aaa",Nothing]
module Circuit.Parser.ProcessCompiler
  ( -- * Plain Moore compiler
    compileProcess,
    compileProcessWithInput,
  )
where

import Circuit.Channel (Channel (..), Moore)
import Circuit.Parser (Cons (..), Uncons (..))
import Circuit.Parser.Syntax (ParserSyntax, derive, nullableValue)
import Data.Proxy (Proxy (..))
import Data.These (These (..))
import Prelude

-- $setup
-- >>> import Circuit.Channel (scanM, foldM)
-- >>> import Circuit.Parser.Syntax (ParserSyntax, charS, stringS, manyS)
-- >>> import Control.Applicative ((<|>))

-- | Drop one element from a stream, returning the empty stream if the element
-- was the last one.
dropOne :: forall f s. (Uncons f s, Cons f s) => Proxy s -> f -> f
dropOne _ xs = case uncons @f @s xs of
  These _ rest -> rest
  This _ -> consNil @f @s
  That _ -> xs

-- | Compile a parser into a recurrent Moore machine whose output is the parse
-- result of the prefix consumed so far. Supply the original parser as the seed
-- to 'scanM' or 'foldM'; its initial observation is the empty-prefix result.
--
-- >>> let p = stringS "ab" <|> stringS "a" :: ParserSyntax String Char String
-- >>> scanM p (compileProcess p) "ab"
-- [Nothing,Just "a",Just "ab"]
compileProcess ::
  (Eq s, Uncons f s, Cons f s) =>
  ParserSyntax f s a ->
  Moore (,) (ParserSyntax f s a) (->) s (Maybe a)
compileProcess _ =
  Channel
    (\(p, c) -> derive c p)
    (\p -> ((), nullableValue p))

-- | Compile a parser into a recurrent Moore machine tied to a known input
-- stream. The channel carries the current derivative and remaining suffix.
-- Supply @(parser,input)@ as the runner seed.
--
-- The scanned tape must be a prefix of the captured input, starting with its
-- first token. The captured input is authoritative for leftovers; no check
-- compares its tokens with the scanned tape. If the two diverge, the
-- derivative and the leftover describe different streams:
--
-- >>> let p = stringS "ab" <|> stringS "a" :: ParserSyntax String Char String
-- >>> scanM (p, "ab") (compileProcessWithInput "ab" p) "aX"
-- [Nothing,Just ("a","b"),Nothing]
--
-- The first post-commit output's @"b"@ comes from the captured @"ab"@, not
-- from the scanned @"aX"@. With a matching tape, each successful output pairs
-- a parse of the consumed prefix with the corresponding suffix.
--
-- >>> let p = stringS "ab" <|> stringS "a" :: ParserSyntax String Char String
-- >>> scanM (p, "ab") (compileProcessWithInput "ab" p) "ab"
-- [Nothing,Just ("a","b"),Just ("ab","")]
compileProcessWithInput ::
  forall f s a.
  (Eq s, Uncons f s, Cons f s) =>
  f ->
  ParserSyntax f s a ->
  Moore (,) (ParserSyntax f s a, f) (->) s (Maybe (a, f))
compileProcessWithInput _ _ =
  Channel
    (\((p, rest), c) -> (derive c p, dropOne (Proxy @s) rest))
    (\(p, rest) -> ((), (,rest) <$> nullableValue p))
