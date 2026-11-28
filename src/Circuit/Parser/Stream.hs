{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE FlexibleInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Stream algebra and coalgebra for token streams.
--
-- This module re-exports the neutral stream interface and list instances from
-- @circuits@, and supplies the concrete 'ByteString' and 'Text' instances.
module Circuit.Parser.Stream
  ( -- * Boundary result
    These (..),

    -- * Stream coalgebra
    Uncons (..),

    -- * Stream algebra (left construction dual)
    Cons (..),

    -- * Stream algebra (right construction dual)
    Snoc (..),
  )
where

import Circuit.Uncons (Cons (..), Snoc (..), These (..), Uncons (..))
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word8)

-- | Strict 'ByteString' as a stream of 'Char'.
--
-- /Warning/: bytes @>= 0x80@ are exposed as raw-byte 'Char's via
-- @toEnum . fromIntegral@, not decoded UTF-8. If you parse text content
-- char-wise and convert to 'String' or 'Text', multibyte characters will
-- mojibake. The safe pattern is to recognise structure byte-wise and decode
-- complete spans once (see the json/csv dialects for examples).
instance Uncons ByteString Char where
  uncons bs' = case B.uncons bs' of
    Nothing -> That bs'
    Just (w, rest)
      | B.null rest -> This (w2c w)
      | otherwise -> These (w2c w) rest
    where
      w2c = toEnum . fromIntegral

instance Cons ByteString Char where
  cons = B.cons . fromIntegral . fromEnum
  consNil = B.empty

instance Uncons ByteString Word8 where
  uncons bs' = case B.uncons bs' of
    Nothing -> That bs'
    Just (w, rest)
      | B.null rest -> This w
      | otherwise -> These w rest

instance Cons ByteString Word8 where
  cons = B.cons
  consNil = B.empty

instance Uncons Text Char where
  uncons t = case T.uncons t of
    Nothing -> That t
    Just (c, rest)
      | T.null rest -> This c
      | otherwise -> These c rest

instance Cons Text Char where
  cons = T.cons
  consNil = T.empty
