{-# LANGUAGE OverloadedStrings #-}

-- | Concrete JSON and JSONL framing for text posts.
--
-- A stored row carries @id@, @ts@, @from@, @to@, @edge@ and @body@.
-- Timestamps use second-precision UTC in @%Y-%m-%dT%H:%M:%S@ form. Unknown
-- fields are ignored. Authors are a possibly empty list of nonempty names;
-- legacy singleton string authors and @thread@ are accepted on decode. The
-- legacy discard audience @[""]@
-- decodes as @[]@,
-- and this module is the sole implementation of that convention: a row whose
-- audience is @[""]@ delivers nowhere, including to a subscriber itself named
-- @""@, which 'Circuit.Post.deliversTo' would otherwise match.
--
-- Logs are oldest first, and encoding preserves that order. 'decodeLog'
-- ignores blank rows and rejects the first malformed row rather than
-- dropping it, reporting the one-based row number, the zero-based character
-- offset of the row in the input, and a reason. A row whose JSON is
-- syntactically broken names the lexer's byte offset inside the row when the
-- lexer can supply one.
--
-- The policy is part of the contract: a non-conforming row is refused and
-- named; it is never dropped, and no caller may substitute a drop for a
-- refusal. Reported loss is what makes a bad row visible, so a reader that
-- skips what it cannot parse has to say so at the same volume as it would say
-- it read the row. This matters where the codec is the only witness: a
-- missing @id@, a fractional or negative @id@, an empty sender or a
-- non-string audience is refused here, while two rows that carry the same
-- @id@ are both accepted, because an id collision is invisible to a per-row
-- codec and belongs to whoever builds the id-keyed index. Which colliding row
-- wins, or whether a log carrying a collision is refused outright, is that
-- index's decision and is not settled here.
module Circuit.Parser.Framing
  ( Stored,
    RowError (..),
    encodeStored,
    decodeStored,
    encodeRow,
    decodeRow,
    encodeLog,
    decodeLog,
  )
where

import Circuit.Parser.Json (Json (..), decodeJson, encodeJson)
import Circuit.Parser.Json.Lexer qualified as Lexer
import Circuit.Post (Post (..), Stamp (..))
import Circuit.Shared (Stamped (..))
import Data.ByteString qualified as B
import Data.Maybe (catMaybes)
import Data.Scientific (Scientific, base10Exponent, coefficient)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Time (UTCTime, defaultTimeLocale, formatTime, parseTimeM)
import Data.Vector qualified as V
import Numeric.Natural (Natural)
import Prelude

-- | A text post with its UTC timestamp. Post identity lives in the post.
type Stored = Stamped UTCTime (Post Text Text)

-- | A malformed JSONL row.
data RowError = RowError
  { rowNumber :: Int,
    rowOffset :: Int,
    rowReason :: Text
  }
  deriving (Eq, Show)

-- | Encode a stamped post as a JSON object.
encodeStored :: Stored -> Json
encodeStored (Stamped ts (Post i from' to' edge' body')) =
  JObject
    [ ("id", number i),
      ("ts", JString (formatTimestamp ts)),
      ("from", JArray (V.fromList (JString <$> from'))),
      ("to", JArray (V.fromList (JString <$> to'))),
      ("edge", JArray (V.fromList (number <$> edge'))),
      ("body", JString body')
    ]

-- | Decode a stamped post from a JSON object.
decodeStored :: Json -> Either Text Stored
decodeStored (JObject fields) = do
  ts <- required "ts" fields >>= timestamp
  i <- required "id" fields >>= postStamp
  authors <- authorsField fields
  audience <- normaliseAudience <$> arrayField "to" (text "to") fields
  provenance <- edgeField fields
  content <- required "body" fields >>= text "body"
  pure (Stamped ts (Post i authors audience provenance content))
decodeStored _ = Left "stored post: expected object"

-- | Encode one stamped JSONL row, without its line terminator.
encodeRow :: Stored -> Text
encodeRow = decodeUtf8 . encodeJson . encodeStored

-- | Decode one stamped JSONL row. A row that is not one stored post is
-- rejected with a reason; a JSON syntax failure carries the lexer's byte
-- offset inside the row when the lexer can name one.
decodeRow :: Text -> Either Text Stored
decodeRow line =
  case decodeJson (encodeUtf8 line) of
    Left err -> Left (syntaxError (encodeUtf8 line) err)
    Right value -> decodeStored value

syntaxError :: B.ByteString -> String -> Text
syntaxError bytes err =
  case Lexer.runJsonLexerBS bytes of
    Left (offset, reason) ->
      T.pack err <> " at byte " <> T.pack (show offset) <> ": " <> T.pack reason
    Right _ -> T.pack err

-- | Encode an oldest-first log as JSONL, including a final line terminator
-- for every row.
encodeLog :: [Stored] -> Text
encodeLog = T.unlines . fmap encodeRow

-- | Decode an oldest-first JSONL log. Every nonblank row must decode.
decodeLog :: Text -> Either RowError [Stored]
decodeLog content = catMaybes <$> traverse decodeAt rows
  where
    lines' = T.lines content
    offsets = scanl (\offset line -> offset + T.length line + 1) 0 lines'
    rows = zip3 [1 ..] offsets lines'
    decodeAt (row, offset, line)
      | T.null (T.strip line) = Right Nothing
      | otherwise =
          either
            (Left . RowError row offset)
            (Right . Just)
            (decodeRow line)

formatTimestamp :: UTCTime -> Text
formatTimestamp = T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S"

timestamp :: Json -> Either Text UTCTime
timestamp (JString value) =
  maybe
    (Left "ts: expected %Y-%m-%dT%H:%M:%S UTC timestamp")
    Right
    (parseTimeM False defaultTimeLocale "%Y-%m-%dT%H:%M:%S" (T.unpack value))
timestamp _ = Left "ts: expected string"

required :: Text -> [(Text, Json)] -> Either Text Json
required key fields =
  case values key fields of
    [value] -> Right value
    [] -> Left (key <> ": missing")
    _ -> Left (key <> ": duplicate")

values :: Text -> [(Text, Json)] -> [Json]
values key fields = [value | (key', value) <- fields, key == key']

arrayField :: Text -> (Json -> Either Text a) -> [(Text, Json)] -> Either Text [a]
arrayField key decode fields =
  required key fields >>= \value ->
    case value of
      JArray items -> traverse decode (V.toList items)
      _ -> Left (key <> ": expected array")

text :: Text -> Json -> Either Text Text
text _ (JString value) = Right value
text key _ = Left (key <> ": expected string")

sender :: Json -> Either Text Text
sender (JString value)
  | T.null value = Left "from: expected nonempty string"
  | otherwise = Right value
sender _ = Left "from: expected string"

normaliseAudience :: [Text] -> [Text]
normaliseAudience [""] = []
normaliseAudience audience = audience

authorsField :: [(Text, Json)] -> Either Text [Text]
authorsField fields =
  required "from" fields >>= \case
    JArray items -> traverse sender (V.toList items)
    value@(JString _) -> pure <$> sender value
    _ -> Left "from: expected string or array"

edgeField :: [(Text, Json)] -> Either Text [Stamp]
edgeField fields =
  case values "edge" fields of
    [] -> arrayField "thread" postStamp fields
    [_] -> arrayField "edge" postStamp fields
    _ -> Left "edge: duplicate"

postStamp :: Json -> Either Text Stamp
postStamp (JNumber value) =
  maybe (Left "id/edge: expected nonnegative integer") (Right . Stamp) (naturalNumber value)
postStamp _ = Left "id/edge: expected number"

number :: Stamp -> Json
number (Stamp i) = JNumber (fromIntegral i)

naturalNumber :: Scientific -> Maybe Natural
naturalNumber value
  | c < 0 = Nothing
  | e >= 0 = Just (fromInteger (c * 10 ^ e))
  | r == 0 = Just (fromInteger q)
  | otherwise = Nothing
  where
    c = coefficient value
    e = base10Exponent value
    (q, r) = c `divMod` (10 ^ negate e)
