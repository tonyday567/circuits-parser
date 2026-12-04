{-# LANGUAGE OverloadedStrings #-}

-- | Concrete JSON and JSONL framing for text posts.
--
-- A stored row carries @id@, @ts@, @from@, @to@, @edge@ and @body@.
-- Timestamps use second-precision UTC in @%Y-%m-%dT%H:%M:%S@ form. Unknown
-- fields are ignored. Authors and recipients are possibly empty lists of
-- text names; empty routing uses an empty list. Legacy singleton string
-- authors and @thread@ are accepted on decode.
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
-- missing @id@, a fractional or negative @id@, or a non-string audience is
-- refused here, while two rows that carry the same
-- @id@ are both accepted, because an id collision is invisible to a per-row
-- codec and belongs to whoever builds the id-keyed index. Which colliding row
-- wins, or whether a log carrying a collision is refused outright, is that
-- index's decision and is not settled here.
module Circuit.Parser.Framing
  ( TimedPost,
    encodePost,
    decodePost,
    encodeStamped,
    decodeStamped,
    encodeUTCTime,
    decodeUTCTime,
    encodeTimedPost,
    decodeTimedPost,
    RowError (..),
    encodeRow,
    decodeRow,
    encodeLog,
    decodeLog,
  )
where

import Circuit.Parser.Json (Json (..), decodeJson, encodeJson)
import Circuit.Parser.Json.Lexer qualified as Lexer
import Circuit.Post (Addressed (..), Post, PostF (..), Stamp (..), Stamped (..))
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
type TimedPost = Stamped UTCTime (Post [] Text Text)

-- | Encode a text post as a JSON object.
encodePost :: Post [] Text Text -> Json
encodePost = JObject . postFields

-- | Decode a text post from a JSON object.
decodePost :: Json -> Either Text (Post [] Text Text)
decodePost (JObject fields) = decodePostFields fields
decodePost _ = Left "post: expected object"

-- | Encode an annotation as one named field on a JSON object payload.
encodeStamped :: Text -> (s -> Json) -> (p -> [(Text, Json)]) -> Stamped s p -> Json
encodeStamped key encodeAnnotation encodeFields (Stamped annotation p) =
  JObject ((key, encodeAnnotation annotation) : encodeFields p)

-- | Decode one named annotation field together with its JSON object payload.
decodeStamped :: Text -> (Json -> Either Text s) -> ([(Text, Json)] -> Either Text p) -> Json -> Either Text (Stamped s p)
decodeStamped key decodeAnnotation decodeFields (JObject fields) = do
  annotation <- required key fields >>= decodeAnnotation
  p <- decodeFields fields
  pure (Stamped annotation p)
decodeStamped _ _ _ _ = Left "stamped value: expected object"

-- | Encode a UTC timestamp using second precision.
encodeUTCTime :: UTCTime -> Json
encodeUTCTime = JString . formatTimestamp

-- | Decode a second-precision UTC timestamp.
decodeUTCTime :: Json -> Either Text UTCTime
decodeUTCTime (JString value) =
  maybe
    (Left "ts: expected %Y-%m-%dT%H:%M:%S UTC timestamp")
    Right
    (parseTimeM False defaultTimeLocale "%Y-%m-%dT%H:%M:%S" (T.unpack value))
decodeUTCTime _ = Left "ts: expected string"

-- | Encode a timestamp and a post as one flat JSON object.
encodeTimedPost :: TimedPost -> Json
encodeTimedPost = encodeStamped "ts" encodeUTCTime postFields

-- | Decode a timestamp and a post from one flat JSON object.
decodeTimedPost :: Json -> Either Text TimedPost
decodeTimedPost = decodeStamped "ts" decodeUTCTime decodePostFields

postFields :: Post [] Text Text -> [(Text, Json)]
postFields p =
  [ ("id", number (stamp p)),
    ("from", JArray (V.fromList (JString <$> from addressing))),
    ("to", JArray (V.fromList (JString <$> to addressing))),
    ("edge", JArray (V.fromList (number <$> to edges))),
    ("body", JString (post body))
  ]
  where
    body = stamped p
    addressing = addressed body
    edges = edged body

decodePostFields :: [(Text, Json)] -> Either Text (Post [] Text Text)
decodePostFields fields = do
  i <- required "id" fields >>= postStamp
  authors <- authorsField fields
  audience <- arrayField "to" (text "to") fields
  provenance <- edgeField fields
  content <- required "body" fields >>= text "body"
  pure (Stamped i (PostF (Addressed authors audience) (Addressed [] provenance) content))

-- | A malformed JSONL row.
data RowError = RowError
  { rowNumber :: Int,
    rowOffset :: Int,
    rowReason :: Text
  }
  deriving (Eq, Show)

-- | Encode one stamped JSONL row, without its line terminator.
encodeRow :: TimedPost -> Text
encodeRow = decodeUtf8 . encodeJson . encodeTimedPost

-- | Decode one stamped JSONL row. A row that is not one timed post is
-- rejected with a reason; a JSON syntax failure carries the lexer's byte
-- offset inside the row when the lexer can name one.
decodeRow :: Text -> Either Text TimedPost
decodeRow line =
  case decodeJson (encodeUtf8 line) of
    Left err -> Left (syntaxError (encodeUtf8 line) err)
    Right value -> decodeTimedPost value

syntaxError :: B.ByteString -> String -> Text
syntaxError bytes err =
  case Lexer.runJsonLexerBS bytes of
    Left (offset, reason) ->
      T.pack err <> " at byte " <> T.pack (show offset) <> ": " <> T.pack reason
    Right _ -> T.pack err

-- | Encode an oldest-first log as JSONL, including a final line terminator
-- for every row.
encodeLog :: [TimedPost] -> Text
encodeLog = T.unlines . fmap encodeRow

-- | Decode an oldest-first JSONL log. Every nonblank row must decode.
decodeLog :: Text -> Either RowError [TimedPost]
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

authorsField :: [(Text, Json)] -> Either Text [Text]
authorsField fields =
  required "from" fields >>= \case
    JArray items -> traverse (text "from") (V.toList items)
    value@(JString _) -> pure <$> text "from" value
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
