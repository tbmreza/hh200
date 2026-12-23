{-# LANGUAGE OverloadedStrings #-}

-- | Words a response that failed its checks, for stderr.
module Hh200.Report
    ( failureReport
    , statusProblem
    , headerProblem
    , bodyExcerpt
    , messageHead
    ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import           Data.Char (isControl, isSpace)
import           Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import           Data.Text.Encoding.Error (lenientDecode)
import           Network.HTTP.Types.Status (Status (..))

-- | One @error: REQUEST: PROBLEM@ line per problem, then the start of the
-- response body: a server usually explains a 4xx there.
failureReport :: Text -> [Text] -> BL.ByteString -> Text
failureReport label problems body = Text.intercalate "\n" $
    [ "error: " <> label <> ": " <> p | p <- problems ] ++ map ("  " <>) (bodyExcerpt body)

-- | An unexpected status. The codes are the script's; none means it has no
-- @HTTP@ line, so only 200 passes.
statusProblem :: Status -> [Status] -> Text
statusProblem got expected =
    "got " <> code got <> reason <> ", expected " <> wanted
  where
    code = Text.pack . show . statusCode
    reason = case Text.strip (decode (statusMessage got)) of
        "" -> ""
        r -> " " <> printable r
    wanted
        | null expected, statusCode got >= 200, statusCode got < 300 =
            "200 (write HTTP " <> code got <> " below the request to accept it)"
        | null expected = "200"
        | otherwise = Text.intercalate " or " (map code expected)

-- | A response header without the expected value, given the values it has.
headerProblem :: BS.ByteString -> BS.ByteString -> [BS.ByteString] -> Text
headerProblem name expected got =
    "response header " <> decode name <> " is " <> actual <> ", expected " <> quoted expected
  where
    actual = if null got then "missing" else Text.intercalate " and " (map quoted got)
    quoted v = "\"" <> printable (decode v) <> "\""

-- | The start of a body as lines that are safe to print on a terminal, or a
-- note that it's binary. Nothing for an empty body.
bodyExcerpt :: BL.ByteString -> [Text]
bodyExcerpt body
    | BL.null body = []
    | Text.any binary text = ["(" <> Text.pack (show (BL.length body)) <> " bytes of binary data)"]
    | otherwise = map printable (Text.lines shown) ++ [ "..." | cut ]
  where
    -- Bytes first, so a huge body isn't decoded; the cut may split a character.
    text = Text.dropWhileEnd (== '\xFFFD') (decode (BL.toStrict (BL.take (fromIntegral maxChars * 4) body)))
    firstLines = Text.intercalate "\n" (take maxLines (Text.lines text))
    shown = Text.take maxChars firstLines
    cut = Text.length shown < Text.length (Text.stripEnd text) || BL.length body > fromIntegral maxChars * 4
    binary c = c == '\xFFFD' || c == '\0'
    maxLines = 20
    maxChars = 1000 :: Int

-- | A request's or response's first line and headers, each line behind a
-- marker, as @--verbose@ shows them.
messageHead :: Text -> Text -> [(BS.ByteString, BS.ByteString)] -> Text
messageHead marker firstLine headers = Text.intercalate "\n" $
    [ marker <> " " <> printable l | l <- firstLine : [ decode k <> ": " <> decode v | (k, v) <- headers ] ]

-- | Without control characters, which could drive the terminal.
printable :: Text -> Text
printable = Text.filter (not . isControl) . Text.map (\c -> if isSpace c then ' ' else c)

decode :: BS.ByteString -> Text
decode = TE.decodeUtf8With lenientDecode
