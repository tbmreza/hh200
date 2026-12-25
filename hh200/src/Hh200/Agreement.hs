{-# LANGUAGE OverloadedStrings #-}

-- | How a load test relates to what was asked for: @agreed:@ lines, which say
-- who accepted the line above them, and the part of the report that sets the
-- words of the question beside the lines that were run.
--
-- An agreement repeats the value it is about. When the line changes later, the
-- two differ, and nobody has agreed to the new value yet.
module Hh200.Agreement
    ( Setting (..)
    , parseAgreement
    , agreesWith
    , loadSettings
    , settingName
    , readingReport
    ) where

import           Control.Applicative ((<|>))
import           Data.List (nub)
import           Data.Maybe (fromMaybe, isJust)
import           Data.Text (Text)
import qualified Data.Text as Text
import           Data.Time (ZonedTime)
import           Data.Time.Format (defaultTimeLocale, parseTimeM)

import           Hh200.Types (Agreement (..), Limit (..), Load (..), Phrase (..), Question (..), Spec (..), parseCount)
import           Hh200.Verdict (showDuration, parseSpec, parseWithin, specText)

-- | A line of @[Load]@ or @[Specs]@ that can be agreed to.
data Setting
    = UsersAre Int
    | Within Int  -- ^ microseconds
    | Meets Spec
    deriving (Show, Eq)

-- | The name a phrase links to.
settingName :: Setting -> Text
settingName s = case s of
    UsersAre _ -> "users"
    Within _ -> "within"
    Meets (FailedSpec {}) -> "failed"
    Meets (PercentileSpec _ p _ _) -> "p" <> Text.pack (show p)

loadSettings :: Load -> [Setting]
loadSettings load = UsersAre (loadUsers load) : Within (loadWithin load) : map Meets (loadSpecs load)

-- | @10s by Dana at 2026-12-25 08:36:14 +07:00@. The name may be left out.
parseAgreement :: Text -> Maybe Agreement
parseAgreement written = do
    let (before, at) = Text.breakOnEnd " at " written
        (value, by) = Text.breakOn " by " (Text.dropEnd 4 before)
        name = Text.strip (Text.drop 4 by)
        agreement = Agreement
            { agValue = Text.strip value
            , agBy = if Text.null by then Nothing else Just name
            , agAt = Text.strip at }
    if Text.null (agValue agreement) || agBy agreement == Just "" || not (isTime (agAt agreement))
        then Nothing
        else Just agreement
  where
    isTime t = isJust (foldr (\format r -> (parseTimeM False defaultTimeLocale format (Text.unpack t) :: Maybe ZonedTime) <|> r) Nothing
        ["%Y-%m-%d %H:%M:%S %Ez", "%Y-%m-%d %H:%M %Ez", "%Y-%m-%d %H:%M:%S", "%Y-%m-%d %H:%M", "%Y-%m-%d"])

-- | Whether the value is the setting's own; 'Nothing' if it can't be a value
-- of that setting.
agreesWith :: Setting -> Text -> Maybe Bool
agreesWith s value = case s of
    UsersAre n -> (== n) <$> parseCount value
    Within w -> (== w) <$> parseWithin value
    Meets spec -> case parseSpec (settingName s <> " <= " <> value) of
        Right (FailedSpec _ _ l) | FailedSpec _ _ l' <- spec -> Just (none l == none l')
        Right (PercentileSpec _ _ _ t) | PercentileSpec _ _ _ t' <- spec -> Just (t == t')
        _ -> Nothing
  where
    none l = if l == PercentOfUsers 0 then Users 0 else l

-- | The question, phrase by phrase, with the lines that stand for it and
-- whether they were agreed to; then the lines no phrase stands for. Without a
-- question, only the agreements. Empty when the script has neither.
readingReport :: [Question] -> Load -> Text
readingReport questions load
    | null questions = if null (loadAgreed load) then "" else Text.unlines ("agreements" : table [ ("", s) | s <- loadSettings load ])
    | otherwise = Text.unlines (concatMap asked questions ++ added)
  where
    asked q = ("asked: " <> quAsked q) : table
        [ (label, s) | p <- quPhrases q, (label, s) <- zip (phText p : repeat "") (standingFor p) ]
    standingFor p = [ s | name <- phAbout p, s <- loadSettings load, settingName s == name ]
    phrases = concatMap quPhrases questions
    linked = nub (concatMap phAbout phrases)
    added = case [ ("", s) | s <- loadSettings load, settingName s `notElem` linked, s /= Within 0 ] of
        [] -> []
        rows -> "added by us" : table rows

    table rows = [ "  " <> Text.justifyLeft widest ' ' label <> (if widest == 0 then "" else "  ") <> shown s <> standing s | (label, s) <- rows ]
      where widest = maximum (0 : map (Text.length . fst) rows)
    shown s = case s of
        UsersAre n -> "users: " <> Text.pack (show n)
        Within w -> "within: " <> showDuration w
        Meets spec -> specText spec

    standing s = case lookup (key s) (loadAgreed load) of
        Just a | agreesWith s (agValue a) == Just True -> ", agreed" <> maybe "" (" by " <>) (agBy a) <> " at " <> agAt a
               | otherwise -> ", not agreed: " <> fromMaybe "they" (agBy a) <> " agreed to " <> agValue a <> " at " <> agAt a
        Nothing | literal s -> ""
                | otherwise -> ", not agreed"
    key s = case s of
        Meets spec -> specText spec
        _ -> settingName s

    -- Lines that say no less than the words do, so need no agreement.
    literal s = case s of
        UsersAre n -> said (saysNumber n)
        Within w -> w == 0 || said (saysDuration w)
        Meets (FailedSpec _ _ l) -> l `elem` [Users 0, PercentOfUsers 0]
        Meets (PercentileSpec _ p _ t) -> said (\words' -> saysNumber p words' && saysDuration t words')
      where said test = any (test . phText) [ p | p <- phrases, settingName s `elem` phAbout p ]

saysNumber :: Int -> Text -> Bool
saysNumber n t = n `elem` [ m | (m, _) <- numbers t ]

-- | Whether the words name this time, in microseconds: @10 seconds@, @10s@.
saysDuration :: Int -> Text -> Bool
saysDuration micros t = or [ parseWithin (Text.pack (show n) <> unit) == Just micros | (n, word) <- numbers t, Just unit <- [unitOf word] ]
  where
    unitOf word
        | word `elem` ["ms", "millisecond", "milliseconds"] = Just "ms"
        | word `elem` ["s", "sec", "secs", "second", "seconds"] = Just "s"
        | word `elem` ["m", "min", "mins", "minute", "minutes"] = Just "m"
        | otherwise = Nothing

-- | Each whole number, with the word right after it.
numbers :: Text -> [(Int, Text)]
numbers t = case Text.span isDigit' (Text.dropWhile (not . isDigit') (Text.toLower (Text.filter (/= ',') t))) of
    (digits, rest)
        | Text.null digits -> []
        | Just n <- parseCount digits -> (n, Text.takeWhile isLetter (Text.dropWhile (`elem` (" -" :: String)) rest)) : numbers rest
        | otherwise -> numbers rest
  where
    isDigit' = (`elem` ['0' .. '9'])
    isLetter = (`elem` ['a' .. 'z'])
