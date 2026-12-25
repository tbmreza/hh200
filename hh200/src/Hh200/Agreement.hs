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
    , settingKey
    , settingText
    , settingValue
    , Reading (..)
    , Difference (..)
    , readings
    , readingReport
    ) where

import           Control.Applicative ((<|>))
import           Data.Maybe (fromMaybe, isJust)
import           Data.Text (Text)
import qualified Data.Text as Text
import           Data.Time (ZonedTime)
import           Data.Time.Format (defaultTimeLocale, parseTimeM)

import           Hh200.Types (Agreement (..), Limit (..), Load (..), Phrase (..), Question (..), Spec (..), parseCount, quAsked, quPhrases)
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

-- | What 'loadAgreed' has its agreement under.
settingKey :: Setting -> Text
settingKey s = case s of
    Meets spec -> specText spec
    _ -> settingName s

-- | The line, as the report shows it.
settingText :: Setting -> Text
settingText s = case s of
    UsersAre n -> "users: " <> Text.pack (show n)
    Within w -> "within: " <> showDuration w
    Meets spec -> specText spec

-- | What an agreement to the line repeats.
settingValue :: Setting -> Text
settingValue = Text.strip . Text.takeWhileEnd (`notElem` (":<=" :: String)) . settingText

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

-- | How a line differs from the words it stands for.
data Difference
    = Same    -- ^ it says no less than they do
    | Easier  -- ^ the target gets off lighter
    | Added   -- ^ they don't say
    deriving (Show, Eq)

-- | A line of the script, against the questions.
data Reading = Reading
    { rdSetting    :: Setting
    , rdText       :: Text
    , rdLinked     :: Bool  -- ^ a phrase links to it
    , rdDifference :: Difference
    , rdAgreement  :: Maybe (Agreement, Bool)  -- ^ and whether it is to the line's value
    }

readings :: [Question] -> Load -> [Reading]
readings questions load = map reading (loadSettings load)
  where
    phrases = concatMap quPhrases questions
    reading s = Reading
        { rdSetting = s
        , rdText = settingText s
        , rdLinked = linked
        , rdDifference = difference
        , rdAgreement = (\a -> (a, agreesWith s (agValue a) == Just True)) <$> lookup (settingKey s) (loadAgreed load)
        }
      where
        about = [ phText p | p <- phrases, settingName s `elem` phAbout p ]
        linked = not (null about)
        difference = case s of
            UsersAre n | any (saysNumber n) about -> Same
                       | otherwise -> Added
            Within w | w == 0 || any (saysDuration w) about -> Same
                     | linked -> Easier
                     | otherwise -> Added
            Meets (FailedSpec _ _ l) | l `elem` [Users 0, PercentOfUsers 0] -> Same
                                     | otherwise -> Easier
            Meets (PercentileSpec _ p _ t) | any (\words' -> saysNumber p words' && saysDuration t words') about -> Same
                                           | otherwise -> Added

-- | The question, phrase by phrase, with the lines that stand for it and
-- whether they were agreed to; then the lines no phrase stands for. Without a
-- question, only the agreements. Empty when the script has neither.
readingReport :: [Question] -> Load -> Text
readingReport questions load
    | null questions = if null (loadAgreed load) then "" else Text.unlines ("agreements" : table [ ("", r) | r <- rows ])
    | otherwise = Text.unlines (concatMap asked questions ++ added)
  where
    rows = readings questions load
    asked q = ("asked: " <> quAsked q) : table
        [ (label, r) | p <- quPhrases q, (label, r) <- zip (phText p : repeat "") (standingFor p) ]
    standingFor p = [ r | name <- phAbout p, r <- rows, settingName (rdSetting r) == name ]
    added = case [ ("", r) | r <- rows, not (rdLinked r), rdSetting r /= Within 0 ] of
        [] -> []
        more -> "added by us" : table more

    table labelled = [ "  " <> Text.justifyLeft widest ' ' label <> (if widest == 0 then "" else "  ") <> rdText r <> standing r | (label, r) <- labelled ]
      where widest = maximum (0 : map (Text.length . fst) labelled)

    standing r = case rdAgreement r of
        Just (a, True) -> ", agreed" <> maybe "" (" by " <>) (agBy a) <> " at " <> agAt a
        Just (a, False) -> ", not agreed: " <> fromMaybe "they" (agBy a) <> " agreed to " <> agValue a <> " at " <> agAt a
        Nothing | rdDifference r == Same -> ""
                | otherwise -> ", not agreed"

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
