{-# LANGUAGE OverloadedStrings #-}

-- | What a @[Load]@ run means: @[Specs]@ lines, and whether a finished run
-- passed, failed, or can't say.
--
-- A run says something about the target only if hh200 did its own part: every
-- user started on time and could send. When it didn't, a pass means nothing,
-- and neither does slowness or a missing answer. Only a wrong answer is still
-- the target's.
module Hh200.Verdict
    ( Outcome (..)
    , UserEnd (..)
    , Results (..)
    , Verdict (..)
    , Check (..)
    , judge
    , lateAfterMs
    , parseSpec
    , parseWithin
    , withFailedSpec
    , specText
    , showDuration
    ) where

import           Data.Aeson (ToJSON (..), object, (.=))
import           Data.List (group, sort, sortOn)
import           Data.Maybe (fromMaybe, listToMaybe)
import           Data.Ord (Down (..))
import           Data.Text (Text)
import qualified Data.Text as Text
import           Text.Read (readMaybe)

import           Hh200.Database (RunHealth (..))
import           Hh200.Types (Bound (..), Limit (..), Load (..), Spec (..), parseDuration)

data Outcome = Passed | Failed | Inconclusive
    deriving (Show, Eq)

-- | How one user's run of the script ended.
data UserEnd
    = Finished
    | WrongAnswer       -- ^ a response failed a check
    | NoAnswer          -- ^ a request got no response
    | OurFault Text     -- ^ hh200 or this machine couldn't send, and why
    | Unfinished        -- ^ the run was stopped first
    deriving (Show, Eq)

data Results = Results
    { rsEnds   :: [UserEnd]       -- ^ one per user
    , rsTimes  :: [Maybe Double]  -- ^ each request's response time in ms; 'Nothing' without a response
    , rsHealth :: RunHealth       -- ^ whether each user's first request left on time
    , rsPlanned :: [Double]       -- ^ when each user should have started, in seconds from the first
    , rsStarted :: [Double]       -- ^ when the ones that did, did
    , rsOpen   :: [(Double, Double)]  -- ^ when each request was open: from, to
    }

data Verdict = Verdict
    { vdOutcome :: Outcome
    , vdReport  :: Text  -- ^ for the user; the first line starts with the outcome
    , vdReasons :: [Text]  -- ^ what hh200's own side did wrong
    , vdChecks  :: [Check]
    , vdLatestMs :: Double  -- ^ how late the latest user started
    , vdOpenAtOnce :: Int  -- ^ the most requests open at the same moment
    , vdStarts  :: [(Double, Int, Int)]  -- ^ over time, in seconds: users due by then, and started
    }

-- | A spec, and what the run measured.
data Check = Check
    { ckLine     :: Text
    , ckMeasured :: Text
    , ckHolds    :: Bool
    }

instance ToJSON Verdict where
    toJSON v = object
        [ "outcome" .= case vdOutcome v of { Passed -> "passed" :: Text; Failed -> "failed"; Inconclusive -> "inconclusive" }
        , "reasons" .= vdReasons v
        , "checks" .= [ object [ "line" .= ckLine c, "measured" .= ckMeasured c, "holds" .= ckHolds c ] | c <- vdChecks v ]
        , "latestMs" .= vdLatestMs v
        , "openAtOnce" .= vdOpenAtOnce v
        , "starts" .= vdStarts v
        ]

-- | How late a user may start, in milliseconds, before the run says more about
-- this machine than about the target.
lateAfterMs :: Double
lateAfterMs = 100

judge :: Load -> Results -> Verdict
judge load rs = Verdict
    { vdOutcome = outcome
    , vdReport = Text.unlines (headline : table)
    , vdReasons = excuses
    , vdChecks = [ Check (specText s) (measured s) (holds failures s) | s <- specs ]
    , vdLatestMs = latest
    , vdOpenAtOnce = mostAtOnce (rsOpen rs)
    , vdStarts = startsOverTime (rsPlanned rs) (rsStarted rs)
    }
  where
    outcome
        | null excuses = if null broken then Passed else Failed
        | null brokenForSure = Inconclusive
        | otherwise = Failed

    headline = case outcome of
        Passed -> "passed: " <> arrival
        Failed -> "failed: " <> Text.intercalate ", " (map specText (if null excuses then broken else brokenForSure))
        Inconclusive -> "inconclusive: " <> Text.intercalate "; " excuses

    specs = loadSpecs load
    broken = filter (not . holds failures) specs
    -- With our own side in doubt, only wrong answers count.
    brokenForSure = [ s | s@(FailedSpec {}) <- specs, not (holds wrong s) ]

    ends = rsEnds rs
    count p = length (filter p ends)
    failures = count (`notElem` [Finished, Unfinished])
    wrong = count (== WrongAnswer)
    unfinished = count (== Unfinished)

    -- What hh200 didn't do right.
    excuses =
        [ counted n "user" <> " couldn't send: " <> why
        | (why, n) <- mostCommonFirst [ why | OurFault why <- ends ] ]
        ++ [ "stopped with " <> counted unfinished "user" <> " unfinished" | unfinished > 0 ]
        ++ [ "a user started " <> millis latest <> " late, and more than " <> millis lateAfterMs
             <> " is too late to blame the target" | healthSuspect (rsHealth rs) ]
    latest = healthMaxLagMs (rsHealth rs)

    holds failed spec = case spec of
        FailedSpec _ bound (Users n) -> within bound (toInteger failed) (toInteger n)
        FailedSpec _ bound (PercentOfUsers n) ->
            within bound (100 * toInteger failed) (toInteger n * toInteger (loadUsers load))
        PercentileSpec _ p bound micros -> maybe False (\ms -> within bound ms (fromIntegral micros / 1000)) (percentile p)
    within bound a b = case bound of
        AtMost -> a <= b
        Below -> a < b

    -- Nearest rank. A request without a response is slower than any limit.
    percentile :: Int -> Maybe Double
    percentile p = fromMaybe Nothing (listToMaybe (drop (rank - 1) times))
      where rank = max 1 ((p * length times + 99) `div` 100)
    times = map Just (sort [ t | Just t <- rsTimes rs ]) ++ filter (== Nothing) (rsTimes rs)

    arrival = counted (loadUsers load) "user" <> (if loadWithin load == 0
        then " at the same instant"
        else " within " <> showDuration (loadWithin load))

    table = [ "  " <> Text.justifyLeft widest ' ' name <> "  " <> value | (name, value) <- rows ]
    widest = maximum (map (Text.length . fst) rows)
    rows = [ (specText s, measured s) | s <- specs ] ++ [ ("started on time", "latest " <> millis latest <> " late") ]
    measured spec = case spec of
        FailedSpec {} -> grouped failures <> " of " <> counted (loadUsers load) "user" <> " failed"
        PercentileSpec _ p _ _ -> maybe "no response" millis (percentile p)
            <> ", over " <> counted (length times) "request"

-- | The most intervals that overlap; one that ends as another starts doesn't.
mostAtOnce :: [(Double, Double)] -> Int
mostAtOnce spans = maximum (0 : scanl (+) 0 [ d | (_, d) <- sort ([ (from, 1) | (from, _) <- spans ] ++ [ (to, -1) | (_, to) <- spans ]) ])

-- | At 41 moments over the run, how many users were due and how many had started.
startsOverTime :: [Double] -> [Double] -> [(Double, Int, Int)]
startsOverTime planned started = [ (t, by t planned, by t started) | end > 0, i <- [0 .. 40 :: Int], let t = end * fromIntegral i / 40 ]
  where
    end = maximum (0 : planned ++ started)
    by t = length . filter (<= t)

mostCommonFirst :: [Text] -> [(Text, Int)]
mostCommonFirst whys = sortOn (Down . snd) [ (w, length g) | g@(w : _) <- group (sort whys) ]

specText :: Spec -> Text
specText spec = case spec of
    FailedSpec t _ _ -> t
    PercentileSpec t _ _ _ -> t

-- ---------------------------------------------------------------------------
-- Reading a script
-- ---------------------------------------------------------------------------

-- | A run where users failed doesn't pass unless the script says how many may.
withFailedSpec :: [Spec] -> [Spec]
withFailedSpec specs
    | null [ () | FailedSpec {} <- specs ] = FailedSpec "failed == 0" AtMost (Users 0) : specs
    | otherwise = specs

-- | @within@, in microseconds: a duration, or @0s@ for everyone at once.
parseWithin :: Text -> Maybe Int
parseWithin t
    | t == "0s" = Just 0
    | otherwise = parseDuration t

-- | A @[Specs]@ line, or what is wrong with it and how to write it.
parseSpec :: Text -> Either (Text, Text) Spec
parseSpec written = case name of
    "failed" -> case op of
        "==" | value == "0" -> Right (FailedSpec text AtMost (Users 0))
             | otherwise -> Left ("only failed == 0 takes '=='", "to allow some, write failed <= 5 or failed <= 1%")
        _ -> do
            bound <- bounded
            case limit of
                Just l -> Right (FailedSpec text bound l)
                Nothing -> Left ("not a number of users: " <> value, "write failed == 0, failed <= 5 or failed <= 1%")
    _ | Just p <- percentileName -> do
            bound <- bounded
            case parseDuration value of
                Just micros -> Right (PercentileSpec text p bound micros)
                Nothing -> Left ("not a duration: " <> value, "write " <> name <> " <= 500ms, or 1s")
      | otherwise -> Left ("unknown measurement '" <> name <> "'",
            "a spec is about 'failed', the users whose script failed, or a percentile of the response times, such as p95")
  where
    text = Text.unwords (filter (not . Text.null) [name, op, value])
    (before, rest) = Text.break isOp (Text.strip written)
    name = Text.strip before
    (op, after) = Text.span isOp rest
    value = Text.strip after
    isOp = (`elem` ("<>=!" :: String))

    bounded = case op of
        "<=" -> Right AtMost
        "<" -> Right Below
        _ -> Left ("'" <> op <> "' can't be used here", "a spec sets the most that is allowed, with <= or <")

    percentileName = do
        digits <- Text.stripPrefix "p" name
        n <- wholeNumber digits
        if n >= 1 && n <= 99 then Just n else Nothing
    limit = case Text.stripSuffix "%" value of
        Just digits -> PercentOfUsers <$> (wholeNumber digits >>= \n -> if n <= 100 then Just n else Nothing)
        Nothing -> Users <$> wholeNumber value

-- | Up to nine digits, so it always fits.
wholeNumber :: Text -> Maybe Int
wholeNumber t
    | not (Text.null t), Text.length t <= 9, Text.all (`elem` ['0' .. '9']) t = readMaybe (Text.unpack t)
    | otherwise = Nothing

-- ---------------------------------------------------------------------------
-- Words
-- ---------------------------------------------------------------------------

counted :: Int -> Text -> Text
counted n noun = grouped n <> " " <> noun <> (if n == 1 then "" else "s")

-- | @1,200@.
grouped :: Int -> Text
grouped = Text.reverse . Text.intercalate "," . Text.chunksOf 3 . Text.reverse . Text.pack . show

millis :: Double -> Text
millis ms = grouped (ceiling ms) <> " ms"

showDuration :: Int -> Text
showDuration micros
    | (s, 0) <- micros `divMod` 1000000 = Text.pack (show s) <> "s"
    | otherwise = Text.pack (show (micros `div` 1000)) <> "ms"
