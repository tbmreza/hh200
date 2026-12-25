{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | What the dashboard shows about @.hhs.md@ documents: the question each one
-- asks, how its script differs from the words, and what its runs answered.
module Hh200.Questions
    ( listQuestions
    , getQuestion
    , AgreeRequest (..)
    , AgreeError (..)
    , agree
    , runAnswer
    ) where

import           Control.Exception (IOException, SomeException, bracketOnError, try)
import           Control.Monad (filterM)
import           Data.Aeson (FromJSON (..), Value (..), decodeStrict, object, withObject, (.:), (.:?), (.=))
import           Data.Aeson.Types (Pair)
import qualified Data.ByteString as BS
import           Data.List (sort)
import           Data.Maybe (fromMaybe)
import           Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import           Data.Time (defaultTimeLocale, formatTime, getZonedTime)
import           Database.SQLite.Simple (Connection)
import           System.Directory (copyPermissions, doesDirectoryExist, doesFileExist, listDirectory, pathIsSymbolicLink, removeFile, renameFile)
import           System.FilePath (makeRelative, takeDirectory, takeFileName, (</>))
import           System.IO (hClose, openBinaryTempFile)

import           Hh200.Agreement (Difference (..), Reading (..), readings, settingName)
import           Hh200.Database (RunRow (..), countRequests, getRunScript, getRunVerdict, runsOfScript)
import           Hh200.Document (docTitle, isDocument, readDocument)
import           Hh200.Runner (resolveScriptPath, scriptRoot)
import           Hh200.Scanner (AgreementEdit (..), analyzeSource, withAgreement)
import           Hh200.Types (Agreement (..), Load (..), Part (..), Phrase (..), Question (..), Script (..))

-- | Every document under the script root, with its latest run.
listQuestions :: Connection -> IO Value
listQuestions conn = do
    root <- scriptRoot
    (paths, complete) <- findDocuments root
    entries <- mapM (entry root) paths
    pure $ object [ "root" .= root, "complete" .= complete, "questions" .= entries ]
  where
    entry root path = do
        source <- readSource path
        (count, runs) <- runsOfScript conn (Text.pack path) 1
        latest <- mapM (answer source) (take 1 runs)
        reading <- either (pure . unreadable path) (readingOf (Text.pack path)) source
        pure $ object (reading ++ [ "path" .= makeRelative root path, "runCount" .= count, "runs" .= latest ])
    answer source run = object <$> runAnswer conn (either (const Nothing) Just source) run

-- | One document, its source and its last 20 runs. 'Left' if there is no such
-- document under the script root.
getQuestion :: Connection -> FilePath -> IO (Either Text Value)
getQuestion conn raw = do
    root <- scriptRoot
    resolved <- resolveScriptPath raw
    case resolved of
        Left e -> pure (Left e)
        Right path -> do
            exists <- doesFileExist path
            if not (exists && isDocument path) then pure (Left ("no such document: " <> Text.pack raw)) else do
                source <- readSource path
                (count, runs) <- runsOfScript conn (Text.pack path) 20
                answers <- mapM (fmap object . runAnswer conn (either (const Nothing) Just source)) runs
                reading <- either (pure . unreadable path) (readingOf (Text.pack path)) source
                pure $ Right $ object $ reading ++
                    [ "path" .= makeRelative root path
                    , "source" .= either (const "") id source
                    , "runCount" .= count
                    , "runs" .= answers
                    ]

-- | Tick or untick a line of a document.
data AgreeRequest = AgreeRequest
    { agPath   :: FilePath
    , agSeen   :: Text  -- ^ the document as whoever ticked it saw it
    , agLine   :: Text  -- ^ the line's text, as in @lines@
    , agAgreed :: Bool
    , agWithin :: Maybe Text  -- ^ what @within@ becomes, if not the value it has
    }

instance FromJSON AgreeRequest where
    parseJSON = withObject "AgreeRequest" $ \o ->
        AgreeRequest <$> o .: "path" <*> o .: "source" <*> o .: "line" <*> o .: "agreed" <*> o .:? "within"

data AgreeError
    = NoDocument Text
    | Outdated Text  -- ^ the document isn't what they saw
    | CannotAgree Text

-- | Write an @agreed@ line with the current time below the line, or delete the
-- one it has. A document that has changed since it was read is left alone, so
-- nobody agrees to a value they didn't see, and no edit is lost.
agree :: AgreeRequest -> IO (Either AgreeError ())
agree req = do
    resolved <- resolveScriptPath (agPath req)
    case resolved of
        Left e -> pure (Left (NoDocument e))
        Right path -> do
            exists <- doesFileExist path
            if not (exists && isDocument path) then pure (Left (NoDocument ("no such document: " <> Text.pack (agPath req)))) else do
                now <- Text.pack . formatTime defaultTimeLocale "%Y-%m-%d %H:%M %Ez" <$> getZonedTime
                edited <- withAgreement (Text.pack path) (agLine req) (edit now) (agSeen req)
                case edited of
                    Left e -> pure (Left (CannotAgree e))
                    Right new -> either (\(e :: IOException) -> Left (CannotAgree (Text.pack (show e)))) id <$> try (save path new)
  where
    edit now
        | not (agAgreed req) = NotAgreed
        | otherwise = maybe (Agreed now) (`AgreedInstead` now) (agWithin req)
    save path new = do
        current <- BS.readFile path
        if current /= TE.encodeUtf8 (agSeen req)
            then pure (Left (Outdated "the document has changed since this page showed it, so nothing was written: look at it again"))
            else Right <$> replaceFile path (TE.encodeUtf8 new)

-- | Replace a file's content in one step, so that no reader sees half of it.
replaceFile :: FilePath -> BS.ByteString -> IO ()
replaceFile path content = bracketOnError (openBinaryTempFile (takeDirectory path) ".hh200-agree") discard $ \(temp, h) -> do
    BS.hPut h content
    hClose h
    copyPermissions path temp
    renameFile temp path
  where discard (temp, h) = hClose h >> removeFile temp

-- | What a run says about its question, as the document was when it ran, and
-- whether that is still the document's text.
runAnswer :: Connection -> Maybe Text -> RunRow -> IO [Pair]
runAnswer conn current run = do
    script <- getRunScript conn (runId run)
    verdict <- getRunVerdict conn (runId run)
    requests <- countRequests conn (runId run)
    question <- case script of
        Just source | isDocument (Text.unpack (runScriptPath run)) -> object <$> readingOf (runScriptPath run) source
        _ -> pure Null
    pure
        [ "run" .= run
        , "verdict" .= (verdict >>= decodeStrict . TE.encodeUtf8 :: Maybe Value)
        , "question" .= question
        , "requestCount" .= requests
        , "sameScript" .= (script == current)
        ]

-- | A document's question and the lines of its script.
readingOf :: Text -> Text -> IO [Pair]
readingOf path source = do
    compiled <- analyzeSource path source
    let title = either (const Nothing) docTitle (readDocument source)
    pure $ ("title" .= fromMaybe (Text.pack (takeFileName (Text.unpack path))) title) : case compiled of
        Left e -> without (Just e)
        Right script ->
            [ "error" .= Null
            , "asked" .= [ map part (quParts q) | q <- scriptAsked script ]
            , "users" .= (loadUsers <$> scriptLoad script)
            , "withinMs" .= ((`div` 1000) . loadWithin <$> scriptLoad script)
            , "lines" .= maybe [] (map line . readings (scriptAsked script)) (scriptLoad script)
            ]
  where
    part p = case p of
        Words t -> object [ "text" .= t ]
        Linked phrase -> object [ "text" .= phText phrase, "about" .= phAbout phrase ]
    line r = object
        [ "name" .= settingName (rdSetting r)
        , "text" .= rdText r
        , "linked" .= rdLinked r
        , "difference" .= case rdDifference r of { Same -> "same" :: Text; Easier -> "easier"; Added -> "added" }
        , "agreement" .= case rdAgreement r of
            Nothing -> Null
            Just (a, covers) -> object [ "value" .= agValue a, "by" .= agBy a, "at" .= agAt a, "covers" .= covers ]
        ]

unreadable :: FilePath -> Text -> [Pair]
unreadable path e = ("title" .= takeFileName path) : without (Just e)

without :: Maybe Text -> [Pair]
without e = [ "error" .= e, "asked" .= noValues, "users" .= Null, "withinMs" .= Null, "lines" .= noValues ]
  where noValues = [] :: [Value]

readSource :: FilePath -> IO (Either Text Text)
readSource path = either (\(e :: SomeException) -> Left (Text.pack (show e))) Right <$> try (TIO.readFile path)

-- | The documents under a directory, and whether all of it was searched. The
-- dashboard may be started from anywhere, a home directory included, so the
-- search leaves out hidden, linked and dependency directories, and stops
-- after 5,000.
findDocuments :: FilePath -> IO ([FilePath], Bool)
findDocuments root = go (5000 :: Int) [root] []
  where
    go _ [] found = pure (sort found, True)
    go 0 _ found = pure (sort found, False)
    go left (dir : dirs) found = do
        listed <- try (listDirectory dir)
        let names = either (\(_ :: IOException) -> []) (map (dir </>) . sort . filter wanted) listed
        inside <- filterM isPlainDirectory names
        documents <- filterM doesFileExist (filter isDocument names)
        go (left - 1) (dirs ++ inside) (documents ++ found)
    wanted name = take 1 name /= "." && name `notElem` ["node_modules", "target", "dist", "dist-newstyle", "vendor"]
    isPlainDirectory path = do
        isDirectory <- doesDirectoryExist path
        if not isDirectory then pure False else either (\(_ :: IOException) -> False) not <$> try (pathIsSymbolicLink path)
