{-# LANGUAGE OverloadedStrings #-}

-- | The dashboard's questions: every @.hhs.md@ document under the script root,
-- how its test differs from the words, who agreed to that, and the answers of its
-- runs, whether they were started from the dashboard or the command line.
module QuestionsSpec (spec) where

import           Data.Aeson (Value (..), decode, encode, object, (.=))
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import           Data.Foldable (toList)
import           Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import           Data.Time (defaultTimeLocale, diffUTCTime, getCurrentTime, parseTimeM, zonedTimeToUTC)
import qualified Network.HTTP.Client as HC
import           Network.HTTP.Types.Status (statusCode)
import           Network.Wai.Handler.Warp (testWithApplication)
import           System.Directory (createDirectoryIfMissing, listDirectory, withCurrentDirectory)
import           System.FilePath (takeDirectory, (</>))
import           System.Posix.Files (fileMode, getFileStatus, setFileMode)
import           Test.Tasty
import           Test.Tasty.HUnit
import qualified Web.Scotty as S

import           Hh200.Cli (Args (..), go, mkArgs)
import           Support.Dashboard (getLbs, postLbs, runReq, withDashboard)
import           Support.Env (withEnvVar, withSocketPath, withTempDir, withTestDb)
import           Support.Runs (eventually)

spec :: TestTree
spec = testGroup "Questions"
    [ testCase "documents are found in folders, but not in hidden or dependency ones" $
        withRoot [ ("b.hhs.md", asking 1), ("load/a.hhs.md", asking 1), ("plain.hhs", "GET http://x/\n"), ("README.md", "# No")
                 , (".git/c.hhs.md", asking 1), ("node_modules/p/d.hhs.md", asking 1), ("bad.hhs.md", "# Broken\n\nNothing here.\n") ] $ \_ get -> do
            (status, list) <- get "/api/questions"
            status @?= 200
            let questions = items (list ! "questions")
            map (! "path") questions @?= ["b.hhs.md", "bad.hhs.md", "load/a.hhs.md"]
            map (! "title") questions @?= ["Payday?", "bad.hhs.md", "Payday?"]
            [ at | String e <- map (! "error") questions, at <- take 1 (T.lines e) ] `ends` "this document has no script"
            list ! "complete" @?= Bool True

    , testCase "a question has its phrases, and each line's difference and agreement" $
        withRoot [("a.hhs.md", asking 1)] $ \_ get -> do
            (_, q) <- get "/api/question?path=a.hhs.md"
            [ (p ! "text", p ! "about") | quote <- items (q ! "asked"), p <- items quote ] @?=
                [ ("It has to ", Null), ("work", Array (pure "failed" <> pure "p95")), (" for ", Null), ("2 users", Array (pure "users"))
                , (" ", Null), ("at the same time", Array (pure "within")), (".", Null) ]
            [ (l ! "text", l ! "difference", l ! "agreement" ! "covers") | l <- items (q ! "lines") ] @?=
                [ ("users: 2", "same", Null), ("within: 100ms", "easier", Bool True)
                , ("failed == 0", "same", Null), ("p95 <= 5s", "added", Bool False) ]
            (q ! "source", q ! "runCount") @?= (String (asking 1), Number 0)

    , testCase "only documents under the script root can be read" $
        withRoot [("in/a.hhs.md", asking 1), ("out.hhs.md", asking 1), ("in/b.hhs", "GET http://x/\n")] $ \root get ->
            withEnvVar "HH200_SCRIPT_ROOT" (root </> "in") $ do
                statuses <- mapM (fmap fst . get . ("/api/question?path=" ++)) ["a.hhs.md", "../out.hhs.md", root </> "out.hhs.md", "b.hhs", "gone.hhs.md"]
                statuses @?= [200, 404, 404, 404, 404]

    , testCase "runs from the dashboard and the command line answer it, about the text they ran" $
        testWithApplication (S.scottyApp (S.get "/" (S.text "ok"))) $ \target ->
            withRoot [("a.hhs.md", asking target)] $ \root get -> do
                planned <- post root "/api/run/plan" "a.hhs.md" 1
                (planned ! "scriptValid", planned ! "inFlightCeiling", planned ! "wallClock") @?= (Bool True, Number 2, "everyone starts within 100ms")
                started <- post root "/api/run" "a.hhs.md" 1
                started ! "id" @?= Number 1
                ended <- eventually 5 $ do
                    (_, q) <- get "/api/question?path=a.hhs.md"
                    pure ([ r ! "run" ! "status" | r <- items (q ! "runs") ] == ["completed"])
                assertBool "the run ends" ended
                withCurrentDirectory root $ go mkArgs { source = Just "./a.hhs.md" }
                TIO.writeFile (root </> "a.hhs.md") (T.replace "within: 100ms" "within: 200ms" (asking target))
                (_, q) <- get "/api/question?path=a.hhs.md"
                q ! "runCount" @?= Number 2
                let runs = items (q ! "runs")
                map (! "sameScript") runs @?= [Bool False, Bool False]
                map ((! "outcome") . (! "verdict")) runs @?= ["passed", "passed"]
                [ l ! "text" | r <- runs, l <- items (r ! "question" ! "lines"), l ! "name" == "within" ] @?= ["within: 100ms", "within: 100ms"]
                map ((! "name") . (! "run")) runs @?= ["a.hhs.md", "my run"]
                (_, run) <- get "/api/runs/1"
                (run ! "verdict" ! "outcome", run ! "requestCount", length (items (run ! "requests"))) @?= ("passed", Number 2, 2)

    , testCase "ticking writes the value and the time below the line, unticking deletes it, and the rest stays as it was" $ do
        let crlf = T.replace "\n" "\r\n" (asking 1 <> "\n```\nwithin: 100ms\n```\n  caf\233, no newline at the end")
        withRoot [("a.hhs.md", crlf)] $ \root _ -> do
            let file = root </> "a.hhs.md"
                tick line agreed = agreeing root "a.hhs.md" line agreed =<< readUtf8 file
            setFileMode file 0o640
            (status, q) <- tick "within: 100ms" False
            (status, [ l ! "agreement" | l <- items (q ! "lines"), l ! "name" == "within" ]) @?= (200, [Null])
            let unticked = T.replace "agreed: 100ms by Dana at 2026-12-25\r\n" "" crlf
            readUtf8 file >>= (@?= unticked)

            (_, again) <- tick "within: 100ms" True
            [at] <- pure [ at | l <- items (again ! "lines"), l ! "name" == "within", String at <- [l ! "agreement" ! "at"] ]
            readUtf8 file >>= (@?= T.replace "within: 100ms\r\n[Specs]" ("within: 100ms\r\nagreed: 100ms at " <> at <> "\r\n[Specs]") unticked)
            written <- zonedTimeToUTC <$> parseTimeM False defaultTimeLocale "%Y-%m-%d %H:%M %Ez" (T.unpack at)
            now <- getCurrentTime
            assertBool (T.unpack at) (abs (diffUTCTime now written) < 120)

            -- Dana agreed to 1s, which isn't the value any more: replaced.
            (_, replaced) <- tick "p95 <= 5s" True
            [ (l ! "agreement" ! "value", l ! "agreement" ! "by", l ! "agreement" ! "covers") | l <- items (replaced ! "lines"), l ! "name" == "p95" ]
                @?= [("5s", Null, Bool True)]
            T.count "agreed:" <$> readUtf8 file >>= (@?= 2)
            permissions <- (`mod` 0o1000) . fileMode <$> getFileStatus file
            permissions @?= 0o640
            listDirectory root >>= (@?= ["a.hhs.md"])

    , testCase "ticking another number for within writes both, wherever the line is" $ do
        let swapped = T.replace "users: 2\nwithin: 100ms\nagreed: 100ms by Dana at 2026-12-25\n" "within:  100ms\nagreed: 100ms by Dana at 2026-12-25\nusers: 2\nagreed: 2 at 2026-12-24\n" (asking 1)
        withRoot [("a.hhs.md", swapped)] $ \root _ -> do
            let try' line value = agreeingTo value root "a.hhs.md" line True =<< readUtf8 (root </> "a.hhs.md")
            (status, q) <- try' "within: 100ms" (Just "60s")
            [at] <- pure [ at | l <- items (q ! "lines"), l ! "name" == "within", String at <- [l ! "agreement" ! "at"] ]
            (status, q ! "withinMs") @?= (200, Number 60000)
            let written = T.replace "within:  100ms\nagreed: 100ms by Dana at 2026-12-25" ("within:  60s\nagreed: 60s at " <> at) swapped
            readUtf8 (root </> "a.hhs.md") >>= (@?= written)
            refused <- mapM (fmap fst . uncurry try')
                [("within: 1m", Just "soon"), ("within: 1m", Just "5s\nusers: 9"), ("users: 2", Just "3s")]
            refused @?= [422, 422, 422]
            readUtf8 (root </> "a.hhs.md") >>= (@?= written)

    , testCase "a tick writes nothing when the document has changed, has no such line, or isn't one" $
        withRoot [("in/a.hhs.md", asking 1), ("out.hhs.md", asking 1), ("in/b.hhs", asking 1)] $ \root _ -> do
            let refusal path line seen = (\(status, e) -> (status, e ! "error" /= Null)) <$> agreeing (root </> "in") path line True seen
            refused <- sequence
                [ refusal "a.hhs.md" "within: 200ms" (T.replace "100ms" "200ms" (asking 1))
                , refusal "a.hhs.md" "within: 200ms" (asking 1)
                , refusal "../out.hhs.md" "within: 100ms" (asking 1)
                , refusal "b.hhs" "within: 100ms" (asking 1) ]
            refused @?= [(409, True), (422, True), (404, True), (404, True)]
            mapM (readUtf8 . (root </>)) ["in/a.hhs.md", "out.hhs.md", "in/b.hhs"] >>= (@?= replicate 3 (asking 1))

    , testCase "another load than the document's is refused" $
        withRoot [("a.hhs.md", asking 1)] $ \root get -> do
            planned <- post root "/api/run/plan" "a.hhs.md" 5
            planned ! "scriptValid" @?= Bool False
            started <- post root "/api/run" "a.hhs.md" 5
            [started ! "error"] `starts` "[Load] says how the script runs"
            (_, q) <- get "/api/question?path=a.hhs.md"
            q ! "runCount" @?= Number 0
    ]
  where
    ends got suffix = assertBool (show got) (not (null got) && all (suffix `T.isSuffixOf`) got)
    starts got prefix = assertBool (show got) (and [ prefix `T.isPrefixOf` t | String t <- got ] && not (null got))

-- | A document that sends to this port.
asking :: Int -> Text
asking port = T.unlines
    [ "# Payday?", "", "> It has to [work](#failed,p95) for [2 users](#users) [at the same time](#within).", ""
    , "```hhs", "[Load]", "users: 2", "within: 100ms", "agreed: 100ms by Dana at 2026-12-25"
    , "[Specs]", "p95 <= 5s", "agreed: 1s by Dana at 2026-12-25", "GET http://127.0.0.1:" <> T.pack (show port) <> "/", "```" ]

-- | Files under a script root, and what a GET to its dashboard returns.
withRoot :: [(FilePath, Text)] -> (FilePath -> (String -> IO (Int, Value)) -> IO a) -> IO a
withRoot files act = withTestDb False $ withSocketPath $ \_ -> withTempDir $ \root -> do
    mapM_ (\(name, content) -> createDirectoryIfMissing True (takeDirectory (root </> name)) >> TIO.writeFile (root </> name) content) files
    withEnvVar "HH200_SCRIPT_ROOT" root $ withDashboard False $ \mgr port ->
        act root (\path -> (\r -> (statusCode (HC.responseStatus r), json (HC.responseBody r))) <$> getLbs mgr port path)

-- | Tick or untick a line, having seen this text.
agreeing :: FilePath -> FilePath -> Text -> Bool -> Text -> IO (Int, Value)
agreeing = agreeingTo Nothing

-- | With another value for @within@.
agreeingTo :: Maybe Text -> FilePath -> FilePath -> Text -> Bool -> Text -> IO (Int, Value)
agreeingTo value root path line agreed seen = withEnvVar "HH200_SCRIPT_ROOT" root $ withDashboard False $ \mgr port -> do
    r <- postLbs mgr port "/api/question/agree" (encode (object ["path" .= path, "source" .= seen, "line" .= line, "agreed" .= agreed, "within" .= value]))
    pure (statusCode (HC.responseStatus r), json (HC.responseBody r))

-- | The file's exact text: 'TIO.readFile' depends on the locale.
readUtf8 :: FilePath -> IO Text
readUtf8 = fmap TE.decodeUtf8 . BS.readFile

post :: FilePath -> String -> FilePath -> Int -> IO Value
post root path script users = withEnvVar "HH200_SCRIPT_ROOT" root $ withDashboard False $ \mgr port ->
    json . HC.responseBody <$> postLbs mgr port path (runReq script users 0)

json :: BL.ByteString -> Value
json = maybe Null id . decode

-- | A field; 'Null' without one.
(!) :: Value -> Text -> Value
Object o ! name = maybe Null id (KM.lookup (K.fromText name) o)
_ ! _ = Null

items :: Value -> [Value]
items v = case v of
    Array xs -> toList xs
    _ -> []
