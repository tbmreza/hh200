{-# LANGUAGE OverloadedStrings #-}

-- | The dashboard's questions: every @.hhs.md@ document under the script root,
-- how its test differs from the words, and the answers of its runs, whether
-- they were started from the dashboard or the command line.
module QuestionsSpec (spec) where

import           Data.Aeson (Value (..), decode)
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import           Data.Foldable (toList)
import           Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Network.HTTP.Client as HC
import           Network.HTTP.Types.Status (statusCode)
import           Network.Wai.Handler.Warp (testWithApplication)
import           System.Directory (createDirectoryIfMissing, withCurrentDirectory)
import           System.FilePath (takeDirectory, (</>))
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
