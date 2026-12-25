{-# LANGUAGE OverloadedStrings #-}

-- | A @.hhs.md@ document runs the script in its @hhs@ blocks and nothing else,
-- and reports it beside the words it stands for: what was agreed to, what
-- wasn't, and what was added. The run keeps a copy of the document.
module DocumentSpec (spec) where

import           Control.Concurrent (threadDelay)
import           Control.Exception (try)
import           Control.Monad (forM_)
import           Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import           System.Exit (ExitCode (..))
import           System.Timeout (timeout)
import           Test.Tasty
import           Test.Tasty.HUnit

import           Hh200.Agreement (readingReport)
import           Hh200.Cli (Args (..), go, mkArgs)
import           Hh200.Database (RREndTime (..), RunRow (..), closeDb, getRunScript, initDb, listRuns)
import           Hh200.Runner (RunRequest (..), startRun)
import           Hh200.Scanner (parseNamed, renderDiagnostic)
import           Hh200.Types (CallItem (..), RequestSpec (..), Script (..))
import           Support.Env (withEnvVar, withSocketPath, withTempFile, withTestDb)
import           Support.Script (refusedPort)

spec :: TestTree
spec = testGroup "Documents"
    [ testCase "the hhs blocks are one script; prose and other code are left out" $ do
        script <- parsed
            [ "# Title: with a colon", "", "```hhs", "POST http://x/a", "```", "", "```json", "{ \"not\": \"this\" }", "```"
            , "~~~~", "```hhs", "GET http://x/not-this", "```", "~~~~"
            , "````hhs", "```", "text body", "```", "HTTP 201", "", "GET http://x/b", "````", "", "bye" ]
        map (rqBody . ciRequestSpec) (callItems script) @?= ["text body\n", ""]

    , testCase "the report sets each phrase beside its lines" $
        reported (asking (agreed "10s by Dana at 2026-12-25 08:36:14 +07:00") "p95 <= 1s") >>= (@?=
            [ "asked: \"It has to work for 1,200 users at the same time.\" (Dana)"
            , "  work              failed == 0"
            , "  1,200 users       users: 1200"
            , "  at the same time  within: 10s, agreed by Dana at 2026-12-25 08:36:14 +07:00"
            , "added by us"
            , "  p95 <= 1s, not agreed" ])

    , testCase "an agreement doesn't cover a value it doesn't name" $ do
        got <- reported (asking (agreed "5s by Dana at 2026-12-25") "p95 <= 1s\nagreed: 1000ms at 2026-12-25 09:00")
        got !! 3 @?= "  at the same time  within: 10s, not agreed: Dana agreed to 5s at 2026-12-25"
        last got @?= "  p95 <= 1s, agreed at 2026-12-25 09:00"

    , testCase "a line that has the numbers of its phrase needs no agreement" $ do
        let phrase words' = reported (T.unlines
                [ "> [" <> words' <> "](#p95,within,users)", "", "```hhs", "[Load]", "users: 95", "within: 1m", "[Specs]", "p95 <= 1s", "GET http://x/", "```" ])
        got <- phrase "95% in 1 second, over 1 minute"
        drop 1 got @?=
            [ "  95% in 1 second, over 1 minute  p95 <= 1s"
            , "                                  within: 60s"
            , "                                  users: 95"
            , "added by us", "  failed == 0" ]
        other <- phrase "95% in 1 minute"
        other !! 1 @?= "  95% in 1 minute  p95 <= 1s, not agreed"

    , testCase "agreements are read in a plain script too, and only then reported" $ do
        plain <- compiledAs "a.hhs" "[Load]\nusers: 2\nagreed: 2 at 2026-12-25\nGET http://x/\n"
        report plain @?= ["agreements", "  users: 2, agreed at 2026-12-25", "  within: 0s", "  failed == 0"]
        silent <- compiledAs "a.hhs" "[Load]\nusers: 2\nGET http://x/\n"
        report silent @?= []

    , testGroup "a mistake is shown at its place in the document" (map mistake
        [ ("no script", ["# Title", "```sh", "ls", "```"], "1:1", "this document has no script")
        , ("in the script", ["Hi", "", "```hhs", "GET http://x/", "HTTP 2000", "```"], "5:6", "not a status code")
        , ("never closed", ["", "```hhs", "GET http://x/"], "2:1", "this code block is never closed")
        , ("a ``` body in a ``` block", ["```hhs", "POST http://x/", "```", "body", "```", "```"], "4:1", "this comes right after a ```hhs block")
        , ("a block in a list", ["- one", "    ```hhs", "    GET http://x/", "    ```"], "2:1", "a ```hhs block starts at the left margin")
        , ("a block in a quote", ["> ```hhs", "> GET http://x/", "> ```"], "1:1", "a ```hhs block starts at the left margin")
        , ("an unknown line", load ["> for [all](#user)"], "1:13", "the script has no line called \"user\"")
        , ("a spec that isn't there", load ["> [fast](#users,p99)"], "1:10", "the script has no line called \"p99\"")
        , ("no [Load]", ["> [all](#users)", "", "```hhs", "GET http://x/", "```"], "1:9", "the script has no line called \"users\"")
        ])
    , testGroup "a bad agreement is refused" (map (\(name, ls, at, msg) -> mistake (name, "```hhs" : ls ++ ["GET http://x/", "```"], at, msg))
        [ ("without a time", ["[Load]", "users: 2", "agreed: 2 by Dana"], "4:9", "not an agreement")
        , ("with an impossible day", ["[Load]", "users: 2", "agreed: 2 at 2026-02-30"], "4:9", "not an agreement")
        , ("with another kind of value", ["[Load]", "users: 2", "agreed: 10s at 2026-12-25"], "4:9", "\"10s\" can't be a value of the line above")
        , ("twice", ["[Load]", "users: 2", "agreed: 2 at 2026-12-25", "agreed: 2 at 2026-12-25"], "5:1", "this isn't below a line")
        , ("above everything", ["[Load]", "agreed: 2 at 2026-12-25", "users: 2"], "3:1", "this isn't below a line")
        ])

    , testCase "the run keeps the document as it was, from the command line and the dashboard" $
        withTestDb False $ withSocketPath $ \_ -> do
            port <- refusedPort
            let doc = "Prose \8212 kept.\n\n```hhs\nGET http://127.0.0.1:" <> T.pack (show port) <> "/\n```\n"
            withTempFile "ask.hhs.md" (T.unpack doc) $ \path -> withEnvVar "HH200_SCRIPT_ROOT" "/" $ do
                r <- try (go mkArgs { source = Just path })
                r @?= Left (ExitFailure 1)
                started <- startRun RunRequest { reqName = "", reqScript = T.pack path, reqNvu = 1, reqDuration = 0, reqRampUp = 0 }
                either (assertFailure . show) (@?= 2) started
                TIO.writeFile path "changed"
                conn <- initDb
                kept <- mapM (getRunScript conn) [1, 2]
                ended <- timeout 5000000 (untilEnded conn)
                closeDb conn
                kept @?= [Just doc, Just doc]
                ended @?= Just ()
    ]
  where
    untilEnded conn = do
        runs <- listRuns conn
        if any ((== ETStillRunning) . runEndedAt) runs then threadDelay 10000 >> untilEnded conn else pure ()
    agreed value = "\nagreed: " <> value
    load quoted = quoted ++ ["", "```hhs", "[Load]", "users: 2", "GET http://x/", "```"]

-- | The payday question, its quote over two lines.
asking :: Text -> Text -> Text
asking afterWithin specs = T.unlines
    [ "> \"It has to [work](#failed) for", "> [1,200 users](#users) [at the same time](#within).\" (Dana)"
    , "", "> Another quote, with [a link](http://x/).", ""
    , "```hhs", "[Load]", "users: 1200", "within: 10s" <> afterWithin, "[Specs]", specs, "```", ""
    , "```hhs", "GET http://x/", "```" ]

mistake :: (String, [Text], Text, Text) -> TestTree
mistake (name, ls, at, message) = testCase name $ do
    let src = T.unlines ls
    r <- parseNamed "ask.hhs.md" src
    case r of
        Right _ -> assertFailure "it compiled"
        Left ds -> forM_ ds $ \d -> do
            let out = renderDiagnostic "ask.hhs.md" src d
            assertBool (T.unpack out) (("ask.hhs.md:" <> at <> ": error: " <> message) `T.isPrefixOf` out)

parsed :: [Text] -> IO Script
parsed = compiledAs "ask.hhs.md" . T.unlines

compiledAs :: Text -> Text -> IO Script
compiledAs name src = parseNamed name src >>= either (assertFailure . T.unpack . T.unlines . map (renderDiagnostic name src)) pure

reported :: Text -> IO [Text]
reported src = report <$> compiledAs "ask.hhs.md" src

report :: Script -> [Text]
report script = maybe [] (T.lines . readingReport (scriptAsked script)) (scriptLoad script)
