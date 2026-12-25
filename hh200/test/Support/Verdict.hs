{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Running a script against a small fixed server, and the verdict it gets.
module Support.Verdict
  ( Outcome (..)
  , fixtureApp
  , outcomeOf
  , classify
  , expect
  , expectWith
  ) where

import           Control.Exception (SomeException, fromException, try)
import           Data.Aeson (object, (.=))
import qualified Data.Text as Text
import qualified Network.HTTP.Client as HC
import           Network.HTTP.Types.Status (status418)
import           Network.Wai.Handler.Warp (testWithApplication)
import           Test.Tasty
import           Test.Tasty.HUnit
import qualified Web.Scotty as S

import           Hh200.Execution (AssertionFailure, CourierCtx (..), describeHttpException, newReporter, runScriptMWith)
import qualified Hh200.Http as Http
import           Hh200.Inputs (RunInputs (..), ScriptInputError, defaultRunInputs, seedEnv)
import           Hh200.Types (Script)
import           Support.Script (compiledAt)

-- | 'InputErr' means the script was refused before anything was sent.
data Outcome = Ok | AssertFail | HttpErr | InputErr | Other String
    deriving (Show, Eq)

fixtureApp :: S.ScottyM ()
fixtureApp = do
    S.get "/json" $ do
        S.setHeader "X-Probe" "yes"
        S.setHeader "Content-Type" "application/json"
        S.raw "{\"a\":1,\"b\":{\"c\":2},\"s\":\"x\",\"n\":null}"
    S.get "/teapot" $ do
        S.status status418
        S.text "short and stout"
    S.get "/empty" $ S.raw ""
    S.get "/cookies" $ do
        S.addHeader "Set-Cookie" "a=1"
        S.addHeader "Set-Cookie" "b=2"
        S.text "ok"
    S.get "/etag" $ S.setHeader "ETag" "\"abc\"" >> S.text "ok"
    -- Characters beyond Latin-1, which a Char8 round trip truncates.
    S.get "/unicode" $ S.json (object ["u" .= Text.pack "\10003 \26085\26412"])

-- | Run a compiled script; its outcome, and the message if a request failed.
outcomeOf :: RunInputs -> Script -> IO (Outcome, String)
outcomeOf inputs script = do
    mgr <- Http.newManager (riTls inputs)
    reporter <- newReporter
    let ctx = CourierCtx { courierObserve = const (pure ()), courierName = Just "t", courierCapture = Nothing, courierFiles = riFiles inputs
                         , courierManager = mgr, courierReporter = reporter }
    classify (runScriptMWith ctx script (seedEnv inputs))

classify :: IO () -> IO (Outcome, String)
classify run = either verdict (const (Ok, "")) <$> try run
  where
    verdict (e :: SomeException)
        | Just (_ :: ScriptInputError) <- fromException e = (InputErr, "")
        | Just (_ :: AssertionFailure) <- fromException e = (AssertFail, "")
        | Just (he :: HC.HttpException) <- fromException e = (HttpErr, Text.unpack (describeHttpException he))
        | otherwise = (Other (show e), show e)

-- | The verdict on a script, with @PORT@ standing for the server's port.
expect :: Outcome -> String -> String -> TestTree
expect want name = expectWith want name ($ defaultRunInputs)

-- | 'expect', with inputs that last as long as the run.
expectWith :: Outcome -> String -> ((RunInputs -> IO Outcome) -> IO Outcome) -> String -> TestTree
expectWith want name withInputs src = testCase name $ do
    got <- testWithApplication (S.scottyApp fixtureApp) $ \port -> do
        script <- compiledAt port src
        withInputs (\inputs -> fst <$> outcomeOf inputs script)
    assertEqual ("outcome of:\n" ++ src) want got
