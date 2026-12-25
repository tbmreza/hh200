{-# LANGUAGE OverloadedStrings #-}

-- | How the program ends: its exit status and the files it leaves, per command.
module CliSpec (spec) where

import           Control.Exception (try)
import           System.Directory (doesFileExist)
import           System.Exit (ExitCode (..))
import           System.FilePath ((</>))
import           Test.Tasty
import           Test.Tasty.HUnit

import           Hh200.Cli (AnalyzeOptions (..), Args (..), MainThread (..), OutputFormat (..), go, mkArgs)
import           Support.Env (withEnvVar, withTempDir)

spec :: TestTree
spec = testGroup "CLI"
  [ testCase "generate with no run to report writes an empty file and exits 1" $
        withTempDir $ \dir -> do
            let out = dir </> "report.json"
            r <- withEnvVar "HH200_SQLITE" (dir </> "hh200.sqlite") $
                try (go mkArgs { mode = Generate { generateOut = Just out } })
            assertEqual "exit status" (Left (ExitFailure 1)) r
            assertBool "output file created" =<< doesFileExist out

  , testCase "analyze with a source says it isn't implemented and exits 1" $ do
        r <- try (go mkArgs { mode = Analyze (AnalyzeOptions (Just "flow.hhs") FmtText Nothing) })
        assertEqual "exit status" (Left (ExitFailure 1)) r
  ]
