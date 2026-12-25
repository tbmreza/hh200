-- | What @hh200 --version@ prints: the package version and the build's commit.
module VersionSpec (spec) where

import Test.Tasty
import Test.Tasty.HUnit

import Data.Char (isHexDigit)
import Data.Version (makeVersion)

import Hh200.Version

spec :: TestTree
spec = testGroup "Version"
  [ testCase "no commit prints the package version alone" $
      renderVersion (makeVersion [0, 1, 0]) Nothing @?= "0.1.0"

  , testCase "a commit is abbreviated to shortHashLength" $
      renderVersion (makeVersion [0, 1, 0]) (Just (BuildCommit fullHash False))
        @?= "0.1.0 (" ++ take shortHashLength fullHash ++ ")"

  , testCase "a dirty build says so" $
      renderVersion (makeVersion [0, 1, 0]) (Just (BuildCommit fullHash True))
        @?= "0.1.0 (" ++ take shortHashLength fullHash ++ ", dirty)"

    -- The suite is built from a git checkout (locally and in CI), so the
    -- commit must have been captured at compile time.
  , testCase "a build from a checkout records the commit" $
      case buildCommit of
          Nothing -> assertFailure "buildCommit is Nothing in a git checkout"
          Just (BuildCommit h _) -> do
              assertEqual "hash length" 40 (length h)
              assertBool ("not hex: " ++ h) (all isHexDigit h)

  , testCase "versionString is the package version and the build commit" $
      versionString @?= renderVersion packageVersion buildCommit
  ]
  where
    fullHash = "caf194b18f3a0123456789abcdef0123456789ab"
