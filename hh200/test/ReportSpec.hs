{-# LANGUAGE OverloadedStrings #-}

-- | What a report shows of a response or a header: enough of the body to
-- recognize it, how to accept a status, and never a credential.
module ReportSpec (spec) where

import qualified Data.ByteString.Char8 as BS
import qualified Data.ByteString.Lazy.Char8 as L8
import qualified Data.CaseInsensitive as CI
import qualified Data.Text as Text
import           Network.HTTP.Types.Status (status200, status201, status404)
import           Test.Tasty
import           Test.Tasty.HUnit

import           Hh200.Execution (redactHeader)
import           Hh200.Report (bodyExcerpt, statusProblem)

spec :: TestTree
spec = testGroup "Reports"
  [ testCase "long bodies are cut, binary isn't shown, control characters are dropped" $ do
      bodyExcerpt "" @?= []
      bodyExcerpt "a\n\ESC[31mb\n" @?= ["a", "[31mb"]
      bodyExcerpt "\0\1\2" @?= ["(3 bytes of binary data)"]
      map Text.length (bodyExcerpt (L8.replicate 5000 'a')) @?= [1000, 3]
      length (bodyExcerpt (L8.intercalate "\n" (replicate 50 "x"))) @?= 21
  , testCase "a success the script didn't list says how to accept it" $ do
      statusProblem status201 [] @?= "got 201 Created, expected 200 (write HTTP 201 below the request to accept it)"
      statusProblem status201 [status200, status404] @?= "got 201 Created, expected 200 or 404"
  , testCase "credential headers are redacted, others kept" $ do
      let shown n = snd (redactHeader (CI.mk n, "secret"))
      mapM_ (\n -> assertEqual (BS.unpack n) "[REDACTED]" (shown n))
          ["Authorization", "authorization", "Proxy-Authorization", "Cookie", "Set-Cookie", "X-Api-Key", "X-Auth-Token"]
      mapM_ (\n -> assertEqual (BS.unpack n) "secret" (shown n))
          ["Content-Type", "Accept", "X-Request-Id"]
  ]
