{-# LANGUAGE OverloadedStrings #-}

-- | Whether a script passes: only when every response is what the script says
-- it should be, in status, headers, JSON body and @[Asserts]@.
module VerdictSpec (spec) where

import           Test.Tasty

import           Support.Verdict (Outcome (..), expect)

spec :: TestTree
spec = testGroup "Verdicts"
  [ testGroup "status"
      [ expect Ok "matching status passes"
          "GET http://127.0.0.1:PORT/json\nHTTP 200\n"
      , expect Ok "default expectation is 200"
          "GET http://127.0.0.1:PORT/json\n"
      , expect AssertFail "mismatched status fails"
          "GET http://127.0.0.1:PORT/json\nHTTP 404\n"
      , expect Ok "non-200 status can be expected"
          "GET http://127.0.0.1:PORT/teapot\nHTTP 418\n"
      , expect AssertFail "unexpected non-200 fails"
          "GET http://127.0.0.1:PORT/teapot\nHTTP 200\n"
      , expect HttpErr "connection refused is an HTTP error, not an assertion failure"
          "GET http://127.0.0.1:1/json\nHTTP 200\n"
      ]
  , testGroup "json body (subset semantics)"
      [ expect Ok "expected body that is a strict subset passes"
          "GET http://127.0.0.1:PORT/json\nHTTP 200\n{\"a\": 1}\n"
      , expect Ok "identical body passes"
          "GET http://127.0.0.1:PORT/json\nHTTP 200\n{\"a\":1,\"b\":{\"c\":2},\"s\":\"x\",\"n\":null}\n"
      , expect Ok "identical body with reordered keys and whitespace passes"
          "GET http://127.0.0.1:PORT/json\nHTTP 200\n{ \"s\": \"x\", \"n\": null, \"b\": { \"c\": 2 }, \"a\": 1 }\n"
      , expect Ok "an empty object matches any object"
          "GET http://127.0.0.1:PORT/json\nHTTP 200\n{}\n"
      , expect Ok "nested subset passes"
          "GET http://127.0.0.1:PORT/json\nHTTP 200\n{\"b\": {\"c\": 2}}\n"
      , expect AssertFail "different value fails"
          "GET http://127.0.0.1:PORT/json\nHTTP 200\n{\"a\": 2}\n"
      , expect AssertFail "different nested value fails"
          "GET http://127.0.0.1:PORT/json\nHTTP 200\n{\"b\": {\"c\": 3}}\n"
      , expect AssertFail "key absent from response fails"
          "GET http://127.0.0.1:PORT/json\nHTTP 200\n{\"a\": 1, \"z\": 0}\n"
      , expect Ok "null matches null"
          "GET http://127.0.0.1:PORT/json\nHTTP 200\n{\"n\": null}\n"
      , expect AssertFail "null doesn't match a value"
          "GET http://127.0.0.1:PORT/json\nHTTP 200\n{\"a\": null}\n"
      , expect AssertFail "null doesn't match a missing key"
          "GET http://127.0.0.1:PORT/json\nHTTP 200\n{\"z\": null}\n"
      , expect AssertFail "json expectation against a non-json body fails"
          "GET http://127.0.0.1:PORT/teapot\nHTTP 418\n{\"a\": 1}\n"
      , expect Ok "no body expectation skips the body check"
          "GET http://127.0.0.1:PORT/empty\nHTTP 200\n"
      , expect Ok "expected body beyond Latin-1 matches the UTF-8 response"
          "GET http://127.0.0.1:PORT/unicode\nHTTP 200\n{\"u\": \"\10003 \26085\26412\"}\n"
      , expect AssertFail "expected body beyond Latin-1 that differs fails"
          "GET http://127.0.0.1:PORT/unicode\nHTTP 200\n{\"u\": \"\10007 \26085\26412\"}\n"
      ]
  , testGroup "headers"
      [ expect Ok "present response header passes"
          "GET http://127.0.0.1:PORT/json\nHTTP 200\nX-Probe: \"yes\"\n"
      , expect AssertFail "wrong response header value fails"
          "GET http://127.0.0.1:PORT/json\nHTTP 200\nX-Probe: \"no\"\n"
      , expect Ok "an expected header may match any of the response's repeated headers"
          "GET http://127.0.0.1:PORT/cookies\nHTTP 200\nSet-Cookie: a=1\nSet-Cookie: b=2\n"
      , expect AssertFail "an expected header that no repeated header matches fails"
          "GET http://127.0.0.1:PORT/cookies\nHTTP 200\nSet-Cookie: a=1\nSet-Cookie: b=3\n"
      , expect Ok "an expected header that is itself quoted takes a second pair of quotes"
          "GET http://127.0.0.1:PORT/etag\nHTTP 200\nETag: \"\"abc\"\"\n"
      ]
  , testGroup "[Asserts]"
      [ expect Ok "a captured number equals the same number in a later [Asserts]" $
          captureA ++ "HTTP 200\n[Asserts]\n>jsonpath \"$.a\" == A\n>A == 1\n"
      , expect AssertFail "a captured number doesn't equal its text" $
          captureA ++ "HTTP 200\n[Asserts]\n>A == \"1\"\n"
      , expect Ok "a [Vars] entry that is one template keeps a captured number's type" $
          captureA ++ "[Vars]\nM: {{A}}\nHTTP 200\n[Asserts]\n>jsonpath \"$.a\" == M\n"
      , expect Ok "[Asserts] can use null and the item's own captures"
          "GET http://127.0.0.1:PORT/json\nHTTP 200\n[Captures]\nA: {{jsonpath \"$.a\"}}\n[Asserts]\n>A != null\n"
      , expect AssertFail "an assert whose value isn't true fails"
          "GET http://127.0.0.1:PORT/json\nHTTP 200\n[Asserts]\n>jsonpath \"$.missing\"\n"
      , expect Ok "a debug line passes whatever its value"
          "GET http://127.0.0.1:PORT/json\nHTTP 200\n[Asserts]\n>debug jsonpath \"$.missing\"\n"
      , expect InputErr "a name in [Asserts] that nothing binds is refused before sending"
          "GET http://127.0.0.1:1/json\nHTTP 200\n[Asserts]\n>jsonpath \"$.a\" != MISSPELLED\n"
      ]
  ]
  where
    -- Captures the number 1 as A, then starts a second request.
    captureA = "GET http://127.0.0.1:PORT/json\nHTTP 200\n[Captures]\nA: {{jsonpath \"$.a\"}}\n\n"
        ++ "GET http://127.0.0.1:PORT/json\n"
