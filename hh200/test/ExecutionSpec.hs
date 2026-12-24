{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module ExecutionSpec (spec) where

import           Test.Tasty
import           Test.Tasty.HUnit
import qualified Network.HTTP.Client as HC
import qualified Network.HTTP.Client.Internal as HI
import qualified Network.HTTP.Client.MultipartFormData as HCMP
import qualified Data.ByteString.Char8 as BS
import qualified Data.Text as Text
import qualified Data.CaseInsensitive as CI
import qualified Data.HashMap.Strict as HM
import           Data.List (isInfixOf)
import           Control.Exception (toException)
import qualified Network.TLS as TLS

import qualified Data.ByteString.Lazy.Char8 as L8
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified BEL
import           Hh200.Execution
import           Hh200.Inputs (externalVars, parseVarArg)
import           Hh200.Types (LexedUrl (..), newEnv)
import qualified Data.Text.Encoding as TE
import           Hh200.Report (bodyExcerpt, statusProblem)
import           Network.HTTP.Types.Status (status201, status404)
import           Hh200.Template (Syntax (..), toSource, valueParts)
import           Hh200.Types (parseDuration, RhsDict (..), RequestSquare(..), RequestSquares(..), rqSquaresNothing, RequestSpec(..), CallItem(..), mkCallItem)


spec :: TestTree
spec = testGroup "Execution"
  [ testRenderHeadersMap
  , testRenderHeadersMapStitch
  , testRenderHeadersMapMultiPart
  , testObjectSubset
  , testObjectSubsetEmpty
  , testObjectSubsetExtraKey
  , testObjectSubsetDifferentValue
  , testObjectSubsetNested
  , testJsonSubsetEqual
  , testJsonSubsetASubsetOfB
  , testJsonSubsetBSubsetOfA
  , testJsonSubsetIncomparable
  , testJsonSubsetInvalidA
  , testJsonSubsetInvalidBoth
  , testRenderRequestQueryEmpty
  , testRenderRequestQuerySingle
  , testRenderRequestQueryMultiple
  , testRenderRequestQueryEncoded
  , testRenderRequestFormEmpty
  , testRenderRequestFormSingle
  , testRenderRequestFormMultiple
  , testRenderRequestFormEncoded
  , testRenderRequestCookiesEmpty
  , testRenderRequestCookiesSingle
  , testRenderRequestCookiesMultiple
  , testRenderRequestCookiesUtf8Name
  , testBuildRequestNumericHeader
  , testBodyPartToPartText
  , testBuildRequestCookiesWired
  , testApplyBodyJson
  , testApplyBodyFormUrl
  , testApplyBodyRaw
  , testApplyBodyMultipartEmpty
  , testRepeatedNames
  , testQueryJoinsUrl
  , testJsonSubsetNull
  , phase0Tests
  , phase1Tests
  ]

-- ---------------------------------------------------------------------------
-- Phase 0: body rendering, Content-Type, redaction.
-- ---------------------------------------------------------------------------

-- | A string that breaks naive interpolation: quotes, a backslash, a Latin-1
-- and a non-Latin-1 character.
tricky :: Text.Text
tricky = "a \"q\" \\ caf\233 \10003"

bodyEnv :: BEL.Env
bodyEnv = newEnv
  { BEL.bindings = HM.fromList
      [ ("S", Aeson.String tricky)
      , ("N", Aeson.Number 3)
      , ("O", Aeson.object ["k" Aeson..= ("v" :: Text.Text)])
      ]
  }

renderedField :: Text.Text -> Text.Text -> IO (Maybe Aeson.Value)
renderedField body key = do
    out <- renderJsonBody bodyEnv body
    pure $ case Aeson.decodeStrict (TE.encodeUtf8 out) of
        Just (Aeson.Object o) -> KeyMap.lookup (Key.fromText key) o
        _ -> Nothing

phase0Tests :: TestTree
phase0Tests = testGroup "phase 0"
  [ testCase "renderJsonBody: string inside a JSON string is escaped" $ do
      got <- renderedField "{\"s\": \"{{S}}\"}" "s"
      assertEqual "s" (Just (Aeson.String tricky)) got
  , testCase "renderJsonBody: value outside a string is spliced as JSON" $ do
      n <- renderedField "{\"n\": {{N}}}" "n"
      assertEqual "n" (Just (Aeson.Number 3)) n
      o <- renderedField "{\"o\": {{O}}}" "o"
      assertEqual "o" (Just (Aeson.object ["k" Aeson..= ("v" :: Text.Text)])) o
      s <- renderedField "{\"s\": {{S}}}" "s"
      assertEqual "string outside quotes gets quoted" (Just (Aeson.String tricky)) s
  , testCase "renderJsonBody: non-string value inside a string is its JSON text" $ do
      got <- renderedField "{\"l\": \"x{{N}}y\"}" "l"
      assertEqual "l" (Just (Aeson.String "x3y")) got
  , testCase "renderJsonBody: escaped quotes before {{ keep string state" $ do
      got <- renderedField "{\"e\": \"say \\\"hi\\\" {{S}}\"}" "e"
      assertEqual "e" (Just (Aeson.String ("say \"hi\" " <> tricky))) got
  , testCase "renderJsonBody: a body without {{ is unchanged" $ do
      let body = "{\n  \"a\" :  1 ,\"b\": \"{ not mustache }\"\n}"
      out <- renderJsonBody bodyEnv body
      assertEqual "unchanged" body out
  , testCase "renderBody: a body that is one template is a string value's text, between the same blanks" $ do
      out <- renderBody bodyEnv "  {{ S }}\n"
      assertEqual "raw" ("  " <> tricky <> "\n") out
  , testCase "renderBody: a body that is one template is any other value's JSON" $ do
      o <- renderBody bodyEnv "{{O}}"
      assertEqual "o" (Just (Aeson.object ["k" Aeson..= ("v" :: Text.Text)])) (Aeson.decodeStrict (TE.encodeUtf8 o))
      n <- renderBody bodyEnv "{{N}}"
      assertEqual "n" "3" n
  , testCase "renderKeepingType: one template keeps the value's type" $ do
      n <- renderKeepingType bodyEnv (BEL.partitions "{{N}}")
      assertEqual "number" (Aeson.Number 3) n
      o <- renderKeepingType bodyEnv (BEL.partitions "{{O}}")
      assertEqual "object" (Aeson.object ["k" Aeson..= ("v" :: Text.Text)]) o
      s <- renderKeepingType bodyEnv (BEL.partitions "{{S}}")
      assertEqual "string" (Aeson.String tricky) s
      spaced <- renderKeepingType bodyEnv [BEL.R " ", BEL.L " N ", BEL.R " "]
      assertEqual "surrounding whitespace aside" (Aeson.Number 3) spaced
  , testCase "renderKeepingType: text around a template renders a string" $ do
      v <- renderKeepingType bodyEnv (BEL.partitions "id-{{N}}")
      assertEqual "string" (Aeson.String "id-3") v
      two <- renderKeepingType bodyEnv (BEL.partitions "{{N}}{{N}}")
      assertEqual "two templates" (Aeson.String "33") two
  , testCase "renderBody: two templates aren't one" $ do
      out <- renderBody bodyEnv "{{N}}-{{N}}"
      assertEqual "text" "3-3" out
  , testCase "renderBody: a JSON body is rendered as renderJsonBody does" $ do
      let body = "{\"o\": {{O}}, \"s\": \"{{S}}\"}"
      a <- renderBody bodyEnv body
      b <- renderJsonBody bodyEnv body
      assertEqual "same" b a
  , testCase "renderJsonBody: an unterminated {{ is left as is" $ do
      let body = "{\"a\": \"{{S\"}"
      out <- renderJsonBody bodyEnv body
      assertEqual "unchanged" body out
  , testCase "\\{{ is a literal {{ in JSON and text bodies, next to real templates" $ do
      let env = bodyEnv { BEL.bindings = HM.fromList [("X", Aeson.String "v")] }
          check body expected = renderBody env body >>= assertEqual (Text.unpack body) expected
      check "{\"t\": \"Hi \\{{name}}, {{X}}\"}" "{\"t\": \"Hi {{name}}, v\"}"
      check "Hi \\{{name}}, {{X}}" "Hi {{name}}, v"
      check "\\{{X}}" "{{X}}"
      -- A backslash before a template: halved in text, JSON's own in JSON.
      check "C:\\\\{{X}}" "C:\\v"
      check "{\"p\": \"C:\\\\{{X}}\"}" "{\"p\": \"C:\\\\v\"}"
      check "a\\b {{X}} \\" "a\\b v \\"
      check "\\{{unclosed" "{{unclosed"
  , testCase "\\{{ works in a header, and the name in it needn't be bound" $ do
      let ci = withBody "\\{{NOPE}}" (RhsDict [("X-T", valueParts "a \\{{b}} {{S}}")])
      unboundNames bodyEnv ci @?= []
      valueParts "a \\{{b}} {{S}}" @?= [BEL.R "a {{b}} ", BEL.L "S"]
  , testCase "toSource reads back as the same parts" $ do
      let same ps = fmap valueParts (toSource Plain ps) @?= Just ps
      mapM_ same [ [BEL.R "{{a}} \\{{ {{{"], [BEL.R "\\\\", BEL.L "X", BEL.R "}} {{"], [BEL.L "X", BEL.L "Y"] ]
      toSource Plain [BEL.R "{", BEL.L "X"] @?= Nothing
      toSource Json [BEL.R "{\"a\": \"\\", BEL.L "X", BEL.R "\"}"] @?= Nothing
  , testCase "parseDuration" $ do
      map parseDuration ["500ms", "60s", "2m", "1440m"] @?= map Just [500000, 60000000, 120000000, 86400000000]
      map parseDuration ["", "60", "s", "0s", "-1s", "1.5s", "1 s", "1441m", "1h"] @?= replicate 9 Nothing
  , testCase "buildRequest: a script Content-Type is not duplicated" $ do
      let hs = RhsDict [("Content-Type", [BEL.R "application/vnd.api+json"])]
          ci = withBody "{\"a\": 1}" hs
      req <- buildRequest Nothing bodyEnv ci
      assertEqual "one Content-Type" [BS.pack "application/vnd.api+json"] (contentTypes req)
  , testCase "buildRequest: a JSON body defaults to application/json" $ do
      req <- buildRequest Nothing bodyEnv (withBody "{\"a\": 1}" (RhsDict []))
      assertEqual "Content-Type" [BS.pack "application/json"] (contentTypes req)
  , testCase "buildRequest: no body, no Content-Type" $ do
      req <- buildRequest Nothing bodyEnv (withBody "" (RhsDict []))
      assertEqual "Content-Type" [] (contentTypes req)
  , testCase "buildRequest: the body is rendered and UTF-8 encoded" $ do
      req <- buildRequest Nothing bodyEnv (withBody "{\"s\": \"{{S}}\"}" (RhsDict []))
      case HC.requestBody req of
          HC.RequestBodyLBS lbs ->
              assertEqual "body" (Just (Aeson.object ["s" Aeson..= tricky]))
                  (Aeson.decode lbs :: Maybe Aeson.Value)
          _ -> assertFailure "expected a lazy ByteString body"
  , testCase "describeHttpException: a refused connection says so" $ do
      req <- HC.parseRequest "http://127.0.0.1:1/"
      let e = HC.HttpExceptionRequest req (HC.ConnectionFailure (toException (userError "Connection refused")))
      assertBool "mentions the connection" ("connection failed" `Text.isInfixOf` describeHttpException e)
      assertBool "keeps the cause" ("Connection refused" `Text.isInfixOf` describeHttpException e)
  , testCase "describeHttpException: TLS certificate failures read as such" $ do
      req <- HC.parseRequest "https://127.0.0.1:1/"
      let tlsFail err = HC.HttpExceptionRequest req (HC.InternalException (toException (TLS.HandshakeFailed err)))
      assertEqual "unknown CA"
          "TLS: handshake failed: certificate has unknown CA"
          (describeHttpException (tlsFail (TLS.Error_Protocol "certificate has unknown CA" TLS.UnknownCa)))
      assertEqual "expired"
          "TLS: handshake failed: certificate has expired"
          (describeHttpException (tlsFail (TLS.Error_Protocol "certificate has expired" TLS.CertificateExpired)))
  , testCase "describeHttpException: a bad URL names it" $
      assertBool "names the URL" ("nope" `Text.isInfixOf` describeHttpException (HC.InvalidUrlException "nope" "Invalid URL"))
  , testCase "bodyExcerpt: long bodies are cut, binary isn't shown, control characters are dropped" $ do
      bodyExcerpt "" @?= []
      bodyExcerpt "a\n\ESC[31mb\n" @?= ["a", "[31mb"]
      bodyExcerpt "\0\1\2" @?= ["(3 bytes of binary data)"]
      map Text.length (bodyExcerpt (L8.replicate 5000 'a')) @?= [1000, 3]
      length (bodyExcerpt (L8.intercalate "\n" (replicate 50 "x"))) @?= 21
  , testCase "statusProblem: a success the script didn't list says how to accept it" $ do
      statusProblem status201 [] @?= "got 201 Created, expected 200 (write HTTP 201 below the request to accept it)"
      statusProblem status201 [status200, status404] @?= "got 201 Created, expected 200 or 404"
  , testCase "redactHeader: credential headers are redacted, others kept" $ do
      let redacted n = snd (redactHeader (CI.mk n, "secret"))
      mapM_ (\n -> assertEqual (BS.unpack n) "[REDACTED]" (redacted n))
          ["Authorization", "authorization", "Proxy-Authorization", "Cookie", "Set-Cookie", "X-Api-Key", "X-Auth-Token"]
      mapM_ (\n -> assertEqual (BS.unpack n) "secret" (redacted n))
          ["Content-Type", "Accept", "X-Request-Id"]
  ]
  where
    withBody b hs = mkCallItem
        { ciRequestSpec = (ciRequestSpec mkCallItem) { rqBody = b, rqHeaders = hs } }
    contentTypes req = [ v | (k, v) <- HC.requestHeaders req, k == CI.mk "Content-Type" ]

testRenderHeadersMap :: TestTree
testRenderHeadersMap = testCase "renderHeadersMap: literal" $ do
    let input = [("Content-Type", [BEL.R "application/json"])]
    r1 <- renderHeadersMap newEnv (RhsDict input)
    r2 <- renderHeadersMap newEnv (RhsDict [])

    case lookup (CI.mk "content-type") r1 of
        Just (Aeson.String v) -> do
            assertEqual "empty result"   0 (length r2)
            assertEqual "correct value" "application/json" v
        Just _ ->  assertFailure "expected String value"
        Nothing -> assertFailure "Content-Type key missing"

testRenderHeadersMapStitch :: TestTree
testRenderHeadersMapStitch = testCase "renderHeadersMap: list of literals" $ do
    let input = [("Content-Type", [BEL.R "application", BEL.R "/", BEL.R "json"])]
    r1 <- renderHeadersMap newEnv (RhsDict input)
    case lookup (CI.mk "content-type") r1 of
        Just (Aeson.String v) -> do
            assertEqual "correct value" "application/json" v
        Just _ ->  assertFailure "expected String value"
        Nothing -> assertFailure "Content-Type key missing"

testRenderHeadersMapMultiPart :: TestTree
testRenderHeadersMapMultiPart = testCase "renderHeadersMap: multiple headers" $ do
    let input =
            [ ("Accept", [BEL.R "text/html"])
            , ("X-Custom", [BEL.R "value123"])
            ]
    result <- renderHeadersMap newEnv (RhsDict input)
    assertEqual "two entries" 2 (length result)
    case lookup (CI.mk "accept") result of
        Nothing -> assertFailure "Accept key missing"
        Just (Aeson.String v) -> assertEqual "Accept value" "text/html" v
        Just _ -> assertFailure "expected String value"
    case lookup (CI.mk "x-custom") result of
        Nothing -> assertFailure "X-Custom key missing"
        Just (Aeson.String v) -> assertEqual "X-Custom value" "value123" v
        Just _ -> assertFailure "expected String value"

testObjectSubset :: TestTree
testObjectSubset = testCase "objectSubset: identical objects" $ do
    let obj1 = HM.fromList [(Key.fromString "a", Aeson.Number 1), (Key.fromString "b", Aeson.Number 2)]
        obj2 = HM.fromList [(Key.fromString "a", Aeson.Number 1), (Key.fromString "b", Aeson.Number 2)]
    assertBool "identical objects are subsets" $ objectSubset obj1 obj2

testObjectSubsetEmpty :: TestTree
testObjectSubsetEmpty = testCase "objectSubset: empty object is subset of any" $ do
    let obj1 = HM.empty :: HM.HashMap Key.Key Aeson.Value
        obj2 = HM.fromList [(Key.fromString "a", Aeson.Number 1)]
    assertBool "empty is subset" $ objectSubset obj1 obj2

testObjectSubsetExtraKey :: TestTree
testObjectSubsetExtraKey = testCase "objectSubset: extra key fails subset" $ do
    let obj1 = HM.fromList [(Key.fromString "a", Aeson.Number 1), (Key.fromString "b", Aeson.Number 2)]
        obj2 = HM.fromList [(Key.fromString "a", Aeson.Number 1)]
    assertBool "extra key should not be subset" $ not (objectSubset obj1 obj2)

testObjectSubsetDifferentValue :: TestTree
testObjectSubsetDifferentValue = testCase "objectSubset: different value is not subset" $ do
    let obj1 = HM.fromList [(Key.fromString "a", Aeson.Number 1)]
        obj2 = HM.fromList [(Key.fromString "a", Aeson.Number 2)]
    assertBool "different value should not be subset" $ not (objectSubset obj1 obj2)

testObjectSubsetNested :: TestTree
testObjectSubsetNested = testCase "objectSubset: nested objects" $ do
    let inner1 = HM.fromList [(Key.fromString "x", Aeson.Number 1)]
        inner2 = HM.fromList [(Key.fromString "x", Aeson.Number 1), (Key.fromString "y", Aeson.Number 2)]
        obj1 = HM.fromList [(Key.fromString "nested", Aeson.Object (KeyMap.fromHashMap inner1))]
        obj2 = HM.fromList [(Key.fromString "nested", Aeson.Object (KeyMap.fromHashMap inner2))]
    assertBool "nested subset" $ objectSubset obj1 obj2

testJsonSubsetEqual :: TestTree
testJsonSubsetEqual = testCase "jsonSubset: identical JSON objects" $ do
    let inputA = "{\"a\":1,\"b\":2}" :: BS.ByteString
        inputB = "{\"a\":1,\"b\":2}" :: BS.ByteString
    assertEqual "equal objects" Equal (jsonSubset inputA inputB)

testJsonSubsetASubsetOfB :: TestTree
testJsonSubsetASubsetOfB = testCase "jsonSubset: A is subset of B" $ do
    let inputA = "{\"a\":1}" :: BS.ByteString
        inputB = "{\"a\":1,\"b\":2}" :: BS.ByteString
    assertEqual "A subset of B" ASubsetOfB (jsonSubset inputA inputB)

testJsonSubsetBSubsetOfA :: TestTree
testJsonSubsetBSubsetOfA = testCase "jsonSubset: B is subset of A" $ do
    let inputA = "{\"a\":1,\"b\":2}" :: BS.ByteString
        inputB = "{\"a\":1}" :: BS.ByteString
    assertEqual "B subset of A" BSubsetOfA (jsonSubset inputA inputB)

testJsonSubsetIncomparable :: TestTree
testJsonSubsetIncomparable = testCase "jsonSubset: incomparable objects" $ do
    let inputA = "{\"a\":1}" :: BS.ByteString
        inputB = "{\"b\":2}" :: BS.ByteString
    assertEqual "incomparable" Incomparable (jsonSubset inputA inputB)

testJsonSubsetInvalidA :: TestTree
testJsonSubsetInvalidA = testCase "jsonSubset: invalid JSON on side A" $ do
    let inputA = "not json" :: BS.ByteString
        inputB = "{\"a\":1}" :: BS.ByteString
    assertEqual "invalid A" (InvalidJson SideA) (jsonSubset inputA inputB)

testJsonSubsetInvalidBoth :: TestTree
testJsonSubsetInvalidBoth = testCase "jsonSubset: invalid JSON on both sides" $ do
    let inputA = "not json" :: BS.ByteString
        inputB = "also not" :: BS.ByteString
    assertEqual "invalid both" (InvalidJson BothSides) (jsonSubset inputA inputB)

testRenderRequestQueryEmpty :: TestTree
testRenderRequestQueryEmpty = testCase "renderRequestQuery: empty input" $ do
    result <- renderRequestQuery newEnv Nothing
    assertEqual "empty query" "" result

testRenderRequestQuerySingle :: TestTree
testRenderRequestQuerySingle = testCase "renderRequestQuery: single param" $ do
    let input = RhsDict [("key", [BEL.R "value"])]
    result <- renderRequestQuery newEnv (Just (RequestSquareQuery input))
    assertEqual "single param" "key=value" result

testRenderRequestQueryMultiple :: TestTree
testRenderRequestQueryMultiple = testCase "renderRequestQuery: multiple params" $ do
    let input = RhsDict
            [ ("a", [BEL.R "1"])
            , ("b", [BEL.R "2"])
            ]
    result <- renderRequestQuery newEnv (Just (RequestSquareQuery input))
    assertBool "contains both params" (("a=1" `Text.isInfixOf` result) && ("b=2" `Text.isInfixOf` result))
    assertBool "has ampersand" ("&" `Text.isInfixOf` result)

testRenderRequestFormEmpty :: TestTree
testRenderRequestFormEmpty = testCase "renderRequestForm: empty input" $ do
    result <- renderRequestForm newEnv Nothing
    assertEqual "empty form" "" result

testRenderRequestFormSingle :: TestTree
testRenderRequestFormSingle = testCase "renderRequestForm: single field" $ do
    let input = RhsDict [("username", [BEL.R "alice"])]
    result <- renderRequestForm newEnv (Just (RequestSquareForm input))
    assertEqual "single field" "username=alice" result

testRenderRequestFormMultiple :: TestTree
testRenderRequestFormMultiple = testCase "renderRequestForm: multiple fields" $ do
    let input = RhsDict
            [ ("name", [BEL.R "John"])
            , ("age", [BEL.R "30"])
            ]
    result <- renderRequestForm newEnv (Just (RequestSquareForm input))
    assertBool "contains both fields" (("name=John" `Text.isInfixOf` result) && ("age=30" `Text.isInfixOf` result))
    assertBool "has ampersand" ("&" `Text.isInfixOf` result)

testRenderRequestCookiesEmpty :: TestTree
testRenderRequestCookiesEmpty = testCase "renderRequestCookies: empty input" $ do
    result <- renderRequestCookies newEnv Nothing
    assertEqual "empty cookies" [] result

testRenderRequestCookiesSingle :: TestTree
testRenderRequestCookiesSingle = testCase "renderRequestCookies: single cookie" $ do
    let input = RhsDict [("session", [BEL.R "abc123"])]
    result <- renderRequestCookies newEnv (Just (RequestSquareCookies input))
    assertBool "has cookie header" (case result of [("Cookie", v)] -> "session=abc123" `isInfixOf` BS.unpack v; _ -> False)

testRenderRequestCookiesMultiple :: TestTree
testRenderRequestCookiesMultiple = testCase "renderRequestCookies: multiple cookies" $ do
    let input = RhsDict
            [ ("sid", [BEL.R "xyz"])
            , ("uid", [BEL.R "42"])
            ]
    result <- renderRequestCookies newEnv (Just (RequestSquareCookies input))
    assertBool "has cookie header" (case result of [("Cookie", v)] -> ("sid=xyz" `isInfixOf` BS.unpack v) && ("uid=42" `isInfixOf` BS.unpack v); _ -> False)

-- Cookie names used to go through Char8, which keeps only the low byte of
-- each character; they are UTF-8 now, like the values.
testRenderRequestCookiesUtf8Name :: TestTree
testRenderRequestCookiesUtf8Name = testCase "renderRequestCookies: a non-Latin-1 name is UTF-8" $ do
    let input = RhsDict [("caf\233\10003", [BEL.R "v"])]
    result <- renderRequestCookies newEnv (Just (RequestSquareCookies input))
    assertEqual "cookie header" [("Cookie", TE.encodeUtf8 "caf\233\10003=v")] result

-- A header whose template renders to a non-string is sent as its JSON text
-- (it used to hit an @error@ call).
testBuildRequestNumericHeader :: TestTree
testBuildRequestNumericHeader = testCase "buildRequest: a header rendering to a number is its JSON text" $ do
    let env = newEnv { BEL.bindings = HM.fromList [("n", Aeson.Number 5)] }
        ci = mkCallItem { ciRequestSpec = (ciRequestSpec mkCallItem) { rqHeaders = RhsDict [("X-N", [BEL.L "n"])] } }
    req <- buildRequest Nothing env ci
    assertEqual "X-N" (Just "5") (lookup "X-N" (HC.requestHeaders req))

-- (auto) begins
testRenderRequestQueryEncoded :: TestTree
testRenderRequestQueryEncoded = testCase "renderRequestQuery: percent-encodes keys and values" $ do
    let input = RhsDict [("q", [BEL.R "John Doe & =x"])]
    result <- renderRequestQuery newEnv (Just (RequestSquareQuery input))
    assertEqual "query encoded" "q=John%20Doe%20%26%20%3Dx" result

testRenderRequestFormEncoded :: TestTree
testRenderRequestFormEncoded = testCase "renderRequestForm: percent-encodes keys and values" $ do
    let input = RhsDict [("name", [BEL.R "a/b c"])]
    result <- renderRequestForm newEnv (Just (RequestSquareForm input))
    assertEqual "form encoded" "name=a%2Fb%20c" result

testBodyPartToPartText :: TestTree
testBodyPartToPartText = testCase "bodyPartToPart: text part" $ do
    let part = bodyPartToPart (BodyPartText "note" "hello world")
    assertEqual "no filename" Nothing (HCMP.partFilename part)
    body <- HCMP.partGetBody part
    case body of
        HI.RequestBodyBS bs -> assertEqual "text body" "hello world" (BS.unpack bs)
        _ -> assertFailure "expected RequestBodyBS"

testBuildRequestCookiesWired :: TestTree
testBuildRequestCookiesWired = testCase "buildRequest: cookies square adds Cookie header" $ do
    let ck = RhsDict [("session", [BEL.R "abc123"])]
        rs = (ciRequestSpec mkCallItem) { rqSquares = rqSquaresNothing { sqCookies = Just (RequestSquareCookies ck) } }
        ci = mkCallItem { ciRequestSpec = rs }
    req <- buildRequest Nothing newEnv ci
    let hs = HC.requestHeaders req
        cookieVal = lookup (CI.mk "Cookie") hs
    assertEqual "Cookie header present" (Just "session=abc123") (BS.unpack <$> cookieVal)
-- (auto) ends

testApplyBodyJson :: TestTree
testApplyBodyJson = testCase "applyBody: RBJson sets JSON body and content-type" $ do
    req <- HC.parseRequest "http://localhost/"
    req' <- applyBody (RBJson 42) req
    let hs = HC.requestHeaders req'
        ct = lookup (CI.mk "Content-Type") hs
    assertBool "Content-Type contains application/json" $
        maybe False ("application/json" `BS.isInfixOf`) ct
    case HC.requestBody req' of
        HC.RequestBodyLBS bs -> assertEqual "JSON body" "42" (L8.unpack bs)
        _ -> assertFailure "expected Lazy ByteString body"

testApplyBodyFormUrl :: TestTree
testApplyBodyFormUrl = testCase "applyBody: RBFormUrl sets URL-encoded body and content-type" $ do
    req <- HC.parseRequest "http://localhost/"
    let kvs = [("name", "John"), ("age", "30")]
    req' <- applyBody (RBFormUrl kvs) req
    let hs = HC.requestHeaders req'
        ct = lookup (CI.mk "Content-Type") hs
    assertEqual "Content-Type is application/x-www-form-urlencoded"
        (Just "application/x-www-form-urlencoded")
        (BS.unpack <$> ct)
    case HC.requestBody req' of
        HC.RequestBodyBS bs -> do
            assertBool "contains name=John" ("name=John" `BS.isInfixOf` bs)
            assertBool "contains age=30" ("age=30" `BS.isInfixOf` bs)
        _ -> assertFailure "expected strict ByteString body"
    reqEmpty <- applyBody (RBFormUrl []) req
    case HC.requestBody reqEmpty of
        HC.RequestBodyBS bs -> assertEqual "empty form body" "" (BS.unpack bs)
        _ -> assertFailure "expected strict ByteString body"

testApplyBodyRaw :: TestTree
testApplyBodyRaw = testCase "applyBody: RBRaw sets raw body with custom content-type" $ do
    req <- HC.parseRequest "http://localhost/"
    let rawBody = "custom raw data" :: BS.ByteString
        contentType = "text/custom" :: Text.Text
    req' <- applyBody (RBRaw rawBody contentType) req
    let hs = HC.requestHeaders req'
        ct = lookup (CI.mk "Content-Type") hs
    assertEqual "Content-Type matches" (Just "text/custom") (BS.unpack <$> ct)
    case HC.requestBody req' of
        HC.RequestBodyBS bs -> assertEqual "raw body matches" rawBody bs
        _ -> assertFailure "expected strict ByteString body"

testApplyBodyMultipartEmpty :: TestTree
testApplyBodyMultipartEmpty = testCase "applyBody: RBMultipart empty parts" $ do
    req <- HC.parseRequest "http://localhost/"
    req' <- applyBody (RBMultipart []) req
    let hs = HC.requestHeaders req'
        ct = lookup (CI.mk "Content-Type") hs
    assertBool "Content-Type contains multipart/form-data" $
        maybe False ("multipart/form-data" `BS.isInfixOf`) ct
    let body = HC.requestBody req'
    assertBool "body is set" $ case body of
        HC.RequestBodyLBS bs -> not (L8.null bs)
        HC.RequestBodyBS bs  -> not (BS.null bs)
        _                    -> True

-- ---------------------------------------------------------------------------
-- Phase 1: external variables and unbound-name detection.
-- ---------------------------------------------------------------------------

phase1Tests :: TestTree
phase1Tests = testGroup "phase 1"
  [ testCase "parseVarArg splits on the first =" $ do
      assertEqual "plain" (Right ("A", "b")) (parseVarArg "A=b")
      assertEqual "value with =" (Right ("TOKEN", "a=b=c")) (parseVarArg "TOKEN=a=b=c")
      assertEqual "empty value" (Right ("E", "")) (parseVarArg "E=")
  , testCase "parseVarArg rejects bad names" $
      mapM_ (\a -> assertBool a (isLeft (parseVarArg a))) ["", "=x", "noequals", "1A=x", "A-B=x", "A B=x"]
  , testCase "externalVars: HH200_VAR_ prefix only, --var wins" $ do
      let env = [("HH200_VAR_KEY", "from-env"), ("HH200_VAR_ONLY_ENV", "e"), ("KEY", "not-exposed"), ("HOME", "/root"), ("HH200_VAR_", "nameless")]
          vars = externalVars env [("KEY", "from-cli")]
      assertEqual "--var wins" (Just (Aeson.String "from-cli")) (HM.lookup "KEY" vars)
      assertEqual "env var bound without prefix" (Just (Aeson.String "e")) (HM.lookup "ONLY_ENV" vars)
      assertEqual "unprefixed and nameless ignored" ["KEY", "ONLY_ENV"] (sortTexts (HM.keys vars))
  , testCase "unboundNames: bare names only, across URL, headers, squares and body" $ do
      let hs = RhsDict [("Authorization", [BEL.R "Bearer ", BEL.L "TOKEN"]), ("X-N", [BEL.L " 1 + 2 "])]
          q = RhsDict [("q", [BEL.L "Q"])]
          rs = (ciRequestSpec mkCallItem)
                { rqUrl = LexedUrlSegments [BEL.R "http://h/", BEL.L "PATH"]
                , rqHeaders = hs
                , rqSquares = rqSquaresNothing { sqQuery = Just (RequestSquareQuery q) }
                , rqBody = "{\"a\": \"{{BODY}}\", \"b\": {{true}}, \"c\": \"{{jsonpath \\\"$.x\\\"}}\", \"d\": \"{{BOUND}}\"}"
                }
          env = newEnv { BEL.bindings = HM.fromList [("BOUND", Aeson.String "x")] }
      assertEqual "unbound" ["BODY", "PATH", "Q", "TOKEN"] (sortTexts (unboundNames env mkCallItem { ciRequestSpec = rs }))
  ]
  where
    isLeft = either (const True) (const False)
    sortTexts = foldr ins []
    ins x [] = [x]
    ins x (y : ys) = if x <= y then x : y : ys else y : ins x ys

-- Repeated names used to be glued into one value: @tag=ab@.
testRepeatedNames :: TestTree
testRepeatedNames = testCase "a repeated name is sent as often as it is written, in order" $ do
    let twice = RhsDict [("b", [BEL.R "1"]), ("a", [BEL.R "2"]), ("b", [BEL.R "3"])]
    assertEqual "query" "b=1&a=2&b=3" =<< renderRequestQuery newEnv (Just (RequestSquareQuery twice))
    assertEqual "form" "b=1&a=2&b=3" =<< renderRequestForm newEnv (Just (RequestSquareForm twice))
    req <- buildRequest Nothing newEnv mkCallItem { ciRequestSpec = (ciRequestSpec mkCallItem) { rqHeaders = twice } }
    assertEqual "headers" ["1", "3"] [ v | (k, v) <- HC.requestHeaders req, k == CI.mk "b" ]

testQueryJoinsUrl :: TestTree
testQueryJoinsUrl = testCase "buildRequest: [Query] extends a query already in the URL" $ do
    let query url = do
            let sq = rqSquaresNothing { sqQuery = Just (RequestSquareQuery (RhsDict [("b", [BEL.R "2"])])) }
                rs = (ciRequestSpec mkCallItem) { rqUrl = url, rqSquares = sq }
            HC.queryString <$> buildRequest Nothing bodyEnv mkCallItem { ciRequestSpec = rs }
    assertEqual "no query" "?b=2" =<< query (LexedUrlFull "http://x/p")
    assertEqual "a query" "?a=1&b=2" =<< query (LexedUrlFull "http://x/p?a=1")
    assertEqual "a bare ?" "?b=2" =<< query (LexedUrlFull "http://x/p?")
    assertEqual "a trailing &" "?a=1&b=2" =<< query (LexedUrlFull "http://x/p?a=1&")
    assertEqual "templated" "?a=3&b=2" =<< query (LexedUrlSegments (BEL.partitions "http://x/p?a={{N}}"))

testJsonSubsetNull :: TestTree
testJsonSubsetNull = testCase "jsonSubset: null matches only null" $ do
    assertEqual "null" Equal (jsonSubset "{\"a\":null}" "{\"a\":null}")
    assertEqual "a value" Incomparable (jsonSubset "{\"a\":null}" "{\"a\":1}")
    assertEqual "a missing key" BSubsetOfA (jsonSubset "{\"a\":null}" "{}")
