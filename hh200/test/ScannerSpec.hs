{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | What a script means: how its lines are read into requests, sections, names
-- and bodies, and which scripts are refused. "DiagnoseSpec" has the messages.
module ScannerSpec (spec) where

import Test.Tasty
import Test.Tasty.HUnit
import Control.Monad (void)
import qualified BEL
import Data.List (isInfixOf)
import qualified Data.Text as Text

import Hh200.Types as Hh
import Hh200.Scanner as Hh


scanTokens :: String -> IO [Hh.Token]
scanTokens input = case Hh.alexScanTokens input of
    Left e -> assertFailure ("lex error: " ++ Hh.lexErrorMsg e)
    Right ts -> pure ts

spec :: TestTree
spec = testGroup "Scanner and Parser"
  [ testScanner_lrBasic
  , testScanner_lrMustache
  , testScanner_lrInvalid
  , testScanner_lrResponseOrder
  , testScanner_lrRequestConfigs
  , testScanner_durations
  , testScanner_namesInHttp
  , testScanner_entryNames
  , testScanner_vars
  , testScanner_templatedUrl
  , testScanner_itemNames
  , testScanner_textBody
  , testScanner_silentMisreads
  ]

-- | The script 'Hh.analyze' makes of a source; the test fails with its error otherwise.
parsed :: String -> IO Hh.Script
parsed src = Hh.analyze (Hh.snippet (Text.pack src)) >>= either (assertFailure . ("Failed to parse: " ++) . Text.unpack) pure

-- | The only call item of a script.
onlyItem :: String -> IO Hh.CallItem
onlyItem src = do
    sc <- parsed src
    case Hh.callItems sc of
        [ci] -> pure ci
        cis -> assertFailure ("expected one call item, got " ++ show (length cis))

-- | 'Hh.analyze' refuses the source.
refused :: String -> Assertion
refused src = do
    r <- Hh.analyze (Hh.snippet (Text.pack src))
    either (const (pure ())) (assertFailure . ("Should have failed to parse: " ++) . show) r

testScanner_lrBasic :: TestTree
testScanner_lrBasic = testGroup "Lexer and Parser - Basic"
  [ testCase "Basic request with headers" $
      void (parsed "POST http://localhost:9999/echo.php\nAuthorization: Bearer \nTest: $.data.id\nUser-Agent: \"lite\"")

  , testCase "POST with JSON body" $ do
      rs <- Hh.ciRequestSpec <$> onlyItem "POST http://httpbin.org/post\nContent-Type: application/json\n\n{ \"foo\": \"bar\", \"baz\": 123 }"
      Hh.rqBody rs @?= "{ \"foo\": \"bar\", \"baz\": 123 }"

  , testCase "POST with multiline JSON" $ do
      rs <- Hh.ciRequestSpec <$> onlyItem "POST http://httpbin.org/post\nContent-Type: application/json\n\n{\n  \"foo\": \"bar\",\n  \"baz\": 123\n}"
      Hh.rqBody rs @?= "{\n  \"foo\": \"bar\",\n  \"baz\": 123\n}"

  , testCase "TRACE is an accepted method" $
      void (parsed "TRACE http://localhost:9999/echo\nHTTP 200")

  , testCase "CONNECT is an accepted method" $
      void (parsed "CONNECT http://localhost:9999/echo\nHTTP 200")
  ]

testScanner_lrMustache :: TestTree
testScanner_lrMustache = testGroup "Lexer and Parser - Mustache"
  [ testCase "Template variable renders" $
      void (parsed "POST http://httpbin.org/post&unused={{100}}")

  , testCase "a URL without a template stays whole" $ do
      (url, _) <- onlyRequest "GET http://x/api/resource\n"
      assertEqual "url" (Hh.LexedUrlFull "http://x/api/resource") url

  , testCase "a URL with templates is split into parts" $ do
      (url, _) <- onlyRequest "GET http://x/{{ID}}/y?q={{Q}}\n"
      assertEqual "url" (Hh.LexedUrlSegments
          [BEL.R "http://x/", BEL.L "ID", BEL.R "/y?q=", BEL.L "Q"]) url

  , testCase "a URL with unbalanced templates stays whole" $
      mapM_ (\u -> do
                (url, _) <- onlyRequest ("GET " ++ u ++ "\n")
                assertEqual u (Hh.LexedUrlFull (Text.pack u)) url)
          [ "http://x/{{id"            -- open, no close
          , "http://x/id}}"            -- close, no open
          , "http://x/{{a}}{{b}"       -- two opens, one close
          , "http://x/{{{a}}"          -- triple open
          , "http://x/{{a}}}}"         -- extra close
          , "http://x/{}"              -- single braces aren't a template
          ]
  ]

testScanner_lrInvalid :: TestTree
testScanner_lrInvalid = testGroup "Lexer and Parser - Errors"
  [ testCase "Invalid method fails" $ refused "INVALID http://httpbin.org/post"
  , testCase "Empty input fails" $ refused ""
  , testCase "a character that starts no token is a lex error with a message" $
      case Hh.scanSafe "GET / @" of
        Right toks -> assertFailure ("expected a lex error, got " ++ show toks)
        Left err -> assertBool "error message is present" (not (null (Hh.lexErrorMsg err)))
  ]

assertResponseSquares :: Hh.ResponseSpec -> IO ()
assertResponseSquares rs = case Hh.rpSquares rs of
    (Just (Hh.ResponseSquareCaptures (Hh.RhsDict caps)), Just (Hh.ResponseSquareAsserts asserts)) -> do
        assertBool "Has captures" (not (null caps))
        assertBool "Has asserts" (not (null asserts))
    _ -> assertFailure "Expected both Captures and Asserts response squares"

testScanner_lrResponseOrder :: TestTree
testScanner_lrResponseOrder = testGroup "lexer and parser for response block order"
  [ testCase "Captures before Asserts" $
      responseSquares "GET http://localhost\n\nHTTP 200\n[Captures]\nfoo: bar\n\n[Asserts]\n> true\n"
  , testCase "Asserts before Captures" $
      responseSquares "GET http://localhost\n\nHTTP 200\n[Asserts]\n> true\n\n[Captures]\nfoo: bar\n"
  ]
  where
    responseSquares src = do
        ci <- onlyItem src
        maybe (assertFailure "Should have response spec") assertResponseSquares (Hh.ciResponseSpec ci)

testScanner_namesInHttp :: TestTree
testScanner_namesInHttp = testCase "a header or field named http... isn't a second request" $ do
    rs <- Hh.ciRequestSpec <$> onlyItem "POST http://localhost\nhttp-referer: https://a.example\n[Form]\nhttp_ref:\nhttps: 1\n"
    let Hh.RhsDict headers = Hh.rqHeaders rs
    assertEqual "headers" ["http-referer"] (map fst headers)
    case Hh.sqForm (Hh.rqSquares rs) of
        Just (Hh.RequestSquareForm (Hh.RhsDict fields)) -> assertEqual "fields" ["http_ref", "https"] (map fst fields)
        other -> assertFailure ("form: " ++ show other)

testScanner_entryNames :: TestTree
testScanner_entryNames = testCase "[Form], [Query] and [MultipartFormData] take any name, and end where they did" $ do
    let names = ["user.name", "user[name]", "a[]", "$top", "options", "GET", "Form", "HTTP", "then", "1st", "5", "a/b", "\233", "ok"]
        block = concatMap (++ ": x y\n") (map Text.unpack names)
    items <- Hh.callItems <$> parsed (
        "POST http://localhost\n[Query]\n" ++ block ++ "\n[Form]\n# comment: 1\n" ++ block ++ "options : z\n"
        ++ "[Vars]\nV: 1\nHTTP 200\nX-A: 1\n\n"
        ++ "POST http://localhost\n[Form]\na.b: 1\nGET http://localhost/two\nHTTP 201\n\n"
        ++ "POST http://localhost\n[MultipartFormData]\n" ++ block ++ "[Vars]\nV: 1\n\n"
        ++ "\"n\"\nPOST http://localhost\n[Query]\na.b: 1\n{ \"c.d\": 1 }\nHTTP 200\n")
    let rqs = map Hh.ciRequestSpec items
        dict sq = case sq of
            Just (Hh.RequestSquareForm (Hh.RhsDict d)) -> map fst d
            Just (Hh.RequestSquareQuery (Hh.RhsDict d)) -> map fst d
            Just (Hh.RequestSquareMultipart (Hh.RhsDict d)) -> map fst d
            _ -> []
    assertEqual "multipart" [[], [], [], names, []] (map (dict . Hh.sqMultipart . Hh.rqSquares) rqs)
    assertEqual "forms" [names ++ ["options"], ["a.b"], [], [], []] (map (dict . Hh.sqForm . Hh.rqSquares) rqs)
    assertEqual "queries" [names, [], [], [], ["a.b"]] (map (dict . Hh.sqQuery . Hh.rqSquares) rqs)
    assertEqual "body" "{ \"c.d\": 1 }" (Hh.rqBody (last rqs))

testScanner_durations :: TestTree
testScanner_durations = testCase "a duration is a whole number of ms, s or m, up to a day" $ do
    map Hh.parseDuration ["500ms", "60s", "2m", "1440m"] @?= map Just [500000, 60000000, 120000000, 86400000000]
    map Hh.parseDuration ["", "60", "s", "0s", "-1s", "1.5s", "1 s", "1441m", "1h"] @?= replicate 9 Nothing

testScanner_lrRequestConfigs :: TestTree
testScanner_lrRequestConfigs = testCase "lexer and parser for request configs" $ do
    rs <- Hh.ciRequestSpec <$> onlyItem "GET http://localhost\nAuthorization: Bearer token\n[Configs]\ntimeout: 3s\n\n{ \"body\": \"here\" }\n"
    case Hh.sqConfigs (Hh.rqSquares rs) of
        Just (Hh.RequestSquareConfigs (Hh.RhsDict cfgs)) ->
            assertBool "Has configs" (not (null cfgs))
        _ -> assertFailure "Expected Configs request square"
    assertEqual "Payload correct" "{ \"body\": \"here\" }" (Hh.rqBody rs)

-- | Phase 1: the @[Vars]@ request square.
testScanner_vars :: TestTree
testScanner_vars = testGroup "[Vars] square"
  [ testCase "Vars lexes as a keyword" $ do
      tokens <- scanTokens "[Vars]"
      assertBool "KW_VARS token" (any isVars tokens)
  , testCase "a [Vars] block parses into sqVars" $ do
      rs <- Hh.ciRequestSpec <$> onlyItem resendLike
      case Hh.sqVars (Hh.rqSquares rs) of
          Just (Hh.RequestSquareVars (Hh.RhsDict d)) -> do
              assertEqual "names" ["IMG", "KIND"] (sortText (map fst d))
              assertEqual "IMG value" [BEL.R "base64-file,photo.png"] (concat (lookup "IMG" d))
          _ -> assertFailure "expected a Vars square"
      assertBool "body kept" (not (Text.null (Hh.rqBody rs)))
  , testCase "[Vars] sits beside other request squares" $ do
      rs <- Hh.ciRequestSpec <$> onlyItem "POST http://localhost/x\n[Query]\nq: 1\n[Vars]\nA: b\n"
      assertBool "query" (isJustSq (Hh.sqQuery (Hh.rqSquares rs)))
      assertBool "vars" (isJustSq (Hh.sqVars (Hh.rqSquares rs)))
  , testCase "[Vars] names are definitions for the LSP index" $ do
      s <- parsed "POST http://localhost/x\n[Vars]\nIMG: base64-file,a.png\n"
      assertBool "IMG indexed" ("IMG" `elem` map fst (Hh.ixCaptures (Hh.index s)))
  ]
  where
    isVars (Hh.KW_VARS _) = True
    isVars _ = False
    isJustSq = maybe False (const True)
    sortText = foldr insert []
    insert x [] = [x]
    insert x (y : ys) = if x <= y then x : y : ys else y : insert x ys
    resendLike = concat
        [ "POST https://api.resend.com/emails\n"
        , "Authorization: Bearer {{RESEND_API_KEY}}\n"
        , "Content-Type: application/json\n"
        , "[Vars]\n"
        , "IMG: base64-file,photo.png\n"
        , "KIND: image/png\n"
        , "{ \"attachments\": [ { \"filename\": \"photo.png\", \"content\": \"{{IMG}}\" } ] }\n"
        , "HTTP 200\n"
        ]

-- | The URL and body of the only call item in a script.
onlyRequest :: String -> IO (Hh.LexedUrl, Text.Text)
onlyRequest src = do
    rs <- Hh.ciRequestSpec <$> onlyItem src
    pure (Hh.rqUrl rs, Hh.rqBody rs)

testScanner_templatedUrl :: TestTree
testScanner_templatedUrl = testGroup "a URL starting with a template"
  [ testCase "lexes as one URL token after a method" $ do
      tokens <- scanTokens "GET {{BASE}}/api/feed?user={{READER}}&limit=20\n"
      case tokens of
          [Hh.METHOD _ "GET", Hh.URL _ u, Hh.LN _] ->
              assertEqual "url" "{{BASE}}/api/feed?user={{READER}}&limit=20" u
          _ -> assertFailure (show tokens)

  , testCase "parses into template parts" $ do
      (url, _) <- onlyRequest "POST {{BASE}}/api/circles/{{CIRCLE}}/updates\nHTTP 201\n"
      assertEqual "url" (Hh.LexedUrlSegments
          [BEL.L "BASE", BEL.R "/api/circles/", BEL.L "CIRCLE", BEL.R "/updates"]) url

  , testCase "may be the whole URL" $ do
      (url, _) <- onlyRequest "GET {{URL}}\nHTTP 200\n"
      assertEqual "url" (Hh.LexedUrlSegments [BEL.L "URL"]) url

  , testCase "may have spaces inside the template" $ do
      (url, _) <- onlyRequest "GET {{ BASE }}/x\n"
      assertEqual "url" (Hh.LexedUrlSegments [BEL.L " BASE ", BEL.R "/x"]) url

  , testCase "leaves the JSON body after it a body" $ do
      (_, body) <- onlyRequest "POST {{BASE}}/x\nContent-Type: application/json\n{\n  \"a\": \"{{A}}\"\n}\nHTTP 201\n"
      assertEqual "body" "{\n  \"a\": \"{{A}}\"\n}" body

  , testCase "isn't a URL without a method: a lone template line stays a body" $ do
      tokens <- scanTokens "POST http://x/\n{{BODY}}\n"
      case tokens of
          [Hh.METHOD _ _, Hh.URL _ _, Hh.LN _, Hh.BRACE_ENCLOSED _ b, Hh.LN _] ->
              assertEqual "body" "{{BODY}}" b
          _ -> assertFailure (show tokens)
  ]

-- | The start of the first diagnostic, when the script doesn't parse.
diagnosticAt :: String -> IO (Maybe (Int, Int), String)
diagnosticAt input = do
    r <- Hh.parseWithDiagnostics (Text.pack input)
    pure $ case r of
        Left (d : _) -> let Hh.SrcSpan p _ = Hh.diagSpan d in (Just p, Text.unpack (Hh.diagMessage d))
        _ -> (Nothing, "")

testScanner_itemNames :: TestTree
testScanner_itemNames = testGroup "item names and dependencies"
  [ testCase "a name on the line above its request" $ do
      sc <- parsed "\"post\"\nPOST http://x/a\nHTTP 201\n\n\"post\" then \"read\"\nGET http://x/b\n"
      namesAndDeps sc @?= [("post", []), ("read", ["post"])]

  , testCase "a name on the same line as its request" $ do
      sc <- parsed "\"a\" GET http://x/a\n"
      namesAndDeps sc @?= [("a", [])]

  , testCase "blank lines and comments between a name and its request" $ do
      sc <- parsed "\"a\"\n\n# about a\nGET http://x/a\n"
      namesAndDeps sc @?= [("a", [])]

  , testCase "several dependencies" $ do
      sc <- parsed "\"a\"\nGET http://x/a\n\n\"b\"\nGET http://x/b\n\n\"a\" \"b\" then \"c\"\nGET http://x/c\n"
      namesAndDeps sc @?= [("a", []), ("b", []), ("c", ["a", "b"])]

  , testCase "named and unnamed items mix" $ do
      sc <- parsed "GET http://x/a\n\n\"b\"\nGET http://x/b\n"
      namesAndDeps sc @?= [("", []), ("b", [])]

  , testCase "a dependency on an unknown item is refused at its position" $ do
      (pos, msg) <- diagnosticAt "\"a\"\nGET http://x/a\n\n\"a\" \"nope\" then \"b\"\nGET http://x/b\n"
      assertEqual "position" (Just (4, 5)) pos
      assertBool msg ("\"nope\"" `isInfixOf` msg && "earlier item" `isInfixOf` msg)

  , testCase "a dependency on a later item is refused (items run in file order)" $ do
      (pos, _) <- diagnosticAt "\"b\" then \"a\"\nGET http://x/a\n\n\"b\"\nGET http://x/b\n"
      assertEqual "position" (Just (1, 1)) pos

  , testCase "a name used twice is refused at the second" $ do
      (pos, msg) <- diagnosticAt "\"a\"\nGET http://x/a\n\n\"a\"\nGET http://x/b\n"
      assertEqual "position" (Just (4, 1)) pos
      assertBool msg ("names two items" `isInfixOf` msg)
  ]
  where
    namesAndDeps sc = [ (Hh.ciName ci, Hh.ciDeps ci) | ci <- Hh.callItems sc ]

-- | The body of a script's only request.
onlyBody :: String -> IO Text.Text
onlyBody src = Hh.rqBody . Hh.ciRequestSpec <$> onlyItem src

testScanner_textBody :: TestTree
testScanner_textBody = testGroup "``` text body"
  [ testCase "the lines between the fences are the body, each with its newline" $ do
      ci <- onlyItem "PUT http://x/98\n```\ndata on stdin\n```\nHTTP 200\n"
      Hh.rqBody (Hh.ciRequestSpec ci) @?= "data on stdin\n"
      fmap (map fromEnum . Hh.rpStatuses) (Hh.ciResponseSpec ci) @?= Just [200]

  , testCase "blank lines, # and { inside are text, not comments or JSON" $ do
      b <- onlyBody "POST http://x/\n```\na\n\n# not a comment\n{ \"x\": 1\n```\n"
      b @?= "a\n\n# not a comment\n{ \"x\": 1\n"

  , testCase "CRLF line endings are kept" $ do
      b <- onlyBody "PUT http://x/\r\n```\r\na\r\nb\r\n```\r\nHTTP 200\r\n"
      b @?= "a\r\nb\r\n"

  , testCase "an empty block is an empty body" $ do
      b <- onlyBody "PUT http://x/\n```\n```\n"
      b @?= ""

  , testCase "the closing fence may end the file, and may have trailing spaces" $ do
      b <- onlyBody "PUT http://x/\n```  \na\n```  "
      b @?= "a\n"

  , testCase "follows headers and request squares" $ do
      rs <- Hh.ciRequestSpec <$> onlyItem "POST http://x/\nContent-Type: text/csv\n[Vars]\nN: 1\n```\na,b\n```\nHTTP 201\n"
      Hh.rqBody rs @?= "a,b\n"
      let Hh.RhsDict hs = Hh.rqHeaders rs
      assertBool "Content-Type header" ("Content-Type" `elem` map fst hs)

  , testCase "the token spans the block, fences included" $ do
      tokens <- scanTokens "PUT http://x/\n```\na\n```\n"
      case tokens of
          [Hh.METHOD _ _, Hh.URL _ _, Hh.LN _, Hh.TEXT_BLOCK _ n b, Hh.LN _] -> do
              b @?= "a\n"
              n @?= length ("```\na\n```" :: String)
          _ -> assertFailure (show tokens)

  , testCase "a block without a closing fence is refused" $ do
      (at, msg) <- diagnosticAt "PUT http://x/\n```\ndata\n"
      at @?= Just (2, 1)
      assertBool msg ("unterminated" `isInfixOf` msg)

  , testCase "text on the opening fence's line is refused" $ do
      (at, msg) <- diagnosticAt "PUT http://x/\n```data\n```\n"
      at @?= Just (2, 1)
      assertBool msg ("line after the fence" `isInfixOf` msg)

  , testCase "`text` on one line is the body exactly, without a newline" $ do
      b <- onlyBody "POST http://x/\n`a=1&b={{B}} c`\nHTTP 200\n"
      b @?= "a=1&b={{B}} c"

  , testCase "`` is an empty body, and ``` is still a fence" $ do
      e <- onlyBody "POST http://x/\n``\n"
      e @?= ""
      f <- onlyBody "POST http://x/\n```\n`x`\n```\n"
      f @?= "`x`\n"

  , testCase "a text line without fences is refused, not sent as empty headers" $
      refused "PUT http://x/98\ndata on stdin\nHTTP 200\n"

  , testCase "a bare name on its own line is still a binding" $ do
      rs <- Hh.ciRequestSpec <$> onlyItem "GET http://x/\nX-Empty\nHTTP 200\n"
      let Hh.RhsDict hs = Hh.rqHeaders rs
      assertBool "X-Empty header" ("X-Empty" `elem` map fst hs)
  ]

-- | Input that used to parse as something other than what it says.
testScanner_silentMisreads :: TestTree
testScanner_silentMisreads = testGroup "refused or kept, not quietly misread"
  [ testCase "double quotes are part of a header or query value" $ do
      rs <- Hh.ciRequestSpec <$> onlyItem "GET http://x/\nIf-None-Match: \"abc\"\n[Query]\nq: \"exact phrase\"\n"
      Hh.rqHeaders rs @?= Hh.RhsDict [("If-None-Match", [BEL.R "\"abc\""])]
      case Hh.sqQuery (Hh.rqSquares rs) of
          Just (Hh.RequestSquareQuery d) -> d @?= Hh.RhsDict [("q", [BEL.R "\"exact phrase\""])]
          _ -> assertFailure "expected a Query square"

  , testCase "double quotes around a [Vars] value still only delimit it" $ do
      rs <- Hh.ciRequestSpec <$> onlyItem "GET http://x/\n[Vars]\nA: \" b \"\n"
      case Hh.sqVars (Hh.rqSquares rs) of
          Just (Hh.RequestSquareVars d) -> d @?= Hh.RhsDict [("A", [BEL.R " b "])]
          _ -> assertFailure "expected a Vars square"

  , testCase "a space in a URL is refused where the rest starts" $ do
      (at, msg) <- diagnosticAt "GET http://x/items/a b\n"
      at @?= Just (1, 22)
      msg @?= "unexpected \"b\" after the URL"

  , testCase "a status after the URL on one line still parses" $
      void (parsed "GET http://x/ HTTP 200\n")

  , testGroup "asserts that parse"
      [ testCase a (void (parsed (assertScript a)))
      | a <- [ "jsonpath \"$.id\" == 5", "jsonpath \"$.id\" <= -1.5e3", "(A + 1) * 2 != jsonpath \"$.n\" - 1"
             , "header \"X-A\" exists", "header \"X-A\" not exists", "debug A", "A copy", " true"
             , "jsonpath \"$.s\" == \"a \\\"b\\\" > c\"", "jsonpath \"$.id\" != null" ] ]

  , testGroup "asserts that are refused"
      [ testCase a $ do
          (at, msg) <- diagnosticAt (assertScript a)
          at @?= Just (4, 1)
          assertBool msg ("bad assert" `isInfixOf` msg)
      | a <- [ "jsonpath \"$.id\" > 100", "jsonpath \"$.id\" < 1", "jsonpath \"$.name\" contains \"z\""
             , "jsonpath \"$.id\" exists", "A == 1 && A == 2", "header \"X-A\" == \"b\"", "jsnpath \"$.id\" == 6"
             , "jsonpath $.id == 6", "A == {{B}}", "A ==", "(A == 1", "A == \"x", "header \"X\" exists == true" ] ]
  ]
  where
    assertScript a = "GET http://x/\nHTTP 200\n[Asserts]\n>" ++ a ++ "\n"
