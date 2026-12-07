{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module ScannerSpec where

import Test.Tasty
import Test.Tasty.HUnit
import Control.Monad.Trans.Except (runExceptT)
import qualified Data.HashMap.Strict as HM
import qualified BEL
import Data.List (isInfixOf)

import Hh200.Types as Hh
import Hh200.Scanner as Hh

-- ??: review RhsDict, Content-Type rhs ideally doesn't require ""
--
-- GET http://localhost:9999/api/login
-- Content-Type: "application/json"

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
  , testScanner_vars
  , testScanner_templatedUrl
  , testScanner_itemNames
  ]

testScanner_lrBasic :: TestTree
testScanner_lrBasic = testGroup "Lexer and Parser - Basic"
  [ testCase "Basic request with headers" $ do
      tokens <- scanTokens "POST http://localhost:9999/echo.php\nAuthorization: Bearer \nTest: $.data.id\nUser-Agent: \"lite\""
      res <- runExceptT (Hh.parse tokens)
      case res of
          Right _ -> pure ()
          Left _ -> assertFailure $ show tokens

  , testCase "POST with JSON body" $ do
      let input = "POST http://httpbin.org/post\nContent-Type: application/json\n\n{ \"foo\": \"bar\", \"baz\": 123 }"
      tokens <- scanTokens input
      res <- runExceptT (Hh.parse tokens)
      case res of
          Right _ -> pure ()
          Left _ -> assertFailure $ "Failed to parse: " ++ show tokens

  , testCase "POST with multiline JSON" $ do
      let input = "POST http://httpbin.org/post\nContent-Type: application/json\n\n{\n  \"foo\": \"bar\",\n  \"baz\": 123\n}"
      tokens <- scanTokens input
      res <- runExceptT (Hh.parse tokens)
      case res of
          Right _ -> pure ()
          Left _ -> assertFailure $ "Failed to parse: " ++ show tokens

  , testCase "TRACE is an accepted method" $ do
      tokens <- scanTokens "TRACE http://localhost:9999/echo\nHTTP 200"
      res <- runExceptT (Hh.parse tokens)
      case res of
          Right _ -> pure ()
          Left _ -> assertFailure "TRACE failed to parse"

  , testCase "CONNECT is an accepted method" $ do
      tokens <- scanTokens "CONNECT http://localhost:9999/echo\nHTTP 200"
      res <- runExceptT (Hh.parse tokens)
      case res of
          Right _ -> pure ()
          Left _ -> assertFailure "CONNECT failed to parse"
  ]

testScanner_lrMustache :: TestTree
testScanner_lrMustache = testGroup "Lexer and Parser - Mustache"
  [ testCase "Template variable renders" $ do
      let input = "POST http://httpbin.org/post&unused={{100}}"
      tokens <- scanTokens input
      res <- runExceptT (Hh.parse tokens)
      case res of
          Right _ -> pure ()
          Left _ -> assertFailure $ "Failed to parse: " ++ show tokens
  ]

testScanner_lrInvalid :: TestTree
testScanner_lrInvalid = testGroup "Lexer and Parser - Errors"
  [ testCase "Invalid method fails" $ do
      let input = "INVALID http://httpbin.org/post"
      tokens <- scanTokens input
      res <- runExceptT (Hh.parse tokens)
      case res of
          Right _ -> assertFailure "Should have failed to parse"
          Left _ -> pure ()

  , testCase "Empty input fails" $ do
      let input = ""
      tokens <- scanTokens input
      res <- runExceptT (Hh.parse tokens)
      case res of
          Right _ -> assertFailure "Should have failed to parse"
          Left _ -> pure ()
  ]

assertResponseSquares :: Hh.ResponseSpec -> IO ()
assertResponseSquares rs = case Hh.rpSquares rs of
    (Just (Hh.ResponseSquareCaptures (Hh.RhsDict caps)), Just (Hh.ResponseSquareAsserts asserts)) -> do
        assertBool "Has captures" (not (HM.null caps))
        assertBool "Has asserts" (not (null asserts))
    _ -> assertFailure "Expected both Captures and Asserts response squares"

testScanner_lrResponseOrder :: TestTree
testScanner_lrResponseOrder = testGroup "lexer and parser for response block order"
  [ testCase "Captures before Asserts" $ do
      let input = "GET http://localhost\n\nHTTP 200\n[Captures]\nfoo: bar\n\n[Asserts]\n> true\n"
      tokens <- scanTokens input
      res <- runExceptT (Hh.parse tokens)
      case res of
          Right s -> do
              let ci = head (Hh.callItems s)
              case Hh.ciResponseSpec ci of
                  Just rs -> assertResponseSquares rs
                  Nothing -> assertFailure "Should have response spec"
          Left (err, _) -> assertFailure $ "Failed to parse: " ++ err

  , testCase "Asserts before Captures" $ do
      let input = "GET http://localhost\n\nHTTP 200\n[Asserts]\n> true\n\n[Captures]\nfoo: bar\n"
      tokens <- scanTokens input
      res <- runExceptT (Hh.parse tokens)
      case res of
          Right s -> do
              let ci = head (Hh.callItems s)
              case Hh.ciResponseSpec ci of
                  Just rs -> assertResponseSquares rs
                  Nothing -> assertFailure "Should have response spec"
          Left (err, _) -> assertFailure $ "Failed to parse: " ++ err
  ]

testScanner_lrRequestConfigs :: TestTree
testScanner_lrRequestConfigs = testCase "lexer and parser for request configs" $ do
    let input = "GET http://localhost\nAuthorization: Bearer token\n[Configs]\nretry: 3\n\n{ \"body\": \"here\" }\n"
    tokens <- scanTokens input
    res <- runExceptT (Hh.parse tokens)
    case res of
        Right s -> do
            let ci = head (Hh.callItems s)
                rs = Hh.ciRequestSpec ci
            case Hh.sqConfigs (Hh.rqSquares rs) of
                Just (Hh.RequestSquareConfigs (Hh.RhsDict cfgs)) ->
                    assertBool "Has configs" (not (HM.null cfgs))
                _ -> assertFailure "Expected Configs request square"
            assertEqual "Payload correct" "{ \"body\": \"here\" }" (Hh.rqBody rs)
        Left (err, _) -> assertFailure $ "Failed to parse: " ++ err

-- | Phase 1: the @[Vars]@ request square.
testScanner_vars :: TestTree
testScanner_vars = testGroup "[Vars] square"
  [ testCase "Vars lexes as a keyword" $ do
      tokens <- scanTokens "[Vars]"
      assertBool "KW_VARS token" (any isVars tokens)
  , testCase "a [Vars] block parses into sqVars" $ do
      rs <- firstRequest resendLike
      case Hh.sqVars (Hh.rqSquares rs) of
          Just (Hh.RequestSquareVars (Hh.RhsDict d)) -> do
              assertEqual "names" ["IMG", "KIND"] (sortText (HM.keys d))
              assertEqual "IMG value" [BEL.R "base64-file,photo.png"] (HM.lookupDefault [] "IMG" d)
          _ -> assertFailure "expected a Vars square"
      assertBool "body kept" (not (null (Hh.rqBody rs)))
  , testCase "[Vars] sits beside other request squares" $ do
      rs <- firstRequest "POST http://localhost/x\n[Query]\nq: 1\n[Vars]\nA: b\n"
      assertBool "query" (isJustSq (Hh.sqQuery (Hh.rqSquares rs)))
      assertBool "vars" (isJustSq (Hh.sqVars (Hh.rqSquares rs)))
  , testCase "[Vars] names are definitions for the LSP index" $ do
      r <- Hh.analyze (Hh.Snippet "POST http://localhost/x\n[Vars]\nIMG: base64-file,a.png\n")
      case r of
          Left err -> assertFailure err
          Right s -> assertBool "IMG indexed" ("IMG" `elem` map fst (Hh.ixCaptures (Hh.index s)))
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
    firstRequest src = do
        tokens <- scanTokens src
        res <- runExceptT (Hh.parse tokens)
        case res of
            Right s -> case Hh.callItems s of
                (ci : _) -> pure (Hh.ciRequestSpec ci)
                [] -> assertFailure "no call items" >> fail "unreachable"
            Left (err, _) -> assertFailure ("Failed to parse: " ++ err) >> fail "unreachable"

-- | The URL and body of the only call item in a script.
onlyRequest :: String -> IO (Hh.LexedUrl, String)
onlyRequest input = do
    tokens <- scanTokens input
    res <- runExceptT (Hh.parse tokens)
    case res of
        Right sc | [ci] <- Hh.callItems sc ->
            let rs = Hh.ciRequestSpec ci in pure (Hh.rqUrl rs, Hh.rqBody rs)
        Right sc -> assertFailure ("expected one call item, got " ++ show (length (Hh.callItems sc)))
        Left (e, _) -> assertFailure e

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

-- | Names and dependencies of a script's call items, or the parse error.
itemNames :: String -> IO (Either String [(String, [String])])
itemNames input = do
    tokens <- scanTokens input
    res <- runExceptT (Hh.parse tokens)
    pure $ case res of
        Right sc -> Right [ (Hh.ciName ci, Hh.ciDeps ci) | ci <- Hh.callItems sc ]
        Left (e, _) -> Left e

-- | The start of the first diagnostic, when the script doesn't parse.
diagnosticAt :: String -> IO (Maybe (Int, Int), String)
diagnosticAt input = do
    r <- Hh.parseWithDiagnostics input
    pure $ case r of
        Left (d : _) -> let Hh.SrcSpan p _ = Hh.diagSpan d in (Just p, Hh.diagMessage d)
        _ -> (Nothing, "")

testScanner_itemNames :: TestTree
testScanner_itemNames = testGroup "item names and dependencies"
  [ testCase "a name on the line above its request" $ do
      r <- itemNames "\"post\"\nPOST http://x/a\nHTTP 201\n\n\"post\" then \"read\"\nGET http://x/b\n"
      assertEqual "items" (Right [("post", []), ("read", ["post"])]) r

  , testCase "a name on the same line as its request" $ do
      r <- itemNames "\"a\" GET http://x/a\n"
      assertEqual "items" (Right [("a", [])]) r

  , testCase "blank lines and comments between a name and its request" $ do
      r <- itemNames "\"a\"\n\n# about a\nGET http://x/a\n"
      assertEqual "items" (Right [("a", [])]) r

  , testCase "several dependencies" $ do
      r <- itemNames "\"a\"\nGET http://x/a\n\n\"b\"\nGET http://x/b\n\n\"a\" \"b\" then \"c\"\nGET http://x/c\n"
      assertEqual "items" (Right [("a", []), ("b", []), ("c", ["a", "b"])]) r

  , testCase "named and unnamed items mix" $ do
      r <- itemNames "GET http://x/a\n\n\"b\"\nGET http://x/b\n"
      assertEqual "items" (Right [("", []), ("b", [])]) r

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
