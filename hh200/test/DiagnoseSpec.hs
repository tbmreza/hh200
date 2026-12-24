{-# LANGUAGE OverloadedStrings #-}

-- | What a script that doesn't compile prints, and that it exits with status 2
-- before anything is sent.
module DiagnoseSpec (spec) where

import           Control.Exception (bracket, try)
import           Control.Monad (forM_)
import           Data.List (isInfixOf)
import           Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as TIO
import qualified Network.Socket as N
import           System.Directory (getTemporaryDirectory, removeFile)
import           System.Exit (ExitCode (..))
import           System.IO (hClose, openTempFile)
import           System.Timeout (timeout)
import           Test.Tasty
import           Test.Tasty.HUnit

import           Hh200.Cli (Args (..), go, mkArgs)
import           Hh200.Scanner (parseWithDiagnostics, renderDiagnostic)

spec :: TestTree
spec = testGroup "Compiler errors"
    [ testGroup "the whole message" (map whole wholeCases)
    , testGroup "the position and message" (map brief briefCases)
    , testCase "a tab counts to the next multiple of 8, as in the excerpt" $
        shown "GET http://x/\n\tX-A 1" >>= (@?= Text.intercalate "\n"
            [ "<call>:2:13: error: expected ':' after the header name"
            , "  2 |         X-A 1"
            , "    |             ^"
            , headerHint ])
    , testCase "a long line is cut around the error" $ do
        out <- shown ("POST http://x/\n{\"a\": \"" <> Text.replicate 300 "x" <> "\"}}")
        case Text.lines out of
            (_ : code : caret : _) -> do
                assertBool (show code) (Text.length code < 120 && "..." `Text.isInfixOf` code)
                Text.index code (Text.length caret - 1) @?= '}'
            _ -> assertFailure (Text.unpack out)
    , testCase "no message shows a token name" $
        forM_ (map (\(s, _) -> s) wholeCases ++ map (\(s, _, _) -> s) briefCases) $ \src -> do
            out <- Text.unpack <$> shown src
            forM_ ["IDENTIFIER", "LIST_CLS", "LIST_OPN", "KW_", "RHS", "SEP", "BRACE_"] $ \name ->
                assertBool out (not (name `isInfixOf` out))
    , testCase "exits with 2 and sends nothing, from --call and from a file" $
        withListener $ \port accepted -> do
            let url = "http://127.0.0.1:" <> show port <> "/"
                bad = [ "GET " <> url <> "\nX-A 1", "GET " <> url <> "\nHTTP 2000", "POST " <> url <> "\n{\"a\": 1" ]
            forM_ bad $ \src -> do
                r <- try (go mkArgs { call = True, source = Just src })
                assertEqual src (Left (ExitFailure 2)) r
                withScript src $ \path -> do
                    r' <- try (go mkArgs { source = Just path })
                    assertEqual src (Left (ExitFailure 2)) r'
            contacted <- timeout 100000 accepted
            assertEqual "connections" Nothing contacted
    , testCase "a missing file still exits with 1" $ do
        r <- try (go mkArgs { source = Just "no-such-file.hhs" })
        assertEqual "exit status" (Left (ExitFailure 1)) r
    ]

headerHint :: Text
headerHint = "  hint: headers are written 'Name: value'; a text body goes between backticks"

-- | A script and exactly what it prints.
wholeCases :: [(Text, [Text])]
wholeCases =
    [ ( "GET http://x/\nContent-Type application/json"
      , [ "<call>:2:14: error: expected ':' after the header name"
        , "  2 | Content-Type application/json"
        , "    |              ^"
        , headerHint ] )
    , ( "POST http://x/\n[Form]\nid: 1\nuser name: ann b"
      , [ "<call>:4:1: error: 'user name' can't be a name in [Form]: it has a space"
        , "  4 | user name: ann b"
        , "    | ^"
        , "  hint: in place of [Form], send the header Content-Type: application/x-www-form-urlencoded and the body `user%20name=ann%20b`, with '&' between fields" ] )
    , ( "GET http://x/\n[Query]\n{{K}}[a]: {{X}} b"
      , [ "<call>:3:1: error: '{{K}}[a]' can't be a name in [Query]: it has '{'"
        , "  3 | {{K}}[a]: {{X}} b"
        , "    | ^"
        , "  hint: put it in the URL, as in ?{{K}}%5Ba%5D={{X}}%20b" ] )
    , ( "GET http://x/\n[Query]\n\"q\": 1"
      , [ "<call>:3:1: error: '\"q\"' can't be a name in [Query]: names aren't quoted"
        , "  3 | \"q\": 1"
        , "    | ^"
        , "  hint: write q: 1" ] )
    , ( "GET http://x/\n[Form]\nq=1"
      , [ "<call>:3:2: error: expected ':' after the name"
        , "  3 | q=1"
        , "    |  ^"
        , "  hint: entries are written 'name: value'" ] )
    , ( "GET 127.0.0.1:9999/a"
      , [ "<call>:1:5: error: a URL starts with http:// or https://"
        , "  1 | GET 127.0.0.1:9999/a"
        , "    |     ^"
        , "  hint: write GET http://127.0.0.1:9999/a" ] )
    , ( "GTE http://x/a"
      , [ "<call>:1:1: error: unknown method 'GTE'"
        , "  1 | GTE http://x/a"
        , "    | ^"
        , "  hint: did you mean GET? methods are GET, POST, PUT, PATCH, DELETE, HEAD, OPTIONS, TRACE, CONNECT" ] )
    , ( "GET http://x/\n[Options]\nlocation: false"
      , [ "<call>:2:1: error: unknown section [Options]"
        , "  2 | [Options]"
        , "    | ^"
        , "  hint: a request has [Configs], [Query], [Form], [MultipartFormData], [Cookies], [Vars]; a response has [Captures], [Asserts]" ] )
    , ( "GET http://x/\n[BasicAuth]\nme: pw"
      , [ "<call>:2:1: error: unknown section [BasicAuth]"
        , "  2 | [BasicAuth]"
        , "    | ^"
        , "  hint: there is no section for it yet; send the header 'Authorization: Basic BASE64'" ] )
    , ( "GET http://x/\n[QueryStringParams]\nq: 1"
      , [ "<call>:2:1: error: unknown section [QueryStringParams]"
        , "  2 | [QueryStringParams]"
        , "    | ^"
        , "  hint: did you mean [Query]?" ] )
    , ( "POST http://x/\n{\"a\": 1"
      , [ "<call>:2:1: error: this '{' is never closed"
        , "  2 | {\"a\": 1"
        , "    | ^"
        , "  hint: every '{' needs a matching '}', and every '\"' a closing one" ] )
    , ( "curl -s -X POST 'http://x/a' -d x"
      , [ "<call>:1:1: error: this is a curl command, not an hh200 script"
        , "  1 | curl -s -X POST 'http://x/a' -d x"
        , "    | ^"
        , "  hint: write 'METHOD URL', with headers on the lines below; `hh200 --curl FILE --emit-hhs` translates a curl command" ] )
    , ( "GET http://x/\nHTTP 2000"
      , [ "<call>:2:6: error: not a status code"
        , "  2 | HTTP 2000"
        , "    |      ^"
        , "  hint: a status code has three digits: HTTP 200, or HTTP 200 201 to accept either" ] )
    , ( "GET http://x/a b"
      , [ "<call>:1:16: error: unexpected \"b\" after the URL"
        , "  1 | GET http://x/a b"
        , "    |                ^"
        , "  hint: write a space in a URL as %20, and headers on their own lines" ] )
    , ( ""
      , [ "<call>:1:1: error: the script has no request"
        , "  hint: a script is 'METHOD URL', then headers, [Sections] and a body, then 'HTTP 200'" ] )
    ]

-- | A script, where the error is, and its message.
briefCases :: [(Text, Text, Text)]
briefCases =
    [ ("GET", "1:4", "GET needs a URL")
    , ("GET /a", "1:5", "the URL has no host")
    , ("GET 'http://x/a'", "1:5", "a URL isn't quoted")
    , ("GET {BASE}/a", "1:5", "this isn't a template")
    , ("GET http://x/a HTTP/1.1", "1:20", "the HTTP version isn't written")
    , ("GET http://x/\nHTTP 200\n\nDELTE http://x/b", "4:1", "unknown method 'DELTE'")
    , ("GET http://x/\nReferer http://x/", "2:9", "expected ':' after the header name")
    , ("GET http://x/\nHTTP *", "2:6", "expected a status code after HTTP")
    , ("GET http://x/\nHTTP", "2:5", "expected a status code after HTTP")
    , ("GET http://x/\nHTTP 200 OK", "2:10", "unexpected \"OK\" after the status code")
    , ("GET http://x/\nHTTP 404 Not Found", "2:10", "unexpected \"Not\" after the status code")
    , ("GET http://x/\nHTTP 200\n[Query]\nq: 1", "3:1", "[Query] belongs to the request")
    , ("POST http://x/\n{\"a\":1}\n[Query]\nq: 1", "3:1", "[Query] comes after the body")
    , ("GET http://x/\n[Query]\nHTTP 200", "2:1", "[Query] has no entries")
    , ("GET http://x/\n[Query]\n", "2:1", "[Query] has no entries")
    , ("POST http://x/\n[1, 2]", "2:1", "a JSON array body needs backticks around it")
    , ("POST http://x/\n{\"a\":1}}", "2:8", "this '}' has no matching '{'")
    , ("GET http://x/\nHTTP 200\n[Asserts]\njsonpath \"$.id\" == 5", "4:1", "an assert line starts with '>'")
    , ("GET http://x/\n[Configs]\nlocation: true", "3:1", "unknown setting \"location\"")
    , ("GET http://x/\n[MultipartFormData]\na b: 1", "3:1", "'a b' can't be a name in [MultipartFormData]: it has a space")
    -- Only one of them could be sent.
    , ("POST http://x/\n[Form]\na: 1\n{\"b\": 2}", "4:1", "this body and [Form] can't both be sent")
    , ("POST http://x/\n[MultipartFormData]\na: 1\n`b`", "4:1", "this body and [MultipartFormData] can't both be sent")
    , ("POST http://x/\n[Form]\na: 1\n[MultipartFormData]\nb: 1", "4:1", "[MultipartFormData] and [Form] can't both be the body")
    , ("POST http://x/\n[Form]\na: 1\n[Query]\nq: 1\n[FormParams]\nb: 1", "6:1", "[Form] is given twice")
    , ("GET http://x/\n[Query]\na: 1\n[Query]\nb: 1", "4:1", "[Query] is given twice")
    , ("GET http://x/\nHTTP 200\n[Asserts]\n>1 == 1\n[Asserts]\n>1 == 2", "5:1", "[Asserts] is given twice")
    , ("GET http://x/\n[Vars]\noptions: 1", "3:1", "'options' can't be a name in [Vars]: that word is reserved")
    , ("GET http://x/\n[Vars]\nok: 1\nHTTP: 1", "4:1", "'HTTP' can't be a name in [Vars]: that word is reserved")
    , ("GET http://x/\n[Vars]\n1st: 1", "3:1", "'1st' can't be a name in [Vars]: it starts with '1'")
    , ("GET http://x/\n[Form]\nto=https://a.example", "3:3", "expected ':' after the name")
    , ("GET http://x/\n[Form]\nid: 1\n[Vars]\na.b: 1", "5:1", "'a.b' can't be a name in [Vars]: it has '.'")
    , ("GET http://x/\n[Cookies]\na.b: 1", "3:1", "'a.b' can't be a name in [Cookies]: it has '.'")
    , ("GET http://x/\n[Form]\nid: 1\nHTTP 200\nX.Y: 1", "5:2", "expected ':' after the header name")
    , ("GET http:/x/a", "1:5", "a URL starts with http:// or https://")
    , ("GET http://x/\n[Configs]\ntimeout: 60", "3:10", "not a duration")
    , ("GET http://x/\n[Configs]\ntimeout: 0s", "3:10", "not a duration")
    , ("GET http://x/\n[Configs]\ntimeout: 99999999999999999999m", "3:10", "not a duration")
    , ("GET http://x/\n[Configs]\nevents: 0", "3:9", "not a number of events")
    , ("GET http://x/\n[Configs]\ntimeout: 5s\nevents: 3s", "4:9", "not a number of events")
    , ("GET http://x/\n[Configs]\nevents\ntimeout: 5s", "3:1", "events needs a value")
    , ("GET http://x/\n[Configs]\ntimeout\nHTTP 200", "3:1", "timeout needs a value")
    , ("\"a\"\n", "1:4", "this name has no request")
    -- The lexer fails on line 3, but line 2 is the first mistake.
    , ("GET http://x/\nX-A 1\n&", "2:5", "expected ':' after the header name")
    ]

whole :: (Text, [Text]) -> TestTree
whole (src, expected) = testCase (show src) $ shown src >>= (@?= Text.intercalate "\n" expected)

brief :: (Text, Text, Text) -> TestTree
brief (src, at, message) = testCase (show src) $ do
    out <- shown src
    Text.takeWhile (/= '\n') out @?= "<call>:" <> at <> ": error: " <> message

shown :: Text -> IO Text
shown src = parseWithDiagnostics src >>= either
    (pure . Text.intercalate "\n" . map (renderDiagnostic "<call>" src))
    (const (assertFailure ("compiled: " ++ show src)))

withScript :: String -> (FilePath -> IO a) -> IO a
withScript src k = do
    tmp <- getTemporaryDirectory
    bracket (openTempFile tmp "bad.hhs") (removeFile . fst) $ \(path, h) -> do
        TIO.hPutStr h (Text.pack src)
        hClose h
        k path

-- | A listening port, and an action that waits for a connection to it.
withListener :: (N.PortNumber -> IO () -> IO a) -> IO a
withListener k = bracket (N.socket N.AF_INET N.Stream N.defaultProtocol) N.close $ \sock -> do
    N.bind sock (N.SockAddrInet 0 (N.tupleToHostAddress (127, 0, 0, 1)))
    N.listen sock 5
    port <- N.socketPort sock
    k port (N.accept sock >>= N.close . fst)
