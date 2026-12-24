{-# LANGUAGE OverloadedStrings #-}

-- | What goes on the wire, against what the script or curl command says: the
-- method, target, headers (repeats included) and body of every request.
--
-- Expected requests are written out by hand, or for @--curl@ copied from what
-- curl 8.24 sends, never taken from hh200's own rendering. A test names only
-- what hh200 should send; anything extra fails it, except the headers in
-- 'unasked'.
module WireSpec (spec) where

import qualified Data.Aeson as Aeson
import           Control.Concurrent.MVar (modifyMVar_, newMVar, readMVar)
import           Control.Exception (bracket)
import           Control.Monad (void)
import           Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as BL
import qualified Data.CaseInsensitive as CI
import qualified Data.HashMap.Strict as HM
import           Data.Foldable (fold)
import           Data.List (sort)
import           Data.Text (Text)
import qualified Data.Text as Text
import           Network.HTTP.Types.Status (mkStatus, status200)
import qualified Network.Wai as Wai
import           Network.Wai.Handler.Warp (testWithApplication)
import           System.Directory (createDirectory, getTemporaryDirectory, removeDirectoryRecursive, removeFile)
import           System.FilePath ((</>))
import           System.IO (hClose, openTempFile)
import           Test.Tasty
import           Test.Tasty.HUnit

import           Hh200.Curl (curlToScript, emitHhs)
import           Hh200.Inputs (RunInputs (..), defaultRunInputs)
import           Hh200.Runner (fetchBody)
import           Hh200.Scanner (analyze, replaceStr)
import           Hh200.Types (Script (..), diagMessage, snippet)

-- | Method, target, headers with lowercase names, body.
data Sent = Sent ByteString ByteString [(ByteString, ByteString)] Body
    deriving (Eq, Show)

data Body
    = Raw ByteString
    | Parts [(ByteString, Maybe ByteString, Maybe ByteString, ByteString)]
      -- ^ name, file name, type and content; the boundary shows as @B@
    deriving (Eq, Show)

-- | A script, with @BASE@ for the server and @DIR@ for a folder that holds
-- note.txt and bin.dat, and the requests it sends.
sends :: String -> [Sent] -> TestTree
sends = sendsWith []

sendsWith :: [(Text, Text)] -> String -> [Sent] -> TestTree
sendsWith vars src expected = testCase (show src) $ do
    got <- recorded vars src (\s -> analyze (snippet (Text.pack s)) >>= either (assertFailure . Text.unpack) pure)
    got @?= map sorted expected

-- | A curl command sends this, and so does its @--emit-hhs@ translation, if
-- .hhs can hold it.
curlSends :: String -> Sent -> TestTree
curlSends args expected = testCase (show ("curl " ++ args)) $ do
    direct <- recorded [] src (fmap fst . lowered)
    direct @?= [sorted expected]
    translated <- recorded [] src $ \s -> do
        (script, _) <- lowered s
        case mapM emitHhs (callItems script) of
            Left _ -> pure script
            Right hhs -> analyze (snippet (Text.concat hhs)) >>= either (assertFailure . Text.unpack) pure
    translated @?= [sorted expected]
  where
    src = "curl " ++ args ++ "\n"
    lowered = either (assertFailure . Text.unpack . diagMessage) pure . curlToScript . Text.pack

recorded :: [(Text, Text)] -> String -> (String -> IO Script) -> IO [Sent]
recorded vars src compile = withTempDir $ \dir -> do
    BS.writeFile (dir </> "note.txt") noteFile
    BS.writeFile (dir </> "bin.dat") binFile
    log' <- newMVar []
    let app req respond = do
            body <- BL.toStrict <$> Wai.strictRequestBody req
            modifyMVar_ log' (pure . (sentOf req body :))
            let (status, location) = case B8.stripPrefix "/redir/" (Wai.rawPathInfo req) of
                    Just code -> (mkStatus (maybe 500 fst (B8.readInt code)) "R", [("Location", "/final")])
                    Nothing -> (status200, [])
            respond (Wai.responseLBS status (("Content-Type", "application/json") : location) reply)
    testWithApplication (pure app) $ \port -> do
        let base = "http://127.0.0.1:" ++ show port
            inputs = defaultRunInputs { riVars = HM.fromList [ (k, Aeson.String (Text.replace "BASE" (Text.pack base) v)) | (k, v) <- vars ] }
        script <- compile (replaceStr "DIR" dir (replaceStr "BASE" base src))
        void (fetchBody inputs script)
    reverse <$> readMVar log'
  where
    reply = "{\"id\":5,\"s\":\"a b&c\",\"t\":\"q\\\"\\\\\",\"o\":{\"k\":[1,2]},\"u\":\"\195\169\"}"

withTempDir :: (FilePath -> IO a) -> IO a
withTempDir = bracket create removeDirectoryRecursive
  where
    create = do
        (path, handle) <- flip openTempFile "hh200-wire" =<< getTemporaryDirectory
        hClose handle >> removeFile path >> createDirectory path
        pure path

-- | A request as warp got it. Headers hh200 adds unasked are left out, unless
-- the value isn't the one it always sends.
sentOf :: Wai.Request -> ByteString -> Sent
sentOf req body = sorted $ Sent (Wai.requestMethod req) (Wai.rawPathInfo req <> Wai.rawQueryString req)
    [ (k, if isParts then fst (BS.breakSubstring boundary v) <> "B" else v)
    | (k, v) <- headers, let isParts = k == "content-type" && not (BS.null boundary), not (unasked k v) ]
    (if BS.null boundary then Raw body else Parts (partsOf boundary body))
  where
    headers = [ (CI.foldedCase k, v) | (k, v) <- Wai.requestHeaders req ]
    boundary = BS.concat [ BS.drop 9 (snd (BS.breakSubstring "boundary=" v)) | ("content-type", v) <- headers ]

unasked :: ByteString -> ByteString -> Bool
unasked k v = k == "content-length" || (k == "accept-encoding" && v == "gzip") || (k == "host" && "127.0.0.1:" `BS.isPrefixOf` v)

partsOf :: ByteString -> ByteString -> [(ByteString, Maybe ByteString, Maybe ByteString, ByteString)]
partsOf boundary body = [ part (BS.drop 2 p) | p <- drop 1 (splitOn ("--" <> boundary) body), not ("--" `BS.isPrefixOf` p) ]
  where
    part p =
        let (hs, content) = BS.breakSubstring "\r\n\r\n" p
        in (fold (quoted " name=\"" hs), quoted "filename=\"" hs, upTo "Content-Type: " hs, BS.dropEnd 2 (BS.drop 4 content))
    quoted k hs = B8.takeWhile (/= '"') <$> rest k hs
    upTo k hs = B8.takeWhile (/= '\r') <$> rest k hs
    rest k hs = let r = snd (BS.breakSubstring k hs) in if BS.null r then Nothing else Just (BS.drop (BS.length k) r)
    splitOn sep s = case BS.breakSubstring sep s of
        (a, r) | BS.null r -> [a]
               | otherwise -> a : splitOn sep (BS.drop (BS.length sep) r)

sorted :: Sent -> Sent
sorted (Sent m t hs b) = Sent m t (sort hs) b

noteFile, binFile :: ByteString
noteFile = "line1\nline2 {{N}} \"q\" \\ \195\169\n"
binFile = "\NUL\SOH\255\254PNG"

spec :: TestTree
spec = testGroup "On the wire"
    [ testGroup "Methods"
        [ sends "GET BASE/a\n"
            [ Sent "GET" "/a" [] (Raw "") ]
        , sends "GET BASE/a\n{\"a\":1}\n"
            [ Sent "GET" "/a" [("content-type", "application/json")] (Raw "{\"a\":1}") ]
        , sends "GET BASE/a\n[Form]\na: 1\n"
            [ Sent "GET" "/a" [("content-type", "application/x-www-form-urlencoded")] (Raw "a=1") ]
        , sends "GET BASE/a\n`hi`\n"
            [ Sent "GET" "/a" [("content-type", "text/plain")] (Raw "hi") ]
        , sends "POST BASE/a\n"
            [ Sent "POST" "/a" [] (Raw "") ]
        , sends "POST BASE/a\n{\"a\":1}\n"
            [ Sent "POST" "/a" [("content-type", "application/json")] (Raw "{\"a\":1}") ]
        , sends "POST BASE/a\n[Form]\na: 1\n"
            [ Sent "POST" "/a" [("content-type", "application/x-www-form-urlencoded")] (Raw "a=1") ]
        , sends "POST BASE/a\n`hi`\n"
            [ Sent "POST" "/a" [("content-type", "text/plain")] (Raw "hi") ]
        , sends "PUT BASE/a\n"
            [ Sent "PUT" "/a" [] (Raw "") ]
        , sends "PUT BASE/a\n{\"a\":1}\n"
            [ Sent "PUT" "/a" [("content-type", "application/json")] (Raw "{\"a\":1}") ]
        , sends "PUT BASE/a\n[Form]\na: 1\n"
            [ Sent "PUT" "/a" [("content-type", "application/x-www-form-urlencoded")] (Raw "a=1") ]
        , sends "PUT BASE/a\n`hi`\n"
            [ Sent "PUT" "/a" [("content-type", "text/plain")] (Raw "hi") ]
        , sends "DELETE BASE/a\n"
            [ Sent "DELETE" "/a" [] (Raw "") ]
        , sends "DELETE BASE/a\n{\"a\":1}\n"
            [ Sent "DELETE" "/a" [("content-type", "application/json")] (Raw "{\"a\":1}") ]
        , sends "DELETE BASE/a\n[Form]\na: 1\n"
            [ Sent "DELETE" "/a" [("content-type", "application/x-www-form-urlencoded")] (Raw "a=1") ]
        , sends "DELETE BASE/a\n`hi`\n"
            [ Sent "DELETE" "/a" [("content-type", "text/plain")] (Raw "hi") ]
        , sends "PATCH BASE/a\n"
            [ Sent "PATCH" "/a" [] (Raw "") ]
        , sends "PATCH BASE/a\n{\"a\":1}\n"
            [ Sent "PATCH" "/a" [("content-type", "application/json")] (Raw "{\"a\":1}") ]
        , sends "PATCH BASE/a\n[Form]\na: 1\n"
            [ Sent "PATCH" "/a" [("content-type", "application/x-www-form-urlencoded")] (Raw "a=1") ]
        , sends "PATCH BASE/a\n`hi`\n"
            [ Sent "PATCH" "/a" [("content-type", "text/plain")] (Raw "hi") ]
        , sends "OPTIONS BASE/a\n"
            [ Sent "OPTIONS" "/a" [] (Raw "") ]
        , sends "OPTIONS BASE/a\n{\"a\":1}\n"
            [ Sent "OPTIONS" "/a" [("content-type", "application/json")] (Raw "{\"a\":1}") ]
        , sends "OPTIONS BASE/a\n[Form]\na: 1\n"
            [ Sent "OPTIONS" "/a" [("content-type", "application/x-www-form-urlencoded")] (Raw "a=1") ]
        , sends "OPTIONS BASE/a\n`hi`\n"
            [ Sent "OPTIONS" "/a" [("content-type", "text/plain")] (Raw "hi") ]
        , sends "TRACE BASE/a\n"
            [ Sent "TRACE" "/a" [] (Raw "") ]
        , sends "HEAD BASE/a\n"
            [ Sent "HEAD" "/a" [] (Raw "") ]
        , sends "HEAD BASE/a\n{\"a\":1}\n"
            [ Sent "HEAD" "/a" [("content-type", "application/json")] (Raw "{\"a\":1}") ]
        , sends "HEAD BASE/a\n[Form]\na: 1\n"
            [ Sent "HEAD" "/a" [("content-type", "application/x-www-form-urlencoded")] (Raw "a=1") ]
        , sends "HEAD BASE/a\n`hi`\n"
            [ Sent "HEAD" "/a" [("content-type", "text/plain")] (Raw "hi") ]
        , sends "post BASE/a\n"
            [ Sent "POST" "/a" [] (Raw "") ]
        , sends "BASE/a\n"
            [ Sent "GET" "/a" [] (Raw "") ]
        ]
    , testGroup "URLs"
        [ sends "GET BASE/\n"
            [ Sent "GET" "/" [] (Raw "") ]
        , sends "GET BASE/a/\n"
            [ Sent "GET" "/a/" [] (Raw "") ]
        , sends "GET BASE/a//b\n"
            [ Sent "GET" "/a//b" [] (Raw "") ]
        , sends "GET BASE/a%20b\n"
            [ Sent "GET" "/a%20b" [] (Raw "") ]
        , sends "GET BASE/a%2Fb\n"
            [ Sent "GET" "/a%2Fb" [] (Raw "") ]
        , sends "GET BASE/a?x=1&x=2\n"
            [ Sent "GET" "/a?x=1&x=2" [] (Raw "") ]
        , sends "GET BASE/a?x\n"
            [ Sent "GET" "/a?x" [] (Raw "") ]
        , sends "GET BASE/a?x=\n"
            [ Sent "GET" "/a?x=" [] (Raw "") ]
        , sends "GET BASE/a?\n"
            [ Sent "GET" "/a?" [] (Raw "") ]
        , sends "GET BASE/a?x=a+b\n"
            [ Sent "GET" "/a?x=a+b" [] (Raw "") ]
        , sends "GET BASE/a?x=%2B\n"
            [ Sent "GET" "/a?x=%2B" [] (Raw "") ]
        , sends "GET BASE/a;p=1?q=2\n"
            [ Sent "GET" "/a;p=1?q=2" [] (Raw "") ]
        , sends "GET BASE/a?u=http://h/x?y=1\n"
            [ Sent "GET" "/a?u=http://h/x?y=1" [] (Raw "") ]
        , sends "GET BASE/~u/(x)/!*'\n"
            [ Sent "GET" "/~u/(x)/!*'" [] (Raw "") ]
        , sends "GET BASE/a?a=1&&b=2\n"
            [ Sent "GET" "/a?a=1&&b=2" [] (Raw "") ]
        , sends "GET BASE/%C3%A9\n"
            [ Sent "GET" "/%C3%A9" [] (Raw "") ]
        , sends "GET BASE/a/../b\n"
            [ Sent "GET" "/a/../b" [] (Raw "") ]
        , sends "GET BASE/a/./b\n"
            [ Sent "GET" "/a/./b" [] (Raw "") ]
        , sends "GET BASE/a?x=a%26b\n"
            [ Sent "GET" "/a?x=a%26b" [] (Raw "") ]
        , sends "GET BASE/a?q=$x,@:\n"
            [ Sent "GET" "/a?q=$x,@:" [] (Raw "") ]
        , sends "GET BASE\n"
            [ Sent "GET" "/" [] (Raw "") ]
        , sends "GET BASE/a#frag\n"
            [ Sent "GET" "/a" [] (Raw "") ]
        , sends "GET BASE/\233?q=\233\n"
            [ Sent "GET" "/%C3%A9?q=%C3%A9" [] (Raw "") ]
        , sendsWith [("N", "7")] "GET BASE/a/{{N}}?q={{N}}\n"
            [ Sent "GET" "/a/7?q=7" [] (Raw "") ]
        , sendsWith [("B", "BASE")] "GET {{B}}/a\n"
            [ Sent "GET" "/a" [] (Raw "") ]
        , sends "GET BASE/{{N}}\n[Vars]\nN: x\n"
            [ Sent "GET" "/x" [] (Raw "") ]
        , sendsWith [("N", "e")] "GET BASE/{{N}}\n"
            [ Sent "GET" "/e" [] (Raw "") ]
        , sends "GET BASE/a\nAuthorization: Basic bWU6cHc=\n"
            [ Sent "GET" "/a" [("authorization", "Basic bWU6cHc=")] (Raw "") ]
        ]
    , testGroup "Headers"
        [ sends "GET BASE/a\nX-A: 1\n"
            [ Sent "GET" "/a" [("x-a", "1")] (Raw "") ]
        , sends "GET BASE/a\nX-A: 2\n"
            [ Sent "GET" "/a" [("x-a", "2")] (Raw "") ]
        , sends "GET BASE/a\nX-Q: \"q\"\n"
            [ Sent "GET" "/a" [("x-q", "\"q\"")] (Raw "") ]
        , sends "GET BASE/a\nX-C: a: b, c\n"
            [ Sent "GET" "/a" [("x-c", "a: b, c")] (Raw "") ]
        , sends "GET BASE/a\nX-H: #no\n"
            [ Sent "GET" "/a" [("x-h", "#no")] (Raw "") ]
        , sends "GET BASE/a\nX-S: a  b\n"
            [ Sent "GET" "/a" [("x-s", "a  b")] (Raw "") ]
        , sends "GET BASE/a\nAccept: application/json\n"
            [ Sent "GET" "/a" [("accept", "application/json")] (Raw "") ]
        , sends "GET BASE/a\nUser-Agent: me/1\n"
            [ Sent "GET" "/a" [("user-agent", "me/1")] (Raw "") ]
        , sends "GET BASE/a\nAccept-Encoding: identity\n"
            [ Sent "GET" "/a" [("accept-encoding", "identity")] (Raw "") ]
        , sends "GET BASE/a\nX-B: {x}\n"
            [ Sent "GET" "/a" [("x-b", "{x}")] (Raw "") ]
        , sends "GET BASE/a\nX-D: $HOME `x`\n"
            [ Sent "GET" "/a" [("x-d", "$HOME `x`")] (Raw "") ]
        , sends "GET BASE/a\nX-E: a\\b\n"
            [ Sent "GET" "/a" [("x-e", "a\\b")] (Raw "") ]
        , sends "GET BASE/a\nReferer: https://a/b?c#d\n"
            [ Sent "GET" "/a" [("referer", "https://a/b?c#d")] (Raw "") ]
        , sends "GET BASE/a\nX-P: 100%\n"
            [ Sent "GET" "/a" [("x-p", "100%")] (Raw "") ]
        , sends "GET BASE/a\nX_U: 1\n"
            [ Sent "GET" "/a" [("x_u", "1")] (Raw "") ]
        , sends "GET BASE/a\nIf-None-Match: \"abc\"\n"
            [ Sent "GET" "/a" [("if-none-match", "\"abc\"")] (Raw "") ]
        , sends "GET BASE/a\nCookie: a=1; b=2\n"
            [ Sent "GET" "/a" [("cookie", "a=1; b=2")] (Raw "") ]
        , sends "GET BASE/a\nAuthorization: Bearer t.o-k==\n"
            [ Sent "GET" "/a" [("authorization", "Bearer t.o-k==")] (Raw "") ]
        , sends "GET BASE/a\nHost: other.example\n"
            [ Sent "GET" "/a" [("host", "other.example")] (Raw "") ]
        , sends "GET BASE/a\nConnection: close\n"
            [ Sent "GET" "/a" [("connection", "close")] (Raw "") ]
        , sends "GET BASE/a\nX-Url: http://x/\n"
            [ Sent "GET" "/a" [("x-url", "http://x/")] (Raw "") ]
        , sends "GET BASE/a\nDate: Tue, 01 Jan 2030 00:00:00 GMT\n"
            [ Sent "GET" "/a" [("date", "Tue, 01 Jan 2030 00:00:00 GMT")] (Raw "") ]
        , sends "GET BASE/a\nX-A: 1\nX-B: 2\nX-A: 3\n"
            [ Sent "GET" "/a" [("x-a", "1"), ("x-a", "3"), ("x-b", "2")] (Raw "") ]
        , sends "GET BASE/a\nX-A: \233\n"
            [ Sent "GET" "/a" [("x-a", "\195\169")] (Raw "") ]
        , sends "GET BASE/a\nX-A:\n"
            [ Sent "GET" "/a" [("x-a", "")] (Raw "") ]
        , sendsWith [("N", "7")] "GET BASE/a\nX-A: p {{N}} s\n"
            [ Sent "GET" "/a" [("x-a", "p 7 s")] (Raw "") ]
        , sends "GET BASE/a\nX-A: v  \n"
            [ Sent "GET" "/a" [("x-a", "v")] (Raw "") ]
        , sends "GET BASE/a\nX-A: \\{{N}}\n"
            [ Sent "GET" "/a" [("x-a", "{{N}}")] (Raw "") ]
        , sends "GET BASE/a\nX-A: C:\\d\n"
            [ Sent "GET" "/a" [("x-a", "C:\\d")] (Raw "") ]
        , sends "POST BASE/a\ncontent-type: text/xml\n`x`\n"
            [ Sent "POST" "/a" [("content-type", "text/xml")] (Raw "x") ]
        , sends "POST BASE/a\nContent-Type: application/json\n"
            [ Sent "POST" "/a" [("content-type", "application/json")] (Raw "") ]
        ]
    , testGroup "JSON bodies"
        [ sends "POST BASE/a\nContent-Type: application/vnd.api+json\n{\"a\":1}\n"
            [ Sent "POST" "/a" [("content-type", "application/vnd.api+json")] (Raw "{\"a\":1}") ]
        , sends "POST BASE/a\nContent-Type: application/json; charset=utf-8\n{\"a\":1}\n"
            [ Sent "POST" "/a" [("content-type", "application/json; charset=utf-8")] (Raw "{\"a\":1}") ]
        , sends "POST BASE/a\nContent-Type: text/xml\n{\"a\":1}\n"
            [ Sent "POST" "/a" [("content-type", "text/xml")] (Raw "{\"a\":1}") ]
        , sends "POST BASE/a\n{}\n"
            [ Sent "POST" "/a" [("content-type", "application/json")] (Raw "{}") ]
        , sends "POST BASE/a\n{ \"a\" : 1.0,\n  \"b\": [1, 2],\n\n  \"c\": \"\233\\u00e9 \\\"q\\\" } {\"\n}\n"
            [ Sent "POST" "/a" [("content-type", "application/json")] (Raw "{ \"a\" : 1.0,\n  \"b\": [1, 2],\n\n  \"c\": \"\195\169\\u00e9 \\\"q\\\" } {\"\n}") ]
        , sends "POST BASE/a\n{\"n\": 12345678901234567890, \"f\": 1.10}\n"
            [ Sent "POST" "/a" [("content-type", "application/json")] (Raw "{\"n\": 12345678901234567890, \"f\": 1.10}") ]
        , sends "POST BASE/a\n{\"a\": \"# not a comment\"}\n"
            [ Sent "POST" "/a" [("content-type", "application/json")] (Raw "{\"a\": \"# not a comment\"}") ]
        , sends "POST BASE/a\n{\"a\": \"http://x\"}\n"
            [ Sent "POST" "/a" [("content-type", "application/json")] (Raw "{\"a\": \"http://x\"}") ]
        , sends "POST BASE/a\n{\"a\": \"x\\\\\"}\n"
            [ Sent "POST" "/a" [("content-type", "application/json")] (Raw "{\"a\": \"x\\\\\"}") ]
        , sends "POST BASE/a\n{\"b\":1,\"a\":2,\"b\":3}\n"
            [ Sent "POST" "/a" [("content-type", "application/json")] (Raw "{\"b\":1,\"a\":2,\"b\":3}") ]
        , sendsWith [("N", "7")] "POST BASE/a\n{\"a\": \"{{N}}\", \"b\": {{N}}}\n"
            [ Sent "POST" "/a" [("content-type", "application/json")] (Raw "{\"a\": \"7\", \"b\": \"7\"}") ]
        , sendsWith [("N", "q\"\\ \n")] "POST BASE/a\n{\"a\": \"{{N}}\"}\n"
            [ Sent "POST" "/a" [("content-type", "application/json")] (Raw "{\"a\": \"q\\\"\\\\ \\n\"}") ]
        , sends "POST BASE/a\n{\"a\": \"\\{{N}}\"}\n"
            [ Sent "POST" "/a" [("content-type", "application/json")] (Raw "{\"a\": \"{{N}}\"}") ]
        , sends "POST BASE/a\n{\"a\": \"}}{\"}\n"
            [ Sent "POST" "/a" [("content-type", "application/json")] (Raw "{\"a\": \"}}{\"}") ]
        , sends "POST BASE/a\n{\"a\": {\"b\": {\"c\": {}}}}\n"
            [ Sent "POST" "/a" [("content-type", "application/json")] (Raw "{\"a\": {\"b\": {\"c\": {}}}}") ]
        , sends "POST BASE/a\nX-A: 1\n\n\n{\"a\":1}\n"
            [ Sent "POST" "/a" [("content-type", "application/json"), ("x-a", "1")] (Raw "{\"a\":1}") ]
        ]
    , testGroup "Text bodies"
        [ sends "POST BASE/a\nContent-Type: application/vnd.api+json\n`<a/>`\n"
            [ Sent "POST" "/a" [("content-type", "application/vnd.api+json")] (Raw "<a/>") ]
        , sends "POST BASE/a\nContent-Type: application/json; charset=utf-8\n`<a/>`\n"
            [ Sent "POST" "/a" [("content-type", "application/json; charset=utf-8")] (Raw "<a/>") ]
        , sends "POST BASE/a\nContent-Type: text/xml\n`<a/>`\n"
            [ Sent "POST" "/a" [("content-type", "text/xml")] (Raw "<a/>") ]
        , sends "POST BASE/a\n`a=1&b=2`\n"
            [ Sent "POST" "/a" [("content-type", "text/plain")] (Raw "a=1&b=2") ]
        , sends "POST BASE/a\n`[1, 2]`\n"
            [ Sent "POST" "/a" [("content-type", "application/json")] (Raw "[1, 2]") ]
        , sends "POST BASE/a\n` x `\n"
            [ Sent "POST" "/a" [("content-type", "text/plain")] (Raw " x ") ]
        , sends "POST BASE/a\n```\nx\n\n  y # z\n```\n"
            [ Sent "POST" "/a" [("content-type", "text/plain")] (Raw "x\n\n  y # z\n") ]
        , sends "POST BASE/a\n```\n{\"a\": 1}\n```\n"
            [ Sent "POST" "/a" [("content-type", "application/json")] (Raw "{\"a\": 1}\n") ]
        , sends "POST BASE/a\n`\"s\"`\n"
            [ Sent "POST" "/a" [("content-type", "text/plain")] (Raw "\"s\"") ]
        , sends "POST BASE/a\n`\233`\n"
            [ Sent "POST" "/a" [("content-type", "text/plain")] (Raw "\195\169") ]
        , sendsWith [("N", "a b")] "POST BASE/a\n`{{N}}`\n"
            [ Sent "POST" "/a" [("content-type", "text/plain")] (Raw "a b") ]
        , sendsWith [("N", "\"")] "POST BASE/a\n`x{{N}}y`\n"
            [ Sent "POST" "/a" [("content-type", "text/plain")] (Raw "x\"y") ]
        , sends "POST BASE/a\n`\\{{N}}`\n"
            [ Sent "POST" "/a" [("content-type", "text/plain")] (Raw "{{N}}") ]
        , sends "POST BASE/a\n`a\\b`\n"
            [ Sent "POST" "/a" [("content-type", "text/plain")] (Raw "a\\b") ]
        , sendsWith [("N", "v")] "POST BASE/a\n```\n{{N}}\n```\n"
            [ Sent "POST" "/a" [("content-type", "text/plain")] (Raw "v\n") ]
        , sends "POST BASE/a\n`5`\n"
            [ Sent "POST" "/a" [("content-type", "text/plain")] (Raw "5") ]
        , sends "POST BASE/a\n`true`\n"
            [ Sent "POST" "/a" [("content-type", "text/plain")] (Raw "true") ]
        , sends "POST BASE/a\n[Vars]\nB: file,DIR/note.txt\n{{B}}\n"
            [ Sent "POST" "/a" [("content-type", "text/plain")] (Raw noteFile) ]
        , sends "POST BASE/a\n``\n"
            [ Sent "POST" "/a" [] (Raw "") ]
        ]
    , testGroup "[Form]"
        [ sends "POST BASE/a\nContent-Type: application/x-www-form-urlencoded; charset=UTF-8\n[Form]\na: 1\n"
            [ Sent "POST" "/a" [("content-type", "application/x-www-form-urlencoded; charset=UTF-8")] (Raw "a=1") ]
        , sends "POST BASE/a\n[Form]\na: 1\nb: x y\n"
            [ Sent "POST" "/a" [("content-type", "application/x-www-form-urlencoded")] (Raw "a=1&b=x%20y") ]
        , sends "POST BASE/a\n[Form]\na: \233&=+#%\n"
            [ Sent "POST" "/a" [("content-type", "application/x-www-form-urlencoded")] (Raw "a=%C3%A9%26%3D%2B%23%25") ]
        , sends "POST BASE/a\n[Form]\na:\n"
            [ Sent "POST" "/a" [("content-type", "application/x-www-form-urlencoded")] (Raw "a=") ]
        , sends "POST BASE/a\n[Form]\na: \"q\"\n"
            [ Sent "POST" "/a" [("content-type", "application/x-www-form-urlencoded")] (Raw "a=%22q%22") ]
        , sends "POST BASE/a\n[Form]\na: 007\nb: true\nc: null\nd: 12345678901234567890\ne: 1.0\n"
            [ Sent "POST" "/a" [("content-type", "application/x-www-form-urlencoded")] (Raw "a=007&b=true&c=null&d=12345678901234567890&e=1.0") ]
        , sendsWith [("N", "0010")] "POST BASE/a\n[Form]\na: {{N}}\n"
            [ Sent "POST" "/a" [("content-type", "application/x-www-form-urlencoded")] (Raw "a=0010") ]
        , sends "POST BASE/a\n[Form]\na: `x`\n"
            [ Sent "POST" "/a" [("content-type", "application/x-www-form-urlencoded")] (Raw "a=%60x%60") ]
        , sends "POST BASE/a\n[Form]\na: x\\ny\n"
            [ Sent "POST" "/a" [("content-type", "application/x-www-form-urlencoded")] (Raw "a=x%5Cny") ]
        , sends "POST BASE/a\n[FormParams]\na: 1\n"
            [ Sent "POST" "/a" [("content-type", "application/x-www-form-urlencoded")] (Raw "a=1") ]
        , sends "POST BASE/a\n[Query]\nq: 1\n[Form]\na: 1\n"
            [ Sent "POST" "/a?q=1" [("content-type", "application/x-www-form-urlencoded")] (Raw "a=1") ]
        ]
    , testGroup "[Query]"
        [ sends "GET BASE/a\n[Query]\na: 1\nb: x y\n"
            [ Sent "GET" "/a?a=1&b=x%20y" [] (Raw "") ]
        , sends "GET BASE/a\n[Query]\na: 1\na: 2\n"
            [ Sent "GET" "/a?a=1&a=2" [] (Raw "") ]
        , sends "GET BASE/a\n[Query]\na: \233&=+#%\n"
            [ Sent "GET" "/a?a=%C3%A9%26%3D%2B%23%25" [] (Raw "") ]
        , sends "GET BASE/a\n[Query]\na:\n"
            [ Sent "GET" "/a?a=" [] (Raw "") ]
        , sends "GET BASE/a\n[Query]\na: \"q\"\n"
            [ Sent "GET" "/a?a=%22q%22" [] (Raw "") ]
        , sends "GET BASE/a\n[Query]\na: true\nb: null\nc: 007\nd: 1.50\ne: 1e3\n"
            [ Sent "GET" "/a?a=true&b=null&c=007&d=1.50&e=1e3" [] (Raw "") ]
        , sendsWith [("N", "x&y")] "GET BASE/a\n[Query]\na: {{N}}\n"
            [ Sent "GET" "/a?a=x%26y" [] (Raw "") ]
        , sends "GET BASE/a\n[Query]\na: [1, 2]\n"
            [ Sent "GET" "/a?a=%5B1%2C%202%5D" [] (Raw "") ]
        , sends "GET BASE/a\n[Query]\na: http://x/?y=1\n"
            [ Sent "GET" "/a?a=http%3A%2F%2Fx%2F%3Fy%3D1" [] (Raw "") ]
        , sends "GET BASE/a\n[Query]\na: \\{{N}}\n"
            [ Sent "GET" "/a?a=%7B%7BN%7D%7D" [] (Raw "") ]
        , sends "GET BASE/a\n[Query]\na: b\\c\n"
            [ Sent "GET" "/a?a=b%5Cc" [] (Raw "") ]
        , sends "GET BASE/a\n[Query]\na:   lead\n"
            [ Sent "GET" "/a?a=lead" [] (Raw "") ]
        , sends "GET BASE/a\n[Query]\na: {\"x\":1}\n"
            [ Sent "GET" "/a?a=%7B%22x%22%3A1%7D" [] (Raw "") ]
        , sends "GET BASE/a\n[Query]\na: file,note.txt\n"
            [ Sent "GET" "/a?a=file%2Cnote.txt" [] (Raw "") ]
        , sends "GET BASE/a\n[Query]\na: # x\n"
            [ Sent "GET" "/a?a=%23%20x" [] (Raw "") ]
        , sends "GET BASE/a?z=0\n[Query]\na: 1\n"
            [ Sent "GET" "/a?z=0&a=1" [] (Raw "") ]
        , sends "GET BASE/a?\n[Query]\na: 1\n"
            [ Sent "GET" "/a?a=1" [] (Raw "") ]
        , sends "GET BASE/a#f\n[Query]\na: 1\n"
            [ Sent "GET" "/a?a=1" [] (Raw "") ]
        , sends "POST BASE/a\n[Query]\nd: 1\n{\"a\":1}\n"
            [ Sent "POST" "/a?d=1" [("content-type", "application/json")] (Raw "{\"a\":1}") ]
        ]
    , testGroup "[Cookies]"
        [ sends "GET BASE/a\n[Cookies]\na: 1\nb: 2\n"
            [ Sent "GET" "/a" [("cookie", "a=1; b=2")] (Raw "") ]
        , sends "GET BASE/a\n[Cookies]\na: \"q\"\n"
            [ Sent "GET" "/a" [("cookie", "a=\"q\"")] (Raw "") ]
        , sends "GET BASE/a\n[Cookies]\na: x=y\n"
            [ Sent "GET" "/a" [("cookie", "a=x=y")] (Raw "") ]
        , sendsWith [("N", "t")] "GET BASE/a\n[Cookies]\na: {{N}}\n"
            [ Sent "GET" "/a" [("cookie", "a=t")] (Raw "") ]
        , sends "GET BASE/a\n[Cookies]\na: 007\n"
            [ Sent "GET" "/a" [("cookie", "a=007")] (Raw "") ]
        , sends "GET BASE/a\n[Cookies]\na: x%20y\n"
            [ Sent "GET" "/a" [("cookie", "a=x%20y")] (Raw "") ]
        , sends "GET BASE/a\nX-A: 1\n[Cookies]\na: 1\n"
            [ Sent "GET" "/a" [("cookie", "a=1"), ("x-a", "1")] (Raw "") ]
        , sends "GET BASE/a\nCookie: z=0\n[Cookies]\na: 1\n"
            [ Sent "GET" "/a" [("cookie", "z=0; a=1")] (Raw "") ]
        , sends "POST BASE/a\n[Form]\nf: 1\n[Cookies]\na: 1\n"
            [ Sent "POST" "/a" [("content-type", "application/x-www-form-urlencoded"), ("cookie", "a=1")] (Raw "f=1") ]
        , sends "POST BASE/a\nX-A: 1\n[MultipartFormData]\nf: 1\n[Cookies]\na: 1\n"
            [ Sent "POST" "/a" [("content-type", "multipart/form-data; boundary=B"), ("cookie", "a=1"), ("x-a", "1")] (Parts [("f", Nothing, Nothing, "1")]) ]
        ]
    , testGroup "Captured values"
        [ sends "GET BASE/g\nHTTP 200\n[Captures]\nO: {{jsonpath \"$.o\"}}\n\nPOST BASE/a\n{ \"o\": {{O}} }\n"
            [ Sent "GET" "/g" [] (Raw "")
            , Sent "POST" "/a" [("content-type", "application/json")] (Raw "{ \"o\": {\"k\":[1,2]} }") ]
        , sends "GET BASE/g\nHTTP 200\n[Captures]\nI: {{jsonpath \"$.id\"}}\nS: {{jsonpath \"$.s\"}}\nT: {{jsonpath \"$.t\"}}\nU: {{jsonpath \"$.u\"}}\n\nPOST BASE/a/{{I}}\nX-S: {{S}}\nX-I: {{I}}\n[Query]\ns: {{S}}\ni: {{I}}\nu: {{U}}\n[Form]\ns: {{S}}\ni: {{I}}\nt: {{T}}\n[Cookies]\ni: {{I}}\n"
            [ Sent "GET" "/g" [] (Raw "")
            , Sent "POST" "/a/5?s=a%20b%26c&i=5&u=%C3%A9" [("content-type", "application/x-www-form-urlencoded"), ("x-s", "a b&c"), ("x-i", "5"), ("cookie", "i=5")] (Raw "s=a%20b%26c&i=5&t=q%22%5C") ]
        , sends "GET BASE/g\nHTTP 200\n[Captures]\nI: {{jsonpath \"$.id\"}}\nS: {{jsonpath \"$.s\"}}\nT: {{jsonpath \"$.t\"}}\nU: {{jsonpath \"$.u\"}}\n\nPOST BASE/a\n{\"s\":\"{{S}}\",\"t\":\"{{T}}\",\"i\":{{I}},\"u\":\"{{U}}\"}\n"
            [ Sent "GET" "/g" [] (Raw "")
            , Sent "POST" "/a" [("content-type", "application/json")] (Raw "{\"s\":\"a b&c\",\"t\":\"q\\\"\\\\\",\"i\":5,\"u\":\"\195\169\"}") ]
        , sends "GET BASE/g\nHTTP 200\n[Captures]\nI: {{jsonpath \"$.id\"}}\nS: {{jsonpath \"$.s\"}}\nT: {{jsonpath \"$.t\"}}\nU: {{jsonpath \"$.u\"}}\n\nGET BASE/a/{{S}}\n"
            [ Sent "GET" "/g" [] (Raw "")
            , Sent "GET" "/a/a%20b&c" [] (Raw "") ]
        ]
    , testGroup "[MultipartFormData]"
        [ sends "POST BASE/a\n[MultipartFormData]\na: 1\n"
            [ Sent "POST" "/a" [("content-type", "multipart/form-data; boundary=B")] (Parts [("a", Nothing, Nothing, "1")]) ]
        , sends "PUT BASE/a\n[MultipartFormData]\na: 1\n"
            [ Sent "PUT" "/a" [("content-type", "multipart/form-data; boundary=B")] (Parts [("a", Nothing, Nothing, "1")]) ]
        , sends "PATCH BASE/a\n[MultipartFormData]\na: 1\n"
            [ Sent "PATCH" "/a" [("content-type", "multipart/form-data; boundary=B")] (Parts [("a", Nothing, Nothing, "1")]) ]
        , sends "DELETE BASE/a\n[MultipartFormData]\na: 1\n"
            [ Sent "DELETE" "/a" [("content-type", "multipart/form-data; boundary=B")] (Parts [("a", Nothing, Nothing, "1")]) ]
        , sends "POST BASE/a\n[MultipartFormData]\na: 1\na: 2\n"
            [ Sent "POST" "/a" [("content-type", "multipart/form-data; boundary=B")] (Parts [("a", Nothing, Nothing, "1"), ("a", Nothing, Nothing, "2")]) ]
        , sends "POST BASE/a\n[MultipartFormData]\nf: file,DIR/note.txt\n"
            [ Sent "POST" "/a" [("content-type", "multipart/form-data; boundary=B")] (Parts [("f", Just "note.txt", Just "text/plain", noteFile)]) ]
        , sends "POST BASE/a\n[MultipartFormData]\nf: file,DIR/bin.dat\n"
            [ Sent "POST" "/a" [("content-type", "multipart/form-data; boundary=B")] (Parts [("f", Just "bin.dat", Just "application/octet-stream", binFile)]) ]
        , sends "POST BASE/a\n[MultipartFormData]\na: 007\nb: \233\nc: \"q\"\nd:\n"
            [ Sent "POST" "/a" [("content-type", "multipart/form-data; boundary=B")] (Parts [("a", Nothing, Nothing, "007"), ("b", Nothing, Nothing, "\195\169"), ("c", Nothing, Nothing, "\"q\""), ("d", Nothing, Nothing, "")]) ]
        , sendsWith [("N", "x y")] "POST BASE/a\n[MultipartFormData]\na: {{N}}\n"
            [ Sent "POST" "/a" [("content-type", "multipart/form-data; boundary=B")] (Parts [("a", Nothing, Nothing, "x y")]) ]
        , sends "POST BASE/a\n[MultipartFormData]\n\233: 1\n"
            [ Sent "POST" "/a" [("content-type", "multipart/form-data; boundary=B")] (Parts [("\195\169", Nothing, Nothing, "1")]) ]
        , sends "POST BASE/a\nX-A: 1\n[Query]\nq: 1\n[MultipartFormData]\na: 1\n"
            [ Sent "POST" "/a?q=1" [("content-type", "multipart/form-data; boundary=B"), ("x-a", "1")] (Parts [("a", Nothing, Nothing, "1")]) ]
        , sends "POST BASE/a\nContent-Type: multipart/form-data\n[MultipartFormData]\na: 1\n"
            [ Sent "POST" "/a" [("content-type", "multipart/form-data; boundary=B")] (Parts [("a", Nothing, Nothing, "1")]) ]
        , sends "POST BASE/a\nContent-Type: multipart/mixed\n[MultipartFormData]\na: 1\n"
            [ Sent "POST" "/a" [("content-type", "multipart/mixed; boundary=B")] (Parts [("a", Nothing, Nothing, "1")]) ]
        ]
    , testGroup "Redirects"
        [ sends "POST BASE/redir/301\nX-A: 1\n{\"a\":1}\n"
            [ Sent "POST" "/redir/301" [("content-type", "application/json"), ("x-a", "1")] (Raw "{\"a\":1}")
            , Sent "POST" "/final" [("x-a", "1"), ("content-type", "application/json")] (Raw "{\"a\":1}") ]
        , sends "POST BASE/redir/302\nX-A: 1\n{\"a\":1}\n"
            [ Sent "POST" "/redir/302" [("content-type", "application/json"), ("x-a", "1")] (Raw "{\"a\":1}")
            , Sent "GET" "/final" [("x-a", "1")] (Raw "") ]
        , sends "POST BASE/redir/303\nX-A: 1\n{\"a\":1}\n"
            [ Sent "POST" "/redir/303" [("content-type", "application/json"), ("x-a", "1")] (Raw "{\"a\":1}")
            , Sent "GET" "/final" [("x-a", "1")] (Raw "") ]
        , sends "POST BASE/redir/307\nX-A: 1\n{\"a\":1}\n"
            [ Sent "POST" "/redir/307" [("content-type", "application/json"), ("x-a", "1")] (Raw "{\"a\":1}")
            , Sent "POST" "/final" [("x-a", "1"), ("content-type", "application/json")] (Raw "{\"a\":1}") ]
        , sends "POST BASE/redir/308\nX-A: 1\n{\"a\":1}\n"
            [ Sent "POST" "/redir/308" [("content-type", "application/json"), ("x-a", "1")] (Raw "{\"a\":1}")
            , Sent "POST" "/final" [("x-a", "1"), ("content-type", "application/json")] (Raw "{\"a\":1}") ]
        , sends "PUT BASE/redir/302\n{\"a\":1}\n"
            [ Sent "PUT" "/redir/302" [("content-type", "application/json")] (Raw "{\"a\":1}")
            , Sent "PUT" "/final" [("content-type", "application/json")] (Raw "{\"a\":1}") ]
        , sends "PATCH BASE/redir/302\n{\"a\":1}\n"
            [ Sent "PATCH" "/redir/302" [("content-type", "application/json")] (Raw "{\"a\":1}")
            , Sent "PATCH" "/final" [("content-type", "application/json")] (Raw "{\"a\":1}") ]
        , sends "DELETE BASE/redir/302\n{\"a\":1}\n"
            [ Sent "DELETE" "/redir/302" [("content-type", "application/json")] (Raw "{\"a\":1}")
            , Sent "DELETE" "/final" [("content-type", "application/json")] (Raw "{\"a\":1}") ]
        , sends "PUT BASE/redir/301\n{\"a\":1}\n"
            [ Sent "PUT" "/redir/301" [("content-type", "application/json")] (Raw "{\"a\":1}")
            , Sent "PUT" "/final" [("content-type", "application/json")] (Raw "{\"a\":1}") ]
        , sends "PUT BASE/redir/303\n{\"a\":1}\n"
            [ Sent "PUT" "/redir/303" [("content-type", "application/json")] (Raw "{\"a\":1}")
            , Sent "GET" "/final" [] (Raw "") ]
        , sends "PUT BASE/redir/307\n{\"a\":1}\n"
            [ Sent "PUT" "/redir/307" [("content-type", "application/json")] (Raw "{\"a\":1}")
            , Sent "PUT" "/final" [("content-type", "application/json")] (Raw "{\"a\":1}") ]
        , sends "PATCH BASE/redir/308\n{\"a\":1}\n"
            [ Sent "PATCH" "/redir/308" [("content-type", "application/json")] (Raw "{\"a\":1}")
            , Sent "PATCH" "/final" [("content-type", "application/json")] (Raw "{\"a\":1}") ]
        , sends "HEAD BASE/redir/302\n"
            [ Sent "HEAD" "/redir/302" [] (Raw "")
            , Sent "HEAD" "/final" [] (Raw "") ]
        ]
    , testGroup "Layout"
        [ sends "# c\nGET BASE/a # c\n# X-N: 1\nX-A: 1\n"
            [ Sent "GET" "/a" [("x-a", "1")] (Raw "") ]
        , sends "POST BASE/a\r\nX-A: 1\r\n[Form]\r\na: 1\r\n"
            [ Sent "POST" "/a" [("content-type", "application/x-www-form-urlencoded"), ("x-a", "1")] (Raw "a=1") ]
        , sends "POST BASE/a\r\nX-A: 1\r\n{\"a\":1}\r\nHTTP 200\r\n"
            [ Sent "POST" "/a" [("content-type", "application/json"), ("x-a", "1")] (Raw "{\"a\":1}") ]
        , sends "GET BASE/1\n\nGET BASE/2\n\nDELETE BASE/3\n"
            [ Sent "GET" "/1" [] (Raw "")
            , Sent "GET" "/2" [] (Raw "")
            , Sent "DELETE" "/3" [] (Raw "") ]
        , sends "GET BASE/a\nHTTP 200\nX-Tok: t1\n"
            [ Sent "GET" "/a" [] (Raw "") ]
        ]
    , testGroup "--curl sends what curl does"
        [ curlSends "BASE/a"
            (Sent "GET" "/a" [] (Raw ""))
        , curlSends "-X DELETE BASE/a"
            (Sent "DELETE" "/a" [] (Raw ""))
        , curlSends "-X PUT -d x=1 BASE/a"
            (Sent "PUT" "/a" [("content-type", "application/x-www-form-urlencoded")] (Raw "x=1"))
        , curlSends "-d a=1 -d 'b=x y' BASE/a"
            (Sent "POST" "/a" [("content-type", "application/x-www-form-urlencoded")] (Raw "a=1&b=x y"))
        , curlSends "-d '{\"a\": 1}' -H 'Content-Type: application/json' BASE/a"
            (Sent "POST" "/a" [("content-type", "application/json")] (Raw "{\"a\": 1}"))
        , curlSends "--json '{\"a\": 1}' BASE/a"
            (Sent "POST" "/a" [("accept", "application/json"), ("content-type", "application/json")] (Raw "{\"a\": 1}"))
        , curlSends "-H 'X-Q: \"q\"' BASE/a"
            (Sent "GET" "/a" [("x-q", "\"q\"")] (Raw ""))
        , curlSends "-H 'Content-Type: text/xml' -d '<a/>' BASE/a"
            (Sent "POST" "/a" [("content-type", "text/xml")] (Raw "<a/>"))
        , curlSends "-H 'X-T: {{y}}' -d '{{x}}' BASE/a"
            (Sent "POST" "/a" [("content-type", "application/x-www-form-urlencoded"), ("x-t", "{{y}}")] (Raw "{{x}}"))
        , curlSends "'BASE/a?x=1&y=a%20b'"
            (Sent "GET" "/a?x=1&y=a%20b" [] (Raw ""))
        , curlSends "BASE"
            (Sent "GET" "/" [] (Raw ""))
        , curlSends "'BASE/a#f'"
            (Sent "GET" "/a" [] (Raw ""))
        , curlSends "-d '' BASE/a"
            (Sent "POST" "/a" [("content-type", "application/x-www-form-urlencoded")] (Raw ""))
        , curlSends "-X POST BASE/a"
            (Sent "POST" "/a" [] (Raw ""))
        , curlSends "-d '\233' BASE/a"
            (Sent "POST" "/a" [("content-type", "application/x-www-form-urlencoded")] (Raw "\195\169"))
        , curlSends "-d '[1, 2]' BASE/a"
            (Sent "POST" "/a" [("content-type", "application/x-www-form-urlencoded")] (Raw "[1, 2]"))
        , curlSends "-d '{\"a\": \"it'\\''s\"}' BASE/a"
            (Sent "POST" "/a" [("content-type", "application/x-www-form-urlencoded")] (Raw "{\"a\": \"it's\"}"))
        , curlSends "-d $'l1\\nl2\\n' BASE/a"
            (Sent "POST" "/a" [("content-type", "application/x-www-form-urlencoded")] (Raw "l1\nl2\n"))
        , curlSends "--request PATCH --header 'X-A: 1' --data 'a' --url BASE/a"
            (Sent "PATCH" "/a" [("content-type", "application/x-www-form-urlencoded"), ("x-a", "1")] (Raw "a"))
        , curlSends "-d @- BASE/a <<'EOF'\nline 1\nline 2\nEOF"
            (Sent "POST" "/a" [("content-type", "application/x-www-form-urlencoded")] (Raw "line 1line 2"))
        , curlSends "--data-raw '@x' BASE/a"
            (Sent "POST" "/a" [("content-type", "application/x-www-form-urlencoded")] (Raw "@x"))
        , curlSends "--data-binary $'a\\nb\\n' BASE/a"
            (Sent "POST" "/a" [("content-type", "application/x-www-form-urlencoded")] (Raw "a\nb\n"))
        , curlSends "-H 'Authorization: Bearer t' BASE/a"
            (Sent "GET" "/a" [("authorization", "Bearer t")] (Raw ""))
        , curlSends "-sS -f -i BASE/a"
            (Sent "GET" "/a" [] (Raw ""))
        , curlSends "-XPOST BASE/a"
            (Sent "POST" "/a" [] (Raw ""))
        , curlSends "-dfoo BASE/a"
            (Sent "POST" "/a" [("content-type", "application/x-www-form-urlencoded")] (Raw "foo"))
        , curlSends "-H 'Cookie: a=1' BASE/a"
            (Sent "GET" "/a" [("cookie", "a=1")] (Raw ""))
        , curlSends "-H 'content-type: application/json' -d '{}' BASE/a"
            (Sent "POST" "/a" [("content-type", "application/json")] (Raw "{}"))
        , curlSends "-d 'C:\\d' BASE/a"
            (Sent "POST" "/a" [("content-type", "application/x-www-form-urlencoded")] (Raw "C:\\d"))
        , curlSends "-H 'X-B: `x`' -d 'a`b' BASE/a"
            (Sent "POST" "/a" [("content-type", "application/x-www-form-urlencoded"), ("x-b", "`x`")] (Raw "a`b"))
        , curlSends "-X post BASE/a"
            (Sent "post" "/a" [] (Raw ""))
        , curlSends "-H 'Host: h.example' BASE/a"
            (Sent "GET" "/a" [("host", "h.example")] (Raw ""))
        , curlSends "-H 'X-S:  two' BASE/a"
            (Sent "GET" "/a" [("x-s", "two")] (Raw ""))
        , curlSends "-H 'X-S:none' BASE/a"
            (Sent "GET" "/a" [("x-s", "none")] (Raw ""))
        , curlSends "-H 'User-Agent: z' BASE/a"
            (Sent "GET" "/a" [("user-agent", "z")] (Raw ""))
        , curlSends "-d '# x' BASE/a"
            (Sent "POST" "/a" [("content-type", "application/x-www-form-urlencoded")] (Raw "# x"))
        , curlSends "-d ' x ' BASE/a"
            (Sent "POST" "/a" [("content-type", "application/x-www-form-urlencoded")] (Raw " x "))
        , curlSends "-H 'X-P: a#b' BASE/a"
            (Sent "GET" "/a" [("x-p", "a#b")] (Raw ""))
        , curlSends "-H 'http-referer: u' BASE/a"
            (Sent "GET" "/a" [("http-referer", "u")] (Raw ""))
        , curlSends "-H 'options: 1' BASE/a"
            (Sent "GET" "/a" [("options", "1")] (Raw ""))
        ]
    ]
