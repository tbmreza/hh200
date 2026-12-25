{-# LANGUAGE OverloadedStrings #-}

-- | What goes on the wire is what the script or curl command says: the method,
-- target, headers (repeats included) and body of every request.
--
-- The cases are in test/fixtures/wire, one text file per topic:
--
-- > === NAME=value                      starts a case; the variable is optional
-- > POST BASE/a
-- > {"n": "{{NAME}}"}
-- > -->                                 starts each request the server gets
-- > POST /a
-- > content-type: application/json
-- >
-- > {"n": "value"}
--
-- @BASE@ is the server, and @DIR@ a folder that holds note.txt and bin.dat.
-- @BASE/redir/302@ redirects to @/final@, with that status;
-- @BASE/redir-to-localhost/302@ does too, but on another host name.
-- Headers are in lowercase and in order of name; a multipart boundary shows as
-- @B@. Blank lines at the end of a case are layout. Whitespace no one can see
-- (a CR, a blank at the end of a line, a body's last newline) isn't allowed
-- there: those cases are in this file.
--
-- Expected requests are written by hand, or for curl.txt copied from what
-- curl 8.24 sends, never taken from hh200's own rendering. A case names only
-- what hh200 should send; anything extra fails it, except the headers in
-- 'unasked'.
module WireSpec (spec) where

import           Control.Concurrent.MVar (modifyMVar_, newMVar, readMVar)
import           Control.Monad (void)
import qualified Data.Aeson as Aeson
import           Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as BL
import qualified Data.CaseInsensitive as CI
import qualified Data.HashMap.Strict as HM
import           Data.List (isSuffixOf, sort)
import           Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import           Network.HTTP.Types.Status (mkStatus, status200)
import qualified Network.Wai as Wai
import           Network.Wai.Handler.Warp (testWithApplication)
import           System.Directory (listDirectory)
import           System.FilePath (dropExtension, (</>))
import           System.IO.Unsafe (unsafePerformIO)
import           Test.Tasty
import           Test.Tasty.HUnit

import           Hh200.Curl (curlToScript, emitHhs)
import           Hh200.Inputs (FilePolicy (..), RunInputs (..), defaultFilePolicy, defaultRunInputs)
import           Hh200.Runner (fetchBody)
import           Hh200.Scanner (analyze, replaceStr)
import           Hh200.Types (Script (..), diagMessage)
import           Support.Env (withTempDir, withTempFile)
import           Support.Script (compiled)

spec :: TestTree
spec = testGroup "On the wire" (unsafePerformIO fileTests ++ [testGroup "with whitespace no one can see" unseenCases])
{-# NOINLINE spec #-}

unseenCases :: [TestTree]
unseenCases =
    [ sends [] "GET BASE/a\nX-A: v  \n" ["GET /a\nx-a: v"]
    , sends [("N", "q\"\\ \n")] "POST BASE/a\n{\"a\": \"{{N}}\"}\n" [json <> "{\"a\": \"q\\\"\\\\ \\n\"}"]
    , sends [] "POST BASE/a\n` x `\n" [text <> " x "]
    , sends [("N", "v")] "POST BASE/a\n` {{ N }} `\n" [text <> " v "]
    , sends [] "POST BASE/a\n```\nx\n\n  y # z\n```\n" [text <> "x\n\n  y # z\n"]
    , sends [] "POST BASE/a\n```\n{\"a\": 1}\n```\n" [json <> "{\"a\": 1}\n"]
    , sends [("N", "v")] "POST BASE/a\n```\n{{N}}\n```\n" [text <> "v\n"]
    , sends [("N", "world")] "POST BASE/a\n```\nsay \"hi\" {{N}}\n{ not json\n```\n" [text <> "say \"hi\" world\n{ not json\n"]
    , sends [] "POST BASE/a\n[Vars]\nB: file,DIR/note.txt\n{{B}}\n" [text <> noteFile]
    , sends [] "POST BASE/a\n[MultipartFormData]\nf: file,DIR/bin.dat\n"
        [ "POST /a\ncontent-type: multipart/form-data; boundary=B\n\n--B\nContent-Disposition: form-data; name=\"f\"; filename=\"bin.dat\"\n\
          \Content-Type: application/octet-stream\n\n" <> binFile <> "\n--B--" ]
    , sends [] "POST BASE/a\r\nX-A: 1\r\n[Form]\r\na: 1\r\n" ["POST /a\ncontent-type: application/x-www-form-urlencoded\nx-a: 1\n\na=1"]
    , sends [] "POST BASE/a\r\nX-A: 1\r\n{\"a\":1}\r\nHTTP 200\r\n" ["POST /a\ncontent-type: application/json\nx-a: 1\n\n{\"a\":1}"]
    , curlSends [] "curl -d $'l1\\nl2\\n' BASE/a\n" [form <> "l1\nl2\n"]
    , curlSends [] "curl --data-binary $'a\\nb\\n' BASE/a\n" [form <> "a\nb\n"]
    , curlSends [] "curl -d ' x ' BASE/a\n" [form <> " x "]
    , testCase "a script file is read as UTF-8" $ do
        got <- recorded [] "POST BASE/a\n{\"a\": \"caf\233 \10003\"}\n" $ \src ->
            withTempFile "script.hhs" src $ \path -> analyze path >>= either (assertFailure . Text.unpack) pure
        got `shouldBeSent` [json <> "{\"a\": \"caf\195\169 \226\156\147\"}"]
    ]
  where
    json = "POST /a\ncontent-type: application/json\n\n"
    text = "POST /a\ncontent-type: text/plain\n\n"
    form = "POST /a\ncontent-type: application/x-www-form-urlencoded\n\n"

--------------------------------------------------------------------------------
-- Reading test/fixtures/wire
--------------------------------------------------------------------------------

-- | Relative to the package directory, which is where @stack test@ runs.
wireDir :: FilePath
wireDir = "test/fixtures/wire"

fileTests :: IO [TestTree]
fileTests = mapM topic . sort . filter (".txt" `isSuffixOf`) =<< listDirectory wireDir
  where
    topic file = do
        bytes <- BS.readFile (wireDir </> file)
        let check = if file == "curl.txt" then curlSends else sends
        pure $ testGroup (dropExtension file) (either (\e -> [testCase "reads" (assertFailure (file ++ e))]) (map ($ check)) (cases bytes))

type Check = [(Text, Text)] -> String -> [ByteString] -> TestTree

-- | The cases in a file, or the first line that is wrong and why.
cases :: ByteString -> Either String [Check -> TestTree]
cases bytes = case [ n | (n, l) <- numbered, B8.any (`elem` ("\r\t" :: String)) l || " " `BS.isSuffixOf` l ] of
    n : _ -> Left (":" ++ show n ++ ": whitespace no one can see; put this case in WireSpec.hs")
    [] -> mapM oneCase (sections "===" numbered)
  where
    numbered = zip [1 :: Int ..] (B8.lines bytes)
    oneCase ls = case (ls, sections "-->" (drop 1 ls)) of
        ((n, start) : _, _) | not ("===" `BS.isPrefixOf` start) -> Left (":" ++ show n ++ ": expected ===")
        ((n, start) : _, script : sent@(_ : _)) | Just vars <- variable (BS.drop 3 start) ->
            Right (\check -> check vars (Text.unpack (TE.decodeUtf8 (block script)) ++ "\n") (map (block . drop 1) sent))
          | otherwise -> Left (":" ++ show n ++ ": expected === or === NAME=value")
        ((n, _) : _, _) -> Left (":" ++ show n ++ ": this case has no -->")
        ([], _) -> Left ": empty"
    variable l = case Text.breakOn "=" (Text.strip (TE.decodeUtf8 l)) of
        ("", "") -> Just []
        (name, value) | "=" `Text.isPrefixOf` value, name /= "" -> Just [(name, Text.drop 1 value)]
        _ -> Nothing
    block = B8.dropWhileEnd (== '\n') . B8.unlines . map snd

-- | Split before every line that starts with the marker.
sections :: ByteString -> [(Int, ByteString)] -> [[(Int, ByteString)]]
sections marker = foldr add []
  where
    add l done = case done of
        (next@((_, start) : _) : rest) | not (marker `BS.isPrefixOf` start) -> (l : next) : rest
        _ -> [l] : done

--------------------------------------------------------------------------------
-- Sending and recording
--------------------------------------------------------------------------------

-- | A script and the requests it sends.
sends :: Check
sends vars src expected = testCase (show src) $ do
    got <- recorded vars src compiled
    got `shouldBeSent` expected

-- | A curl command sends this, and so does its @--emit-hhs@ translation, if
-- .hhs can hold it.
curlSends :: Check
curlSends vars src expected = testCase (show src) $ do
    direct <- recorded vars src (fmap fst . lowered)
    direct `shouldBeSent` expected
    translated <- recorded vars src $ \s -> do
        (script, _) <- lowered s
        either (const (pure script)) (compiled . Text.unpack . Text.concat) (mapM emitHhs (callItems script))
    translated `shouldBeSent` expected
  where
    lowered = either (assertFailure . Text.unpack . diagMessage) pure . curlToScript . Text.pack

shouldBeSent :: [ByteString] -> [ByteString] -> Assertion
shouldBeSent got expected = assertBool ("expected:\n" ++ shown expected ++ "\nsent:\n" ++ shown got) (got == expected)
  where shown = unlines . map (unlines . map (("    " ++) . show) . B8.lines)

-- | The requests a script makes, written the way the text files have them.
recorded :: [(Text, Text)] -> String -> (String -> IO Script) -> IO [ByteString]
recorded vars src compile = withTempDir $ \dir -> do
    BS.writeFile (dir </> "note.txt") noteFile
    BS.writeFile (dir </> "bin.dat") binFile
    log' <- newMVar []
    let app req respond = do
            body <- BL.toStrict <$> Wai.strictRequestBody req
            modifyMVar_ log' (pure . (written req body :))
            let port = maybe "" (B8.takeWhileEnd (/= ':')) (Wai.requestHeaderHost req)
                (status, location) = case B8.split '/' (Wai.rawPathInfo req) of
                    ["", "redir", code] -> (redirect code, [("Location", "/final")])
                    ["", "redir-to-localhost", code] -> (redirect code, [("Location", "http://localhost:" <> port <> "/final")])
                    _ -> (status200, [])
            respond (Wai.responseLBS status (("Content-Type", "application/json") : location) reply)
    testWithApplication (pure app) $ \port -> do
        let base = "http://127.0.0.1:" ++ show port
            inputs = defaultRunInputs
                { riVars = HM.fromList [ (k, Aeson.String (Text.replace "BASE" (Text.pack base) v)) | (k, v) <- vars ]
                , riFiles = defaultFilePolicy { fpBaseDir = dir } }
        script <- compile (replaceStr "DIR" dir (replaceStr "BASE" base src))
        void (fetchBody inputs script)
    reverse <$> readMVar log'
  where
    redirect code = mkStatus (maybe 500 fst (B8.readInt code)) "R"
    reply = "{\"id\":5,\"s\":\"a b&c\",\"t\":\"q\\\"\\\\\",\"o\":{\"k\":[1,2]},\"u\":\"\195\169\226\156\147\"}"

noteFile, binFile :: ByteString
noteFile = "line1\nline2 {{N}} \"q\" \\ \195\169\n"
binFile = "\NUL\SOH\255\254PNG"

written :: Wai.Request -> ByteString -> ByteString
written req body = B8.intercalate "\n" (start : sort (map header headers)) <> (if BS.null body then "" else "\n\n" <> shownBody)
  where
    start = Wai.requestMethod req <> " " <> Wai.rawPathInfo req <> Wai.rawQueryString req
    headers = [ (k, v) | (name, v) <- Wai.requestHeaders req, let k = CI.foldedCase name, not (unasked k v) ]
    header (k, v) = k <> ":" <> (if BS.null v then "" else " " <> withoutBoundary v)
    boundary = BS.concat [ BS.drop 9 (snd (BS.breakSubstring "boundary=" v)) | ("content-type", v) <- headers ]
    withoutBoundary = if BS.null boundary then id else replaced boundary "B"
    -- Multipart lines end in CRLF; the text files show them as plain lines.
    shownBody | BS.null boundary = body
              | otherwise = B8.dropWhileEnd (== '\n') (replaced "\r\n" "\n" (withoutBoundary body))
    replaced from to s = case BS.breakSubstring from s of
        (a, r) | BS.null r -> a
               | otherwise -> a <> to <> replaced from to (BS.drop (BS.length from) r)

-- | Headers hh200 adds unasked, with the only value it gives them.
unasked :: ByteString -> ByteString -> Bool
unasked k v = k == "content-length" || (k == "accept-encoding" && v == "gzip") || (k == "host" && any (`BS.isPrefixOf` v) ["127.0.0.1:", "localhost:"])
