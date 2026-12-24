{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE TypeSynonymInstances #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- Re-export lexer and parser generated code.
module Hh200.Scanner
    ( module Hh200.Scanner
    , module L  -- ??: if test modules can import this directly, rm this re-exports
    , module P
    , renderDiagnostic
    ) where

import           System.Directory (doesFileExist)
import           System.Process (readProcess)
import qualified System.Info as Info

import           Control.Applicative ((<|>))
import           Control.Monad.Trans.Except (runExceptT)
import           Control.Exception (try, IOException)

import qualified Data.ByteString.Lazy.Char8 as L8
import           Data.Bifunctor (first)
import           Data.Char (toLower)
import           Data.List (isPrefixOf)
import           Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import           Data.Maybe (isJust, listToMaybe)
import           Data.Text.Encoding.Error (lenientDecode)

import Hh200.Types (Script(..), HostInfo(..), Snippet(..), defaultHostInfo, SrcPos, SrcSpan(..), DocIndex(..), Diagnostic(..), parseCount, parseDuration, trimQuotes)
import           L ( Alex, AlexPosn (..), AlexUserState (..), LexError (..), Token (..)
                  , alexGetUserState, alexMonadScan, alexScanTokens, alexSetUserState, getPos, lexErrorMsg, runAlex, tokenSpan )
import           P (ParseFailure (..), parse, stripRhs)
import           Hh200.Diagnose (diagnoseLexError, diagnoseParseFailure, isBody, isHttp, renderDiagnostic, sectionName)


gatherHostInfo :: IO HostInfo
gatherHostInfo = do
    hn <- tryReadProcess "hostname" []
    up <- tryReadProcess "uptime" ["-p"]
    
    pure defaultHostInfo
        { hiHostname = Text.pack <$> hn
        , hiUptime = Text.pack <$> up
        , hiOs = Just (Text.pack Info.os)
        , hiArch = Just (Text.pack Info.arch)
        }

tryReadProcess :: FilePath -> [String] -> IO (Maybe String)
tryReadProcess cmd args = do
    result <- try (readProcess cmd args "") :: IO (Either IOException String)
    case result of
        Left _ -> pure Nothing
        Right s -> pure (Just (trim s))

trim :: String -> String
trim = f . f where
    f = reverse . dropWhile (== ' ') . dropWhile (== '\n')


-- | Read a script. 'Left' is the error as shown to the user, with its position
-- and source line.
class Analyze a where
    analyze :: a -> IO (Either Text Script)

instance Analyze Snippet where
    analyze :: Snippet -> IO (Either Text Script)
    analyze (Snippet s) = analyzeSource "<script>" (TE.decodeUtf8With lenientDecode (L8.toStrict s))

instance Analyze FilePath where
    analyze :: FilePath -> IO (Either Text Script)
    analyze path = do
        exists <- doesFileExist path
        case exists of
            False -> pure (Left ("file not found: " <> Text.pack path))
            True  -> readScript path

readScript :: FilePath -> IO (Either Text Script)
readScript path = readFile path >>= analyzeSource (Text.pack path) . Text.pack

-- | Lex and parse script source; the name goes in front of an error.
analyzeSource :: Text -> Text -> IO (Either Text Script)
analyzeSource name src = first (Text.intercalate "\n" . map (renderDiagnostic name src)) <$> parseWithDiagnostics src

scanSafe :: String -> Either LexError [Token]
scanSafe = alexScanTokens

complete :: Text -> Int -> [Text]
complete input pos = map Text.pack (completeString (Text.unpack input) pos)

completeString :: String -> Int -> [String]
completeString input pos =
    let prefix = take pos input
        revPrefix = reverse prefix
        partial = reverse $ takeWhile (`notElem` (" \t\n" :: String)) revPrefix

        -- Determine context by scanning the prefix
        tokens = case scanSafe prefix of
            Right ts -> ts
            Left _ -> [] -- Fallback if scan fails

        blockHeaders = filter isBlockHeader tokens
        lastBlock = listToMaybe (reverse blockHeaders)

        isBlockHeader (KW_CONFIGS _) = True
        isBlockHeader (KW_CAPTURES _) = True
        isBlockHeader (KW_ASSERTS _) = True
        isBlockHeader (KW_VARS _) = True
        isBlockHeader _ = False

        candidates = case lastBlock of
            Just (KW_CONFIGS _) -> [ "timeout", "events" ]
            _ -> [ "GET", "POST", "PUT", "DELETE", "PATCH", "OPTIONS", "HEAD", "TRACE", "CONNECT"
                 , "HTTP"
                 , "Configs", "Captures", "Asserts", "Vars"
                 , "then"
                 ] ++ extractCaptures tokens

        matches cand = (map toLower partial) `isPrefixOf` (map toLower cand)
    in filter matches candidates

extractCaptures :: [Token] -> [String]
extractCaptures [] = []
extractCaptures (KW_VARS p : rest) = extractCaptures (KW_CAPTURES p : rest)
extractCaptures (KW_CAPTURES _ : rest) = collectIds rest
    where
    collectIds (IDENTIFIER _ s : ts) = s : collectIds ts
    -- Stop at next block header or EOF, skip other tokens (like COLON, RHS)
    collectIds (t:ts)
        | isBlockStart t = extractCaptures (t:ts)
        | otherwise = collectIds ts
    collectIds [] = []

extractCaptures (_:rest) = extractCaptures rest

hover :: Text -> Int -> Maybe Text
hover input pos =
    case scanSafe (Text.unpack input) of
        Left _ -> Nothing
        Right tokens -> 
            case filter (covering pos) tokens of
                (t:_) -> docFor t
                [] -> Nothing

    where
    docFor :: Token -> Maybe Text
    docFor t = case t of
        METHOD _ _ -> Just "HTTP Method"
        KW_CONFIGS _ -> Just "Configuration block"
        IDENTIFIER _ "timeout" -> Just "Config: how long to wait for the whole response, such as 60s"
        IDENTIFIER _ "events" -> Just "Config: how many server-sent events to read before the checks run"
        _ -> Nothing

-- | Parse a token list into a 'Script' (with its semantic index).
parseTokens :: [Token] -> IO (Either ParseFailure Script)
parseTokens tokens | Just e <- strayAfterUrlOrStatus tokens = pure (Left e)
parseTokens tokens = do
    res <- runExceptT (parse tokens)
    pure $ case res of
        Left e -> Left e
        Right s -> case configProblem tokens <|> clashingParts tokens of
            Just e -> Left e
            Nothing -> Right (s { index = buildIndex tokens })

-- | A section given twice in one item, or two parts that would each be the
-- request's body. Only one could be sent, or checked.
clashingParts :: [Token] -> Maybe ParseFailure
clashingParts = go []
  where
    go seen tokens = case tokens of
        URL _ _ : rest -> go [] rest
        open@(LIST_OPN _) : t : rest | Just name <- sectionName t ->
            if name `elem` seen
                then Just (Refused open ("[" <> name <> "] is given twice")
                    ("write all its entries under one [" <> name <> "]"))
                else case [ b | name `elem` bodySections, b <- seen, b `elem` bodySections ] of
                    b : _ -> Just (Refused open ("[" <> name <> "] and [" <> b <> "] can't both be the body")
                        "a request has one body; [MultipartFormData] takes text fields too")
                    [] -> go (name : seen) rest
        t : rest
            -- What follows is the expected response.
            | isHttp t -> go ("HTTP" : seen) rest
            | isBody t, not (any (`elem` ["HTTP", "Captures", "Asserts"]) seen)
            , b : _ <- filter (`elem` bodySections) seen ->
                Just (Refused t ("this body and [" <> b <> "] can't both be sent")
                    "a request has one body; to expect this in the response, write HTTP 200 above it")
            | otherwise -> go seen rest
        [] -> Nothing
    bodySections = ["Form", "MultipartFormData"]

-- | The first @[Configs]@ entry that isn't a setting, or whose value isn't
-- one. The parser drops the positions this needs.
configProblem :: [Token] -> Maybe ParseFailure
configProblem (KW_CONFIGS _ : LIST_CLS _ : rest) = entries rest
  where
    entries ts = case ts of
        LN _ : more -> entries more
        name@(IDENTIFIER _ s) : more | Just (valid, problem, hint) <- lookup s settings -> case more of
            value : more' | Just v <- valueOf value ->
                if valid (Text.pack v) then entries more' else Just (Refused (valueStart value v) problem hint)
            _ -> Just (Refused name (Text.pack s <> " needs a value") hint)
        name@(IDENTIFIER _ s) : _ -> Just $ Refused name ("unknown setting \"" <> Text.pack s <> "\"") $
            if map toLower s `elem` ["location", "follow", "follow-redirects", "followlocation"]
                then "redirects are followed, unless the script expects one, as in HTTP 302"
                else "[Configs] takes 'timeout: 60s' and 'events: 3'"
        _ -> configProblem ts
    settings =
        [ ("timeout", (isJust . parseDuration, "not a duration", "write timeout: 500ms, 60s or 2m, up to a day"))
        , ("events", (isJust . parseCount, "not a number of events", "write a whole number from 1 to 1000000, as in events: 3")) ]

    valueOf t = case t of
        RHS _ s -> Just (trimQuotes (stripRhs s))
        QUOTED _ s -> Just (trimQuotes s)
        _ -> Nothing
    -- The value itself, past the colon that starts its token.
    valueStart t v = case t of
        RHS (AlexPn o l c) s | not (null v) ->
            let k = length (takeWhile (`elem` (": " :: String)) s)
            in IDENTIFIER (AlexPn (o + k) l (c + k)) (drop k s)
        _ -> t
configProblem (_ : ts) = configProblem ts
configProblem [] = Nothing

-- | The grammar lets headers start on the URL's or the status's line, so
-- @GET http://x/a b@ would read as @http://x/a@ and an empty header @b@, and
-- @HTTP 200 OK@ would expect an empty header @OK@.
strayAfterUrlOrStatus :: [Token] -> Maybe ParseFailure
strayAfterUrlOrStatus (URL _ _ : t@(IDENTIFIER _ s) : _) = Just $
    Refused t ("unexpected \"" <> Text.pack s <> "\" after the URL")
        "write a space in a URL as %20, and headers on their own lines"
strayAfterUrlOrStatus (DIGITS _ _ : t@(IDENTIFIER _ s) : rest) | endsLine rest = Just $
    Refused t ("unexpected \"" <> Text.pack s <> "\" after the status code")
        "write only the code, as in HTTP 200; expected headers go on their own lines"
  where
    endsLine ts = case ts of
        (RHS _ _ : _) -> False
        _ -> True
strayAfterUrlOrStatus (_ : ts) = strayAfterUrlOrStatus ts
strayAfterUrlOrStatus [] = Nothing

-- | Lex and parse, returning structured diagnostics (first failure) or the
-- parsed 'Script'. This is the single entry point for diagnostics consumers.
parseWithDiagnostics :: Text -> IO (Either [Diagnostic] Script)
parseWithDiagnostics input = case scanSafe src of
    Right tokens -> first (pure . diagnoseParseFailure input tokens) <$> parseTokens tokens
    Left lexErr@(LexError (AlexPn offset _ _) _) -> do
        -- The lexer reads the whole script first, so its error can hide a
        -- mistake further up. Parse what comes before it.
        let before = either (const []) id (scanSafe (take offset src))
        r <- parseTokens before
        pure $ Left $ case r of
            Left failure | failure /= SyntaxError [] -> [diagnoseParseFailure input before failure]
            _ -> [diagnoseLexError input before lexErr]
  where
    src = Text.unpack input

-- | Lex and parse, returning diagnostics only (empty when the script is valid).
diagnostics :: Text -> IO [Diagnostic]
diagnostics input = do
    r <- parseWithDiagnostics input
    pure (either id (const []) r)

documentSymbols :: Text -> [(Text, (Int, Int))]
documentSymbols input =
    case scanSafe (Text.unpack input) of
        Left _ -> []
        Right tokens -> [ (Text.pack name, pos) | (name, pos) <- findSymbols tokens ]

    where
    findSymbols :: [Token] -> [(String, (Int, Int))]
    findSymbols [] = []
    findSymbols (t:ts) = 
        case t of
            METHOD _ m -> case ts of
                (URL _ u : rest) -> 
                    let (AlexPn _ line col) = getPos t
                    in (m ++ " " ++ u, (line, col)) : findSymbols rest
                _ -> findSymbols ts
            KW_CAPTURES _ -> 
                let (caps, rest) = extractCaps ts
                in caps ++ findSymbols rest
            KW_VARS _ ->
                let (vars, rest) = extractCaps ts
                in vars ++ findSymbols rest
            _ -> findSymbols ts

    extractCaps :: [Token] -> ([(String, (Int, Int))], [Token])
    extractCaps [] = ([], [])
    extractCaps (t:ts)
        | isBlockStart t = ([], t:ts)
        | otherwise = 
            case t of
                IDENTIFIER p s -> 
                    let (AlexPn _ l c) = p
                        (more, rest) = extractCaps ts
                    in ((s, (l, c)) : more, rest)
                _ -> extractCaps ts

isBlockStart :: Token -> Bool
isBlockStart (KW_CONFIGS _) = True
isBlockStart (KW_CAPTURES _) = True
isBlockStart (KW_ASSERTS _) = True
isBlockStart (KW_VARS _) = True
isBlockStart (KW_HTTP _) = True
isBlockStart (METHOD _ _) = True
isBlockStart _ = False

-- ---------------------------------------------------------------------------
-- Semantic index (capture spans), built once at parse time.
-- ---------------------------------------------------------------------------

-- | Source spans for capture definitions and @{{name}}@ usages, computed once
-- from the token stream and attached to the parsed 'Script'.
buildIndex :: [Token] -> DocIndex
buildIndex tokens = DocIndex
    { ixCaptures = collectCaptures tokens
    , ixUsages   = collectUsages tokens
    }

-- | All capture definitions (@[Captures]@ blocks), in source order.
collectCaptures :: [Token] -> [(Text, SrcSpan)]
collectCaptures = go
  where
    go [] = []
    go (KW_CAPTURES _ : rest) = collectIds rest
    go (KW_VARS _ : rest) = collectIds rest
    go (_ : rest) = go rest

    collectIds [] = []
    collectIds (IDENTIFIER p s : ts) =
        let AlexPn _ l c = p
        in (Text.pack s, SrcSpan (l, c) (l, c + length s)) : collectIds ts
    collectIds (t : ts)
        | isBlockStart t = go (t : ts)
        | otherwise = collectIds ts

-- | All @{{name}}@ usages in URLs and quoted strings, in source order.
collectUsages :: [Token] -> [(Text, SrcSpan)]
collectUsages = concatMap go
  where
    go (URL (AlexPn _ l c) s)    = interpolations (l, c) s
    go (QUOTED (AlexPn _ l c) s) = interpolations (l, c) s
    go _ = []

-- | Every @{{name}}@ interpolation in a string that starts at the given
-- 1-based (line, col), with its span.
interpolations :: SrcPos -> String -> [(Text, SrcSpan)]
interpolations (line, col) = go 0
  where
    go _ [] = []
    go i ('\\':'\\':rest) = go (i + 2) rest
    go i ('\\':'{':'{':rest) = go (i + 3) rest
    go i ('{':'{':rest) =
        let (name, afterName) = span (/= '}') rest
        in case afterName of
             '}':'}':after ->
                 let s = SrcSpan (line, col + i + 2) (line, col + i + 2 + length name)
                 in (Text.pack name, s) : go (i + 4 + length name) after
             _ -> go (i + 1) ('{':rest)
    go i (_ : xs) = go (i + 1) xs

-- ---------------------------------------------------------------------------
-- LSP semantic queries over the parsed index.
-- ---------------------------------------------------------------------------

-- | The definition span of the capture at the given 1-based position, if any.
definitionAt :: Script -> SrcPos -> Maybe SrcSpan
definitionAt script pos = do
    name <- captureAt pos (index script)
    lookup name (ixCaptures (index script))

-- | All definition and usage spans of the capture at the given position.
referencesAt :: Script -> SrcPos -> [SrcSpan]
referencesAt script pos =
    case captureAt pos (index script) of
        Nothing -> []
        Just name ->
            [ s | (n, s) <- ixCaptures (index script), n == name ]
            ++ [ s | (n, s) <- ixUsages (index script), n == name ]

captureAt :: SrcPos -> DocIndex -> Maybe Text
captureAt pos (DocIndex caps usages) =
    case [ n | (n, s) <- caps ++ usages, pos `inSpan` s ] of
        (n : _) -> Just n
        [] -> Nothing

inSpan :: SrcPos -> SrcSpan -> Bool
inSpan p (SrcSpan s e) = p >= s && p < e

-- | Does a token span cover a character offset? Used by @hover@.
covering :: Int -> Token -> Bool
covering p t =
    let (start, len) = tokenSpan t
    in p >= start && p < (start + len)

-- ??: after lsp format on save, implement Text based alternative implementation and bench
formatRange :: Text -> ((Int, Int), (Int, Int)) -> [((Int, Int), (Int, Int), Text)]
formatRange    input     ((startL, startC), (endL, endC)) =
    let allLines = lines (Text.unpack input)
        -- Assume single line for this test case
        targetLine = case drop (startL - 1) allLines of
            (l:_) | startL >= 1 -> l
            _ -> ""
        -- Take substring. Column 1-based.
        -- "{\"a\":1, \"b\":2}" -> startC=1, endC=16.
        -- take (16 - 1 + 1) . drop (1 - 1)
        subStr = take (endC - startC + 1) $ drop (startC - 1) targetLine

        formatted = case subStr of
            ('{':_) -> simpleJsonFormat subStr
            _ -> subStr

    in [ ((startL, startC), (endL, endC), Text.pack formatted) ]

simpleJsonFormat :: String -> String
simpleJsonFormat s = 
    let s1 = replaceStr "{" "{\n  " s
        s2 = replaceStr ", " ",\n  " s1
        s3 = replaceStr "}" "\n}" s2
    in s3

replaceStr :: String -> String -> String -> String
replaceStr _old _new [] = []
replaceStr old new str@(c:cs) =
    if old `isPrefixOf` str
    then new ++ replaceStr old new (drop (length old) str)
    else c : replaceStr old new cs
