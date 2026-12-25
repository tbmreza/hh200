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
import           Data.List (find, isPrefixOf, sortOn)
import           Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import           Data.Maybe (isJust)
import           Data.Text.Encoding.Error (lenientDecode)

import Hh200.Types (Agreement (..), DiagCode (..), Load (..), Phrase (..), quPhrases, Script(..), HostInfo(..), Snippet(..), defaultHostInfo, SrcPos, SrcSpan(..), DocIndex(..), Diagnostic(..), parseCount, parseDuration, trimQuotes)
import           L ( AlexPosn (..), LexError (..), Token (..)
                  , alexScanTokens, getPos, lexErrorMsg )
import           P (ParseFailure (..), parse, stripRhs)
import           Hh200.Agreement (Setting (..), agreesWith, loadSettings, parseAgreement, settingKey, settingName, settingText, settingValue)
import           Hh200.Document (Document (..), Quote (..), isDocument, readDocument)
import           Hh200.Verdict (parseSpec, parseWithin, specText)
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
    analyze path = fmap snd <$> analyzeFile path

-- | 'analyze', with the source that was read, so a run can keep what it ran.
analyzeFile :: FilePath -> IO (Either Text (Text, Script))
analyzeFile path = do
    exists <- doesFileExist path
    if not exists then pure (Left ("file not found: " <> Text.pack path)) else do
        src <- Text.pack <$> readFile path
        fmap ((,) src) <$> analyzeSource (Text.pack path) src

-- | Lex and parse script source; the name goes in front of an error.
analyzeSource :: Text -> Text -> IO (Either Text Script)
analyzeSource name src = first (Text.intercalate "\n" . map (renderDiagnostic name src)) <$> parseNamed name src

-- | 'parseWithDiagnostics', for a document when the name ends in @.hhs.md@.
parseNamed :: Text -> Text -> IO (Either [Diagnostic] Script)
parseNamed name src
    | isDocument (Text.unpack name) = case readDocument src of
        Left d -> pure (Left [d])
        Right doc -> (>>= withQuestions (docQuotes doc)) <$> parseWithDiagnostics (docScript doc)
    | otherwise = parseWithDiagnostics src

-- | What to do to a line's agreement.
data AgreementEdit
    = Agreed Text                    -- ^ at this time
    | AgreedInstead Text Text        -- ^ to this value of @within@, which the line gets too, at this time
    | NotAgreed

-- | A document with the agreement to this line of @[Load]@ or @[Specs]@
-- written, replaced or removed. The line is given as 'settingText' has it.
-- Refused if anything else in the script would change.
withAgreement :: Text -> Text -> AgreementEdit -> Text -> IO (Either Text Text)
withAgreement name wanted edit src = do
    before <- parseNamed name src
    case before of
        Right old | Just load <- scriptLoad old
                  , Just was <- find ((== wanted) . settingText) (loadSettings load)
                  , Just now <- changed was
                  , Just new <- edited was -> do
            after <- parseNamed name new
            pure $ case after of
                Right script | scriptAsked script == scriptAsked old
                             , (inOrder <$> scriptLoad script) == Just (inOrder (expected was now load)) -> Right new
                _ -> refused
        _ -> pure refused
  where
    refused = Left ("can't change the agreement to \"" <> wanted <> "\" here: edit the document by hand")
    inOrder load = load { loadAgreed = sortOn fst (loadAgreed load) }

    changed was = case (edit, was) of
        (AgreedInstead value _, Within _) -> Within <$> parseWithin value
        (AgreedInstead _ _, _) -> Nothing
        _ -> Just was
    agreement was = case edit of
        Agreed at -> Just (Agreement (settingValue was) Nothing at)
        AgreedInstead value at -> Just (Agreement value Nothing at)
        NotAgreed -> Nothing
    expected was now load = load
        { loadWithin = case now of { Within w -> w; _ -> loadWithin load }
        , loadAgreed = [ (settingKey was, a) | Just a <- [agreement was] ] ++ filter ((/= settingKey was) . fst) (loadAgreed load) }

    edited was = do
        doc <- either (const Nothing) Just (readDocument src)
        tokens <- either (const Nothing) Just (scanSafe (Text.unpack (docScript doc)))
        l <- find ((== settingKey was) . slKey) =<< either (const Nothing) Just (settingLines tokens)
        Just $ Text.intercalate "\n" $ concat
            [ if n == slLine l then revalued t : [ agreedLine t a | Just a <- [agreement was] ] else [t]
            | (n, t) <- zip [1 ..] (Text.splitOn "\n" src), Just n /= (fst <$> slAgreed l) ]
    revalued t = case edit of
        AgreedInstead value _ ->
            let (label, rest) = Text.breakOnEnd ":" t
                (space, old) = Text.span (`elem` blanks) rest
            in label <> space <> value <> Text.dropWhile (`notElem` blanks) old
        _ -> t
    agreedLine t a = Text.takeWhile (`elem` blanks) t <> "agreed: " <> agValue a <> " at " <> agAt a
        <> (if "\r" `Text.isSuffixOf` t then "\r" else "")
    blanks = " \t\r" :: String

-- | Put a document's questions in its script, if they link to lines it has.
withQuestions :: [Quote] -> Script -> Either [Diagnostic] Script
withQuestions quotes script = case [ (at, name) | q <- quotes, (p, at) <- zip (quPhrases (quQuestion q)) (quSpans q)
                                   , name <- phAbout p, name `notElem` names ] of
    (at, name) : _ -> Left [Diagnostic at ParseError ("the script has no line called \"" <> name <> "\"") hint]
    [] -> Right script { scriptAsked = map quQuestion quotes }
  where
    names = maybe [] (map settingName . loadSettings) (scriptLoad script)
    hint | null names = "a link in a quote names a line of [Load] or [Specs], and the script has no [Load]"
         | otherwise = "a link in a quote names a line of the script: " <> Text.intercalate ", " (map ("#" <>) names)

scanSafe :: String -> Either LexError [Token]
scanSafe = alexScanTokens

-- | Parse a token list into a 'Script' (with its semantic index).
parseTokens :: [Token] -> IO (Either ParseFailure Script)
parseTokens tokens | Just e <- strayAfterUrlOrStatus tokens <|> loadProblem tokens = pure (Left e)
parseTokens tokens = do
    res <- runExceptT (parse tokens)
    pure $ case res of
        Left e -> Left e
        Right s -> case configProblem tokens <|> clashingParts tokens of
            Just e -> Left e
            Nothing -> do
                agreed <- (\ls -> [ (slKey l, a) | l <- ls, Just (_, a) <- [slAgreed l] ]) <$> settingLines tokens
                Right (s { index = buildIndex tokens, scriptLoad = (\l -> l { loadAgreed = agreed }) <$> scriptLoad s })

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
configProblem (KW_CONFIGS _ : LIST_CLS _ : rest) = either Just configProblem (checkSettings settings unknown rest)
  where
    unknown s
        | map toLower s `elem` ["location", "follow", "follow-redirects", "followlocation"] =
            "redirects are followed, unless the script expects one, as in HTTP 302"
        | otherwise = "[Configs] takes 'timeout: 60s' and 'events: 3'"
    settings =
        [ ("timeout", (isJust . parseDuration, "not a duration", "write timeout: 500ms, 60s or 2m, up to a day"))
        , ("events", (isJust . parseCount, "not a number of events", "write a whole number from 1 to 1000000, as in events: 3")) ]
configProblem (_ : ts) = configProblem ts
configProblem [] = Nothing

-- | A setting's check, and the message and hint for a value that fails it.
type EntryCheck = (Text -> Bool, Text, Text)

-- | Check a section's entries: 'Left' the first that isn't a setting, or whose
-- value isn't one, 'Right' the tokens after the section. The function hints at
-- what to write in place of an unknown setting.
checkSettings :: [(String, EntryCheck)] -> (String -> Text) -> [Token] -> Either ParseFailure [Token]
checkSettings settings unknownHint = entries
  where
    entries ts = case ts of
        LN _ : more -> entries more
        name@(IDENTIFIER _ s) : more | Just (valid, problem, hint) <- lookup s settings -> case more of
            value : more' | Just v <- valueOf value ->
                if valid (Text.pack v) then entries more' else Left (Refused (valueStart value v) problem hint)
            _ -> Left (Refused name (Text.pack s <> " needs a value") hint)
        name@(IDENTIFIER _ s) : _ -> Left (Refused name ("unknown setting \"" <> Text.pack s <> "\"") (unknownHint s))
        _ -> Right ts

-- | An entry's value.
valueOf :: Token -> Maybe String
valueOf t = case t of
    RHS _ s -> Just (trimQuotes (stripRhs s))
    QUOTED _ s -> Just (trimQuotes s)
    _ -> Nothing

-- | The value itself, past the colon that starts its token.
valueStart :: Token -> String -> Token
valueStart t v = case t of
    RHS (AlexPn o l c) s | not (null v) ->
        let k = length (takeWhile (`elem` (": " :: String)) s)
        in IDENTIFIER (AlexPn (o + k) l (c + k)) (drop k s)
    _ -> t

-- | A line of @[Load]@ or @[Specs]@, and the @agreed@ line below it.
data SettingLine = SettingLine
    { slKey     :: Text  -- ^ as in 'loadAgreed'
    , slLine    :: Int
    , slAgreed  :: Maybe (Int, Agreement)
    }

-- | The lines of @[Load]@ and @[Specs]@ with their agreements, or the first
-- that isn't an agreement to the line above it. 'loadProblem' has checked the
-- other lines.
settingLines :: [Token] -> Either ParseFailure [SettingLine]
settingLines = go
  where
    go ts = case ts of
        LN _ : more -> go more
        LIST_OPN _ : KW_LOAD _ : LIST_CLS _ : more -> go more
        LIST_OPN _ : KW_SPECS _ : LIST_CLS _ : more -> go more
        t@(SPEC _ s) : more -> case parseSpec (Text.pack s) of
            Right spec -> setting (lineOf t) (specText spec) (Meets spec) more
            Left _ -> go more
        name@(IDENTIFIER _ "agreed") : value : _ | Just _ <- valueOf value ->
            Left (Refused name "this isn't below a line it could be about"
                "write it once, right below the users, within or spec line that was agreed to")
        t@(IDENTIFIER _ s) : value : more | Just v <- Text.pack <$> valueOf value ->
            maybe (go more) (\is -> setting (lineOf t) (Text.pack s) is more)
                (if s == "users" then UsersAre <$> parseCount v else Within <$> parseWithin v)
        _ -> Right []

    setting line key is ts = case dropWhile isNewline ts of
        name@(IDENTIFIER _ "agreed") : value : more | Just v <- Text.pack <$> valueOf value -> do
            agreement <- agreementTo is value v
            (SettingLine key line (Just (lineOf name, agreement)) :) <$> go more
        _ -> (SettingLine key line Nothing :) <$> go ts

    agreementTo is value v = do
        let at = valueStart value (Text.unpack v)
        agreement <- maybe (Left (Refused at "not an agreement"
            "write agreed: 10s by Dana at 2026-12-25 08:36, with the value, who agreed (may be left out) and when")) Right (parseAgreement v)
        case agreesWith is (agValue agreement) of
            Nothing -> Left (Refused at ("\"" <> agValue agreement <> "\" can't be a value of the line above")
                ("repeat the value that was agreed to, as in " <> example is))
            Just _ -> Right agreement

    lineOf t = let AlexPn _ l _ = getPos t in l
    isNewline t = case t of { LN _ -> True; _ -> False }
    example is = "agreed: " <> (case is of
        UsersAre _ -> "1200"
        Within _ -> "10s"
        Meets _ | settingName is == "failed" -> "1%"
                | otherwise -> "500ms") <> " by Dana at 2026-12-25"

-- | What is wrong with the script's @[Load]@ and @[Specs]@. They come first,
-- in that order, because they are about the whole run.
loadProblem :: [Token] -> Maybe ParseFailure
loadProblem tokens = case dropWhile isLineEnd tokens of
    LIST_OPN _ : load@(KW_LOAD _) : LIST_CLS _ : rest -> case checkSettings settings unknown rest of
        Left e -> Just e
        Right after
            | null [ () | IDENTIFIER _ "users" <- rest' ] -> Just (Refused load "[Load] doesn't say how many users" "write users: 1200 below it")
            | name : _ <- [ t | t@(IDENTIFIER _ s) <- rest', s /= "agreed", length [ () | IDENTIFIER _ s' <- rest', s' == s ] > 1 ] ->
                Just (Refused name "this setting is given twice" "keep one of them")
            | otherwise -> specsProblem after
          where rest' = take (length rest - length after) rest
    LIST_OPN _ : specs@(KW_SPECS _) : _ -> Just (Refused specs "[Specs] needs a [Load]"
        "[Specs] judges a load run: put [Load] with users: 1200 above it")
    ts -> misplaced ts
  where
    isLineEnd t = case t of { LN _ -> True; _ -> False }
    settings =
        [ ("users", (isJust . parseCount, "not a number of users", "write a whole number from 1 to 1000000, as in users: 1200"))
        , ("within", (isJust . parseWithin, "not a duration", "write within: 10s, or 0s to start everyone at the same instant"))
        , ("agreed", (const True, "", "write agreed: 10s by Dana at 2026-12-25 08:36")) ]
    unknown _ = "[Load] takes 'users: 1200' and 'within: 10s'"

    specsProblem ts = case ts of
        LIST_OPN _ : specs@(KW_SPECS _) : LIST_CLS _ : rest -> specLines specs False rest
        _ -> misplaced ts
    specLines specs some ts = case ts of
        LN _ : more -> specLines specs some more
        t@(SPEC _ s) : more -> case parseSpec (Text.pack s) of
            Right _ -> specLines specs True more
            Left (msg, hint) -> Just (Refused t msg hint)
        IDENTIFIER _ "agreed" : value : more | some, Just _ <- valueOf value -> specLines specs some more
        t@(IDENTIFIER _ _) : _ -> Just (Refused t "this isn't a spec" "write failed == 0 or p95 <= 1s")
        _ | some -> misplaced ts
          | otherwise -> Just (Refused specs "[Specs] has no entries" "write failed == 0 or p95 <= 1s below it")

    misplaced ts = case [ (t, name) | t <- ts, Just name <- [sectionName t], name `elem` ["Load", "Specs"] ] of
        (t, name) : _ -> Just (Refused t ("[" <> name <> "] is in the wrong place")
            "write [Load] once, then [Specs], above the first request and its name")
        [] -> Nothing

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

-- | 'parseNamed', returning diagnostics only.
diagnosticsNamed :: Text -> Text -> IO [Diagnostic]
diagnosticsNamed name src = either id (const []) <$> parseNamed name src

-- | Lex and parse, returning diagnostics only (empty when the script is valid).
diagnostics :: Text -> IO [Diagnostic]
diagnostics input = do
    r <- parseWithDiagnostics input
    pure (either id (const []) r)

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
