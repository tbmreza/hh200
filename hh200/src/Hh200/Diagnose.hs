{-# LANGUAGE OverloadedStrings #-}

-- | Words a script's lexer and parser failures for the person who wrote it:
-- where, what is wrong, and how to write it instead.
--
-- The lexer and parser only know which character or token they stopped at.
-- This module looks at the tokens around that point and recognises common
-- mistakes, above all the ones that come from knowing curl or hurl. Token
-- names never reach the user; the script's own text does.
module Hh200.Diagnose
    ( diagnoseLexError
    , diagnoseParseFailure
    , renderDiagnostic
    , nameProblem
    , sectionName
    , isHttp
    , isBody
    ) where

import           Data.Char (isAlpha, isAscii, isDigit, isPrint, isSpace, isUpper)
import           Data.List (find, sort)
import           Data.Maybe (listToMaybe)
import           Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import           Data.Text.Encoding.Error (lenientDecode)
import           Network.HTTP.Types.URI (urlEncode)

import           Hh200.Types (DiagCode (..), Diagnostic (..), SrcPos, SrcSpan (..))
import           L (AlexPosn (..), LexError (..), Token (..), getPos, tokenSpan)
import           P (ParseFailure (..))

-- | @error: message@ at a position, the source line with a caret, and a hint.
renderDiagnostic :: Text -> Text -> Diagnostic -> Text
renderDiagnostic name src d = Text.intercalate "\n" $
    [ name <> ":" <> showT line <> ":" <> showT col <> ": error: " <> diagMessage d ]
    ++ excerpt
    ++ [ "  hint: " <> diagHint d | not (Text.null (diagHint d)) ]
  where
    (line, col) = spanStart (diagSpan d)
    gutter = showT line

    excerpt = case drop (line - 1) (sourceLines src) of
        (raw : _) | not (Text.all isSpace raw) ->
            [ "  " <> gutter <> " | " <> shown
            , "  " <> Text.replicate (Text.length gutter) " " <> " | " <> Text.replicate caret " " <> "^" ]
          where (shown, caret) = window (expandTabs raw)
        _ -> []

    -- A one-line JSON body can be very long: show the part around the error.
    window text
        | Text.length text <= widest = (text, col - 1)
        | otherwise =
            let start = max 0 (col - 1 - widest `div` 2)
                cut = Text.take widest (Text.drop start text)
                before = if start > 0 then "..." else ""
                after = if start + widest < Text.length text then "..." else ""
            in (before <> cut <> after, col - 1 - start + Text.length before)
    widest = 100

-- | The lexer counts a tab as reaching the next multiple of 8 columns.
expandTabs :: Text -> Text
expandTabs = Text.concat . go 0 . Text.splitOn "\t"
  where
    go :: Int -> [Text] -> [Text]
    go _ [] = []
    go _ [t] = [t]
    go at (t : ts) =
        let end = at + Text.length t
            pad = 8 - end `mod` 8
        in t : Text.replicate pad " " : go (end + pad) ts

sourceLines :: Text -> [Text]
sourceLines = map (Text.dropWhileEnd (== '\r')) . Text.splitOn "\n"

-- ---------------------------------------------------------------------------
-- What went wrong
-- ---------------------------------------------------------------------------

-- | Where reading stopped.
data Stop
    = AtToken Token
    | AtChar AlexPosn
    | AtEnd

-- | A message and a hint, at another token if the mistake is earlier.
data Finding = Finding (Maybe Token) Text Text

-- | Word a parser failure, given the source and all its tokens.
diagnoseParseFailure :: Text -> [Token] -> ParseFailure -> Diagnostic
diagnoseParseFailure src tokens failure = case failure of
    Refused t msg hint -> Diagnostic (tokenSrcSpan t) ParseError msg hint
    SyntaxError [] -> report ParseError src tokens [] AtEnd
    SyntaxError rest@(t : _) ->
        report ParseError src (take (length tokens - length rest) tokens) rest (AtToken t)

-- | Word a lexer failure, given the source and the tokens before it.
diagnoseLexError :: Text -> [Token] -> LexError -> Diagnostic
diagnoseLexError src before (LexError p msg) = case msg of
    "unexpected character" -> report LexicalError src before [] (AtChar p)
    _ | msg `elem` ["unbalanced braces", "escaped EOF"] ->
        at "this '{' is never closed" "every '{' needs a matching '}', and every '\"' a closing one"
      | otherwise ->
        at (Text.pack msg) "a text body is the lines between two ``` lines, or `text` on one line"
  where
    at = Diagnostic (charSpan (lineCol p)) LexicalError

report :: DiagCode -> Text -> [Token] -> [Token] -> Stop -> Diagnostic
report code src before rest stop = Diagnostic (maybe stopSpan tokenSrcSpan at) code msg hint
  where
    Finding at msg hint = explain src before rest stop stopPos
    stopSpan = case stop of
        AtToken t -> tokenSrcSpan t
        _ -> charSpan stopPos
    stopPos = case stop of
        AtToken t -> lineCol (getPos t)
        AtChar p -> lineCol p
        AtEnd -> maybe (1, 1) (snd . tokenEnds) (listToMaybe (reverse (dropNewlines before)))
    tokenEnds t = let SrcSpan s e = tokenSrcSpan t in (s, e)
    dropNewlines = filter (not . isNewline)

explain :: Text -> [Token] -> [Token] -> Stop -> SrcPos -> Finding
explain src before rest stop (stopLine, stopCol)
    | Just t <- firstOnLine, firstWord == "curl", not (isHeaderLine onLine) =
        Finding (Just t) "this is a curl command, not an hh200 script"
            "write 'METHOD URL', with headers on the lines below; `hh200 --curl FILE --emit-hhs` translates a curl command"
    | Just finding <- sectionProblem = finding
    | Just finding <- unsupportedName = finding
    | Just finding <- emptySection = finding
    | Just t <- misspeltMethod =
        let name = textOf t
        in Finding (Just t) ("unknown method '" <> name <> "'") $
            maybe "" (\m -> "did you mean " <> m <> "? ") (closestMethod name)
            <> "methods are " <> Text.intercalate ", " methods
    | otherwise = case reverse before of
        (METHOD _ m : _) -> afterMethod (Text.pack m)
        (KW_HTTP _ : _) -> afterHttp
        _ | Just "Asserts" <- currentSection, not ended, not (atRequest onLine) ->
                atLineStart "an assert line starts with '>'"
                    ("write >" <> Text.strip lineText)
          | ended -> endedEarly
          | headerWithoutColon -> here
                (if openSection == Nothing then "expected ':' after the header name"
                                              else "expected ':' after the name")
                (if Text.toUpper firstWord == "HTTP"
                    then "the response line is in capitals: HTTP 200"
                    else if openSection == Nothing
                        then "headers are written 'Name: value'; a text body goes between backticks"
                        else "entries are written 'name: value'")
          | AtToken (BRACE_CLS _) <- stop ->
                here "this '}' has no matching '{'" "a JSON body starts with '{' on a line below the URL"
          | AtToken (QUOTE _) <- stop -> here "this '\"' is never closed" "a name is written \"like this\", on one line"
          | null (dropWhile isNewline before) || atLineBeginning -> here ("unexpected '" <> word <> "'") requestShape
          | otherwise -> here ("unexpected '" <> word <> "'") "this doesn't belong here; does it need its own line?"
  where
    here = Finding Nothing
    atLineStart = Finding firstOnLine

    ended = case stop of
        AtEnd -> True
        AtToken t -> isNewline t
        AtChar _ -> False

    lineOf t = fst (lineCol (getPos t))
    beforeOnLine = filter (\t -> lineOf t == stopLine && not (isNewline t)) before
    onLine = beforeOnLine ++ takeWhile (\t -> lineOf t == stopLine && not (isNewline t)) rest
    firstOnLine = listToMaybe onLine
    firstWord = maybe "" textOf firstOnLine
    atLineBeginning = null beforeOnLine
    lineText = case drop (stopLine - 1) (sourceLines src) of
        (l : _) -> expandTabs l
        [] -> ""

    -- The word at the stop, or the character if it isn't a printable one.
    word = case Text.takeWhile (not . isSpace) (Text.drop (stopCol - 1) lineText) of
        w | Text.null w -> "end of line"
          | Text.all isPrint w -> shorten w
          | otherwise -> Text.pack (show (Text.unpack (Text.take 1 w)))
    shorten w = if Text.length w > 60 then Text.take 57 w <> "..." else w

    -- A token's own text, for the ones that keep it.
    textOf t = case t of
        IDENTIFIER _ s -> Text.pack s
        METHOD _ s -> Text.pack s
        _ -> ""

    -- Name: value
    isHeaderLine ts = case ts of
        (_ : RHS _ _ : _) -> True
        _ -> False
    atRequest ts = case ts of
        (METHOD _ _ : _) -> True
        (URL _ _ : _) -> True
        _ -> False

    -- Two words where a header was expected.
    headerWithoutColon = case beforeOnLine of
        [IDENTIFIER _ _] -> True
        [] -> case rest of
            (IDENTIFIER _ _ : next : _) -> inItem && not (isNewline next)
            _ -> False
        _ -> False
    inItem = any isUrl before

    -- WORD URL, where WORD looks meant as a method: it starts the script or
    -- is in capitals, like none of the header names people write.
    misspeltMethod = case onLine of
        (t@(IDENTIFIER _ s) : URL _ _ : _)
            | all isAlpha s, not inItem || all isUpper s || closestMethod (Text.pack s) /= Nothing -> Just t
        _ -> Nothing

    -- The item being read: what follows the last URL.
    itemTokens = reverse (takeWhile (not . isUrl) (reverse before))
    hasResponse = any isHttp itemTokens
    hasBody = any isBody itemTokens
    currentSection = listToMaybe
        [ n | (LIST_OPN _, t) <- reverse (zip itemTokens (drop 1 itemTokens)), Just n <- [sectionName t] ]

    -- [Name] lines.
    sectionProblem = case onLine of
        (open@(LIST_OPN _) : more)
            | not (Text.null bracketed), Text.all isAlpha bracketed -> case () of
                _ | bracketed `elem` runSections -> Nothing
                  | bracketed `notElem` (requestSections ++ responseSections ++ ["FormParams"]) ->
                        Just (Finding (Just open) ("unknown section [" <> bracketed <> "]") (sectionHint bracketed))
                  | bracketed `notElem` responseSections, hasResponse ->
                        Just (Finding (Just open) ("[" <> bracketed <> "] belongs to the request")
                            "move it above the HTTP line")
                  | hasBody, not hasResponse, bracketed `notElem` responseSections ->
                        Just (Finding (Just open) ("[" <> bracketed <> "] comes after the body")
                            "sections go between the headers and the body")
                  | not inItem ->
                        Just (Finding (Just open) ("[" <> bracketed <> "] comes before any request") requestShape)
                  | otherwise -> Nothing
            | inItem, not (null more) || isAtChar ->
                Just (Finding (Just open) "a JSON array body needs backticks around it"
                    "write `[1, 2]`, or put it between two ``` lines; only a { } object can stand alone")
        _ -> Nothing
      where
        isAtChar = case stop of
            AtChar _ -> True
            _ -> False
        bracketed = Text.strip (Text.takeWhile (/= ']') (Text.drop 1 (Text.dropWhile (/= '[') lineText)))

    -- NAME: VALUE in a section, where the name isn't one the lexer reads.
    unsupportedName
        | Just section <- openSection
        , (written, afterName) <- Text.breakOn ":" (Text.strip lineText)
        , Just value <- Text.stripPrefix ":" afterName
        , Text.null value || Text.take 1 value == " "
        , not (Text.null written), Text.take 1 written `notElem` ["[", "`", ">"]
        , "{{" `Text.isPrefixOf` written || not ("{" `Text.isPrefixOf` written)
        , name <- Text.dropAround (== '"') written
        , Just reason <- maybe (if name /= written then Just "names aren't quoted" else Nothing) Just (nameProblem section name) =
            Just $ atLineStart ("'" <> shorten written <> "' can't be a name in [" <> section <> "]: " <> reason) $
                if name /= written && nameProblem section name == Nothing
                    then "write " <> name <> ": " <> shorten (Text.strip value)
                    else otherWay section name (Text.strip value)
        | otherwise = Nothing

    -- The section this line would be an entry of.
    openSection = case break isSectionName (reverse earlier) of
        (since, t : _) | not (any (\x -> isHttp x || isBody x) since) -> sectionName t
        _ -> Nothing
      where
        earlier = filter ((< stopLine) . lineOf) itemTokens
        isSectionName t = sectionName t /= Nothing && sectionName t /= Just "Asserts"

    -- A [Name] line, then no entry but something that can't be one.
    -- [Asserts] may be empty.
    emptySection = case filter (not . isNewline) (reverse before) of
        (LIST_CLS _ : _ : open : _) | Just n <- currentSection, n /= "Asserts", cannotBeEntry ->
            Just (Finding (Just open) ("[" <> n <> "] has no entries")
                "write them as 'name: value' on the lines below, or remove the section")
        _ -> Nothing
    cannotBeEntry = ended || case stop of
        AtToken (LIST_OPN _) -> True
        AtToken t -> atRequest [t] || isHttp t || isBody t
        _ -> False

    afterMethod m
        | ended = here (m <> " needs a URL") ("write it on the same line: " <> m <> " http://localhost:8080/path")
        | "{" `Text.isPrefixOf` word =
            here "this isn't a template" "a variable in a URL is written {{NAME}}"
        | Just noSlashes <- Text.stripPrefix "http:" bare, not ("//" `Text.isPrefixOf` noSlashes) =
            here "a URL starts with http:// or https://" ("write " <> m <> " http://" <> Text.dropWhile (== '/') noSlashes)
        | Just noSlashes <- Text.stripPrefix "https:" bare, not ("//" `Text.isPrefixOf` noSlashes) =
            here "a URL starts with http:// or https://" ("write " <> m <> " https://" <> Text.dropWhile (== '/') noSlashes)
        | "/" `Text.isPrefixOf` bare =
            here "the URL has no host" ("write " <> m <> " http://localhost:8080" <> bare)
        | "http://" `Text.isPrefixOf` bare || "https://" `Text.isPrefixOf` bare =
            here "a URL isn't quoted" ("write " <> m <> " " <> bare)
        | "://" `Text.isInfixOf` bare =
            here "a URL starts with http:// or https://" "hh200 speaks only HTTP"
        | otherwise =
            here "a URL starts with http:// or https://" ("write " <> m <> " http://" <> bare)
      where bare = Text.dropAround (`elem` ("'\"" :: String)) word

    afterHttp
        | "/" `Text.isPrefixOf` word =
            here "the HTTP version isn't written" "a request is just 'METHOD URL', and a response is 'HTTP 200'"
        | otherwise =
            here "expected a status code after HTTP" "write HTTP 200, or HTTP 200 201 to accept either"

    endedEarly = case dropWhile isNewline (reverse before) of
        [] -> here "the script has no request" requestShape
        (QUOTED _ _ : _) | not (isHeaderLine onLine) ->
            here "this name has no request" "write 'METHOD URL' on the line below the name"
        _ | not inItem, any ((== Just "Load") . sectionName) before ->
                here "the script has no request" "write the request the users send below [Load]"
          | otherwise -> here "this line isn't complete" requestShape

-- | Why the lexer doesn't read a word as a name in a section, if it doesn't.
nameProblem :: Text -> Text -> Maybe Text
nameProblem section name = case Text.uncons name of
    Nothing -> Just "it is empty"
    Just (c, _) | section `elem` ["Form", "Query", "MultipartFormData"] -> case Text.find (`elem` (" \t={}" :: String)) name of
        Just bad -> Just ("it has " <> shownChar bad)
        Nothing | c `elem` ("[#\"`>\\" :: String) -> Just ("it starts with " <> shownChar c)
                | otherwise -> Nothing
    _ | Just c <- Text.find (not . inName) name -> Just ("it has " <> shownChar c)
    Just (c, _) | not (isLetter c || c == '_') -> Just ("it starts with " <> shownChar c)
    _ | Text.toUpper name `elem` methods || name `elem` words' -> Just "that word is reserved"
    _ -> Nothing
  where
    isLetter c = isAscii c && isAlpha c
    inName c = isLetter c || isDigit c || c `elem` ("-_" :: String)
    shownChar c
        | c == ' ' = "a space"
        | isPrint c = "'" <> Text.singleton c <> "'"
        | otherwise = "a control character"
    words' = ["then", "HTTP", "FormParams"] ++ requestSections ++ responseSections

-- | How to send an entry whose name a section can't hold.
otherWay :: Text -> Text -> Text -> Text
otherWay section name value = case section of
    "Query" -> "put it in the URL, as in ?" <> pair
    "Form" -> "in place of [Form], send the header Content-Type: application/x-www-form-urlencoded and the body `"
        <> pair <> "`, with '&' between fields"
    "Cookies" -> "send it in a header, as in Cookie: " <> name <> "=" <> brief value
    "MultipartFormData" -> "a part's name can't have a space, '=', '{' or '}' so far, or start with '[' or '#'"
    _ -> "use letters, digits, '-' and '_', and start with a letter or '_'"
  where
    pair = encodeAround name <> "=" <> brief (encodeAround value)
    brief v = if Text.length v > 60 then "..." else v
    encoded = TE.decodeUtf8With lenientDecode . urlEncode True . TE.encodeUtf8
    -- {{NAME}} stays a template.
    encodeAround v = case Text.breakOn "{{" v of
        (before, rest)
            | (inner, after) <- Text.breakOn "}}" rest, not (Text.null after) ->
                encoded before <> inner <> "}}" <> encodeAround (Text.drop 2 after)
            | otherwise -> encoded v

requestShape :: Text
requestShape = "a script is 'METHOD URL', then headers, [Sections] and a body, then 'HTTP 200'"

-- ---------------------------------------------------------------------------
-- Vocabulary
-- ---------------------------------------------------------------------------

methods :: [Text]
methods = ["GET", "POST", "PUT", "PATCH", "DELETE", "HEAD", "OPTIONS", "TRACE", "CONNECT"]

-- | The method a word is a typo of: the same letters in another order, or
-- one letter added, missing or wrong.
closestMethod :: Text -> Maybe Text
closestMethod name = find near methods
  where
    given = Text.toUpper name
    near m = sort (Text.unpack m) == sort (Text.unpack given) || oneEdit m given
    oneEdit a b =
        let (a', b') = maybe (a, b) (\(_, x, y) -> (x, y)) (Text.commonPrefixes a b)
            suffix = maybe 0 (\(s, _, _) -> Text.length s) (Text.commonPrefixes (Text.reverse a') (Text.reverse b'))
        in max (Text.length a') (Text.length b') - suffix <= 1

runSections, requestSections, responseSections :: [Text]
runSections = ["Load", "Specs"]
requestSections = ["Configs", "Query", "Form", "MultipartFormData", "Cookies", "Vars"]
responseSections = ["Captures", "Asserts"]

sectionHint :: Text -> Text
sectionHint name = case Text.toLower name of
    "basicauth" -> "there is no section for it yet; send the header 'Authorization: Basic BASE64'"
    "querystringparams" -> "did you mean [Query]?"
    "multipart" -> "did you mean [MultipartFormData]?"
    "headers" -> "headers have no section: write them right below the URL"
    "body" -> "a body has no section: write it below the headers"
    lower | Just s <- find ((== lower) . Text.toLower) (runSections ++ requestSections ++ responseSections) ->
        "did you mean [" <> s <> "]?"
    _ -> "a request has " <> list requestSections <> "; a response has " <> list responseSections
  where list = Text.intercalate ", " . map (\s -> "[" <> s <> "]")

sectionName :: Token -> Maybe Text
sectionName t = case t of
    KW_LOAD _ -> Just "Load"
    KW_SPECS _ -> Just "Specs"
    KW_CONFIGS _ -> Just "Configs"
    KW_QUERY _ -> Just "Query"
    KW_FORM _ -> Just "Form"
    KW_MULTIPART _ -> Just "MultipartFormData"
    KW_COOKIES _ -> Just "Cookies"
    KW_VARS _ -> Just "Vars"
    KW_CAPTURES _ -> Just "Captures"
    KW_ASSERTS _ -> Just "Asserts"
    _ -> Nothing

isNewline, isUrl, isHttp, isBody :: Token -> Bool
isNewline t = case t of { LN _ -> True; _ -> False }
isUrl t = case t of { URL _ _ -> True; _ -> False }
isHttp t = case t of { KW_HTTP _ -> True; _ -> False }
isBody t = case t of { BRACE_ENCLOSED _ _ -> True; TEXT_BLOCK {} -> True; _ -> False }

-- ---------------------------------------------------------------------------
-- Positions
-- ---------------------------------------------------------------------------

lineCol :: AlexPosn -> SrcPos
lineCol (AlexPn _ l c) = (l, c)

charSpan :: SrcPos -> SrcSpan
charSpan (l, c) = SrcSpan (l, c) (l, c + 1)

-- | A token's span; one that can cover several lines is marked at its start.
tokenSrcSpan :: Token -> SrcSpan
tokenSrcSpan t
    | isBody t || isNewline t = charSpan (l, c)
    | otherwise = SrcSpan (l, c) (l, c + max 1 (snd (tokenSpan t)))
  where (l, c) = lineCol (getPos t)

showT :: Int -> Text
showT = Text.pack . show
