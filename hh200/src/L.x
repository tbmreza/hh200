{
module L where
}
%wrapper "monadUserState"

$white = [\ \t]
$newline = [\n\r]
$alpha = [a-zA-Z]
$digit = [0-9]

tokens :-
    $white+   ;
    "#".*     ;
    $newline  { endOfLine }
    \\n       { endOfLine }

    -- A name in [Form], [Query] or [MultipartFormData] is whatever the server calls it
    -- (@user.name@, @filter[a]@, @$top@, @options@), up to the colon. Without
    -- "=", so that @to=https://x@ stays an error, and without braces, which
    -- are templates only in values.
    <entries> [$printable # [$white \: = \{ \} \[ \# \" \` > \\]] [$printable # [$white \: = \{ \}]]* / { beforeColon }
              { tok (\p s -> IDENTIFIER p s) }

    [Gg][Ee][Tt]
  | [Pp][Oo][Ss][Tt]
  | [Pp][Uu][Tt]
  | [Dd][Ee][Ll][Ee][Tt][Ee]
  | [Pp][Aa][Tt][Cc][Hh]
  | [Oo][Pp][Tt][Ii][Oo][Nn][Ss]
  | [Hh][Ee][Aa][Dd]
  | [Tt][Rr][Aa][Cc][Ee]
  | [Cc][Oo][Nn][Nn][Ee][Cc][Tt]  { afterMethod }

    \{       { endEntries tokBraceEnclosed }
    \`\`\`   { endEntries tokFencedText }
    -- A one-line text body, @`a=1`@, sent without a newline. "```" is longer
    -- than "``", so a fence still wins.
    \` [$printable # \`]* \`  { endEntries tokInlineText }
    \}       { tok (\p _ -> BRACE_CLS p) }
    \(       { tok (\p _ -> PAREN_OPN p) }
    \)       { tok (\p _ -> PAREN_CLS p) }
    \[       { endEntries (tok (\p _ -> LIST_OPN p)) }
    \]       { tok (\p _ -> LIST_CLS p) }
    :        { tok (\p _ -> COLON p) }
    \"       { tok (\p _ -> QUOTE p) }


    then     { tok (\p _ -> KW_THEN p) }
    HTTP     { endEntries (tok (\p _ -> KW_HTTP p)) }

    -- Only as a section line, so a header may still be called @Load@.
    Load  / { bracketed }  { tok (\p _ -> KW_LOAD p) }
    Specs / { bracketed }  { startSpecs }

    -- A line of [Specs], such as @p95 <= 1s@: a word, then a comparison. Without
    -- ":", "/" and "{", so the first request's line is never read as one.
    <specs> $alpha [$printable # [\# \< \> \= \! \: \/ \{]]* [\< \> \= \!] [$printable # \#]*  { tok (\p s -> SPEC p s) }

    Configs           { tok (\p _ -> KW_CONFIGS p) }
    Query             { startEntries (\p -> KW_QUERY p) }
    FormParams        { startEntries (\p -> KW_FORM p) }
    Form              { startEntries (\p -> KW_FORM p) }
    MultipartFormData { startEntries (\p -> KW_MULTIPART p) }
    Cookies           { tok (\p _ -> KW_COOKIES p) }
    Vars              { tok (\p _ -> KW_VARS p) }

    Captures          { tok (\p _ -> KW_CAPTURES p) }
    Asserts           { tok (\p _ -> KW_ASSERTS p) }

    $digit+  { tok (\p s -> DIGITS p s) }
    [\.\/=]  { tok (\p _ -> SEP p) }

    -- Not any word in http: @http-referer: x@ is a header.
    http s? :\/\/ [$printable # [$newline $white \#]]*  { urlTok }
    http s? \{\{ [$printable # [$newline $white \#]]*   { urlTok }

    -- Right after a method, a URL can also start with a template, as in
    -- @GET {{BASE}}/x@. Only there: elsewhere a line starting with @{@ is a
    -- body, which may itself be a lone @{{BODY}}@. The template may hold
    -- spaces (@{{ BASE }}@); the rest of the URL may not.
    <url> \{\{ [$printable # [\} $newline]]* \}\} [$printable # [$newline $white \#]]*  { urlTok }

    [$alpha \_] [$alpha $digit \- \_]*  { tok (\p s -> IDENTIFIER p s) }

    \" [$printable # \"]* \"  { tok (\p s -> QUOTED p s) }
    <0> \$ $printable+        { tok (\p s -> JSONPATH p s) }
    : $printable+             { tok (\p s -> RHS p s) }

    > $printable+   { tok (\p s -> LINE p (drop 1 s)) }

{

tok :: (AlexPosn -> String -> Token) -> AlexInput -> Int -> Alex Token
tok f (p, _, _, s) len = return (f p (take len s))

-- | A method puts the lexer in the @url@ start code, where a URL may start
-- with a template; the URL or the end of the line puts it back.
afterMethod :: AlexInput -> Int -> Alex Token
afterMethod inp len = alexSetStartCode url >> tok (\p s -> METHOD p s) inp len

urlTok :: AlexInput -> Int -> Alex Token
urlTok inp len = alexSetStartCode 0 >> tok (\p s -> URL p s) inp len

endOfLine :: AlexInput -> Int -> Alex Token
endOfLine inp len = do
    sc <- alexGetStartCode
    if sc == url then alexSetStartCode 0 else pure ()
    tok (\p _ -> LN p) inp len

-- | @[Form]@, @[Query]@ and @[MultipartFormData]@ put the lexer in the @entries@ start code, up to
-- the next section, body, request or @HTTP@ line.
startEntries :: (AlexPosn -> Token) -> AlexInput -> Int -> Alex Token
startEntries t inp len = alexSetStartCode entries >> tok (\p _ -> t p) inp len

-- | @[Specs]@ puts the lexer in the @specs@ start code, up to the next section
-- or request.
startSpecs :: AlexInput -> Int -> Alex Token
startSpecs inp len = alexSetStartCode specs >> tok (\p _ -> KW_SPECS p) inp len

endEntries :: (AlexInput -> Int -> Alex Token) -> AlexInput -> Int -> Alex Token
endEntries action inp len = alexSetStartCode 0 >> action inp len

-- | The word stands alone between square brackets.
bracketed :: user -> AlexInput -> Int -> AlexInput -> Bool
bracketed _ (_, prev, _, _) _ (_, _, _, s) = prev == '[' && take 1 s == "]"

beforeColon :: user -> AlexInput -> Int -> AlexInput -> Bool
beforeColon _ _ _ (_, _, _, s) = take 1 (dropWhile (`elem` " \t") s) == ":"

-- (auto) tokBraceEnclosed, scanBalanced, advancePos  acquire by supporting nested json objects
tokBraceEnclosed :: AlexInput -> Int -> Alex Token
tokBraceEnclosed (p, _, _, s) _ = do
    case scanBalanced 1 False (drop 1 s) "{" of
        Left err -> pure (LEX_ERROR p err)
        Right (res, rest) -> do
            alexSetInput (advancePos p res, if null res then ' ' else last res, [], rest)
            pure (BRACE_ENCLOSED p res)

scanBalanced :: Int -> Bool -> String -> String -> Either String (String, String)
scanBalanced 0 _ s acc = Right (reverse acc, s)
scanBalanced _ _ [] _ = Left "unbalanced braces"
scanBalanced n inStr (c:cs) acc
  | inStr = case c of
      '\\' -> case cs of
                (x:xs) -> scanBalanced n True xs (x:c:acc)
                []     -> Left "escaped EOF"
      '"'  -> scanBalanced n False cs (c:acc)
      _    -> scanBalanced n True  cs (c:acc)
  | otherwise = case c of
      '{' -> scanBalanced (n+1) False cs (c:acc)
      '}' -> scanBalanced (n-1) False cs (c:acc)
      '"' -> scanBalanced n     True  cs (c:acc)
      _   -> scanBalanced n     False cs (c:acc)

-- | A text body between two fence lines, as in Hurl:
--
-- > PUT http://example.com/upload
-- > ```
-- > data on stdin
-- > ```
--
-- The lines between the fences are the body, byte for byte, each with its own
-- line ending, so the body above is @"data on stdin\n"@. The fences must stand
-- alone on their lines (trailing spaces aside). The token keeps the length of
-- its source, fences included, for 'tokenSpan'.
tokFencedText :: AlexInput -> Int -> Alex Token
tokFencedText (p, _, _, s) len = do
    let afterOpen = drop len s
        (openRest, fromEol) = break (`elem` eolChars) afterOpen
    if any (`notElem` blankChars) openRest
        then pure (LEX_ERROR p "a ``` text body starts on the line after the fence")
        else case fencedLines (dropEol fromEol) of
            Nothing -> pure (LEX_ERROR p "unterminated ``` text body (no closing ``` line)")
            Just (body, rest) -> do
                let consumed = take (length s - length rest) s
                alexSetInput (advancePos p consumed, last consumed, [], rest)
                pure (TEXT_BLOCK p (length consumed) body)
  where
    dropEol ('\r':'\n':r) = r
    dropEol ('\n':r)      = r
    dropEol ('\r':r)      = r
    dropEol r             = r

eolChars, blankChars :: String
eolChars = "\r\n"
blankChars = " \t"

-- | A one-line text body between backticks: the text between them, exactly.
tokInlineText :: AlexInput -> Int -> Alex Token
tokInlineText (p, _, _, s) len =
    pure (TEXT_BLOCK p len (take (len - 2) (drop 1 s)))

-- | Split off body lines up to a closing fence line. Returns the body and the
-- input after the fence (from its line ending on).
fencedLines :: String -> Maybe (String, String)
fencedLines = go []
  where
    go _ [] = Nothing
    go acc str =
        let (line, fromEol) = break (`elem` eolChars) str
            (eol, rest) = splitEol fromEol
        in if isFence line
            then Just (concat (reverse acc), fromEol)
            else if null fromEol
                then Nothing
                else go ((line ++ eol) : acc) rest
    isFence l = case dropWhileEnd' (`elem` blankChars) l of
        "```" -> True
        _     -> False
    splitEol ('\r':'\n':r) = ("\r\n", r)
    splitEol ('\n':r)      = ("\n", r)
    splitEol ('\r':r)      = ("\r", r)
    splitEol r             = ("", r)
    dropWhileEnd' f = reverse . dropWhile f . reverse

advancePos :: AlexPosn -> String -> AlexPosn
advancePos p [] = p
advancePos p (c:cs) = advancePos (alexMove p c) cs

data AlexUserState = AlexUserState {
    usCount :: Int
}
alexInitUserState = AlexUserState { usCount = 0 }

alexEOF :: Alex Token
alexEOF = do
    (p, _, _, _) <- alexGetInput
    return (EOF p)

-- | A lexer failure with its source position.
data LexError = LexError AlexPosn String
    deriving (Eq, Show)

-- | Render a lexer error as @lexical error at line N, column M: <reason>@.
lexErrorMsg :: LexError -> String
lexErrorMsg (LexError (AlexPn _ l c) msg) =
    "lexical error at line " ++ show l ++ ", column " ++ show c ++ ": " ++ msg

-- | Scan one token, reporting a typed 'LexError' (with position) instead of
-- the Alex-generated string message. Mirrors the generated 'alexMonadScan'.
scanToken :: Alex (Either LexError Token)
scanToken = do
    inp <- alexGetInput
    sc <- alexGetStartCode
    case alexScan inp sc of
        AlexEOF -> Right <$> alexEOF
        AlexError (pos, _, _, _) -> pure (Left (LexError pos "unexpected character"))
        AlexSkip inp' _len -> alexSetInput inp' >> scanToken
        AlexToken inp' len action -> do
            alexSetInput inp'
            Right <$> action (ignorePendingBytes inp) len

alexScanTokens :: String -> Either LexError [Token]
alexScanTokens str =
    case runAlex str gather of
        Left msg -> Left (LexError alexStartPos msg)  -- unreachable, kept total
        Right r -> r
  where
    gather :: Alex (Either LexError [Token])
    gather = do
        r <- scanToken
        case r of
            Left e -> pure (Left e)
            Right t -> case t of
                LEX_ERROR p msg -> pure (Left (LexError p msg))
                EOF _ -> pure (Right [])
                _ -> do
                    rest <- gather
                    pure (fmap (t :) rest)

data Token =
    LN  AlexPosn  -- (token line terminator)

  | DIGITS      AlexPosn String
  | IDENTIFIER  AlexPosn String

  | SEP      AlexPosn         -- /
  | METHOD   AlexPosn String  -- GET

  | VERSION  AlexPosn String  -- HTTP/1.1


  | BRACE_OPN  AlexPosn
  | BRACE_CLS  AlexPosn
  | PAREN_OPN  AlexPosn
  | PAREN_CLS  AlexPosn
  | LIST_OPN   AlexPosn
  | LIST_CLS   AlexPosn
  | COLON      AlexPosn
  | QUOTE      AlexPosn

  | KW_THEN      AlexPosn
  | KW_HTTP      AlexPosn

  | KW_LOAD      AlexPosn
  | KW_SPECS     AlexPosn
  | KW_CONFIGS   AlexPosn
  | KW_QUERY     AlexPosn
  | KW_FORM      AlexPosn
  | KW_COOKIES   AlexPosn
  | KW_VARS      AlexPosn

  | KW_CAPTURES   AlexPosn
  | KW_ASSERTS    AlexPosn
  | KW_MULTIPART  AlexPosn

  | URL     AlexPosn String  -- $printable excluding #, space, newline, tab and return chars
  | QUOTED  AlexPosn String
  | BRACED  AlexPosn String
  | BRACE_ENCLOSED AlexPosn String
  | TEXT_BLOCK AlexPosn Int String  -- ^ source length (fences included), body
  | RHS     AlexPosn String

  | JSONPATH    AlexPosn String

  | LINE       AlexPosn String
  | SPEC       AlexPosn String  -- p95 <= 1s
  | EOF        AlexPosn
  | LEX_ERROR  AlexPosn String
    deriving (Eq, Show)

-- | Where a token starts.
getPos :: Token -> AlexPosn
getPos t = case t of
    LN p -> p
    DIGITS p _ -> p
    IDENTIFIER p _ -> p
    SEP p -> p
    METHOD p _ -> p
    VERSION p _ -> p
    BRACE_OPN p -> p
    BRACE_CLS p -> p
    PAREN_OPN p -> p
    PAREN_CLS p -> p
    LIST_OPN p -> p
    LIST_CLS p -> p
    COLON p -> p
    QUOTE p -> p
    KW_THEN p -> p
    KW_HTTP p -> p
    KW_LOAD p -> p
    KW_SPECS p -> p
    KW_CONFIGS p -> p
    KW_QUERY p -> p
    KW_FORM p -> p
    KW_COOKIES p -> p
    KW_VARS p -> p
    KW_MULTIPART p -> p
    KW_CAPTURES p -> p
    KW_ASSERTS p -> p
    URL p _ -> p
    QUOTED p _ -> p
    BRACED p _ -> p
    BRACE_ENCLOSED p _ -> p
    TEXT_BLOCK p _ _ -> p
    RHS p _ -> p
    JSONPATH p _ -> p
    LINE p _ -> p
    SPEC p _ -> p
    LEX_ERROR p _ -> p
    EOF p -> p

-- | A token's character offset and source length.
tokenSpan :: Token -> (Int, Int)
tokenSpan t = (offset, len)
    where
    (AlexPn offset _ _) = getPos t
    len = case t of
        LN _ -> 1
        DIGITS _ s -> length s
        IDENTIFIER _ s -> length s
        SEP _ -> 1
        METHOD _ s -> length s
        VERSION _ s -> length s
        BRACE_OPN _ -> 1
        BRACE_CLS _ -> 1
        PAREN_OPN _ -> 1
        PAREN_CLS _ -> 1
        LIST_OPN _ -> 1
        LIST_CLS _ -> 1
        COLON _ -> 1
        QUOTE _ -> 1
        KW_THEN _ -> 4
        KW_HTTP _ -> 4
        KW_LOAD _ -> 4 -- Load
        KW_SPECS _ -> 5 -- Specs
        KW_CONFIGS _ -> 7 -- Configs
        KW_QUERY _ -> 5 -- Query
        KW_FORM _ -> 4 -- Form (also FormParams)
        KW_COOKIES _ -> 7 -- Cookies
        KW_VARS _ -> 4 -- Vars
        KW_MULTIPART _ -> 17 -- MultipartFormData
        KW_CAPTURES _ -> 8 -- Captures
        KW_ASSERTS _ -> 7 -- Asserts
        URL _ s -> length s
        QUOTED _ s -> length s -- includes quotes
        BRACED _ s -> length s -- includes braces
        BRACE_ENCLOSED _ s -> length s
        TEXT_BLOCK _ n _ -> n -- fences included
        RHS _ s -> length s -- includes colon
        JSONPATH _ s -> length s
        LINE _ s -> length s -- includes >
        SPEC _ s -> length s
        LEX_ERROR _ _ -> 1
        EOF _ -> 0
}
