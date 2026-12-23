{
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
module P where

import           Data.List (intercalate, isPrefixOf, tails)
import           Data.Maybe (fromMaybe)
import qualified Data.Text as Text
import           Control.Monad.Trans.Except (ExceptT, throwE)
import           Network.HTTP.Types.Status (Status, mkStatus)

import qualified BEL
import           Hh200.Asserts (checkAssert)
import           Hh200.Types
import           L (AlexPosn (..), Token (..))

}

%name parse script
%tokentype { Token }
%error { parseError }
%token
    d           { DIGITS _ $$ }

    identifier  { IDENTIFIER _ $$ }


    newline     { LN _ }

    "="         { SEP _ }
    "/"         { SEP _ }
    "."         { SEP _ }
    ","         { SEP _ }
    ":"         { COLON _ }
    "\""        { QUOTE _ }
    "{"         { BRACE_OPN _ }
    "}"         { BRACE_CLS _ }
    "("         { PAREN_OPN _ }
    ")"         { PAREN_CLS _ }
    "["         { LIST_OPN _ }
    "]"         { LIST_CLS _ }
    "then"      { KW_THEN _ }
    "HTTP"      { KW_HTTP _ }

    "Configs"           { KW_CONFIGS _ }
    "Query"             { KW_QUERY _ }
    "FormParams"        { KW_FORM _ }
    "Form"              { KW_FORM _ }
    "MultipartFormData" { KW_MULTIPART _ }
    "Cookies"           { KW_COOKIES _ }
    "Vars"              { KW_VARS _ }

    "Captures"  { KW_CAPTURES _ }
    "Asserts"   { KW_ASSERTS _ }

    method      { METHOD _ $$ }

    url_proto   { URL _ $$ }
    s           { QUOTED _ _ }
    braced      { BRACE_ENCLOSED _ $$ }
    text_block  { TEXT_BLOCK _ _ $$ }
    rhs         { RHS _ $$ }


    line        { LINE _ _ }


%monad { E } { thenE } { returnE }

%%


script :: { Script }
script : crlf call_items {% checkItemNames $2 `thenE` \cis -> returnE (Script { config = defaultScriptConfig, callItems = cis, index = emptyDocIndex }) }

call_items :: { [(CallItem, Maybe NameClause)] }
call_items : call_item crlf            { [$1] }
           | call_items call_item crlf { $1 ++ [$2] }

-- A call item's name and dependencies may sit on the line(s) above its
-- request or on the same line. The name tokens are kept for 'checkItemNames'.
call_item :: { (CallItem, Maybe NameClause) }
call_item : deps_clause crlf request response { (namedItem $1 $3 (Just $4), Just $1) }
          | deps_clause crlf request          { (namedItem $1 $3 Nothing, Just $1) }
          | request response             { (CallItem { ciDeps = [], ciName = "", ciRequestSpec = $1, ciResponseSpec = Just $2 }, Nothing) }
          | request                      { (CallItem { ciDeps = [], ciName = "", ciRequestSpec = $1, ciResponseSpec = Nothing }, Nothing) }

deps_clause :: { NameClause }
deps_clause : deps "then" s { NameClause $1 $3 }
            | s             { NameClause [] $1 }

deps :: { [Token] }
deps : s      { [$1] }
     | deps s { $1 ++ [$2] }

-- The @opt_*@ productions make the trailing parts of a request/response
-- optional. Combined with the empty-matchable 'crlf', this yields shift/reduce
-- conflicts (Happy resolves them by shifting, which greedily consumes newlines
-- and parses each optional part correctly); they are benign.
request :: { RequestSpec }
request : method url crlf opt_bindings opt_sqrs opt_body crlf { mkRequest $1 $2 $4 $5 $6 }
        |        url crlf opt_bindings opt_sqrs opt_body crlf { mkRequest "GET" $1 $3 $4 $5 }

opt_bindings :: { Maybe RhsDict }
opt_bindings : {- empty -} { Nothing }
             | bindings    { Just (verbatim $1) }

opt_sqrs :: { RequestSquares }
opt_sqrs : {- empty -}  { rqSquaresNothing }
         | request_sqrs { $1 }

opt_body :: { Maybe String }
opt_body : {- empty -} { Nothing }
         | braced      { Just $1 }
         | text_block  { Just $1 }

request_sqrs :: { RequestSquares }
request_sqrs : request_sqrs request_sqr crlf { setRequestSquare $2 $1 }
             | request_sqr crlf              { setRequestSquare $1 rqSquaresNothing }

request_sqr :: { RequestSquare }
request_sqr : "[" "Configs" "]" crlf bindings           { RequestSquareConfigs (unquoted $5) }
            | "[" "Query" "]" crlf bindings             { RequestSquareQuery (verbatim $5) }
            | "[" "FormParams" "]" crlf bindings        { RequestSquareForm (verbatim $5) }
            | "[" "Form" "]" crlf bindings              { RequestSquareForm (verbatim $5) }
            | "[" "MultipartFormData" "]" crlf bindings { RequestSquareMultipart (verbatim $5) }
            | "[" "Cookies" "]" crlf bindings           { RequestSquareCookies (verbatim $5) }
            | "[" "Vars" "]" crlf bindings              { RequestSquareVars (unquoted $5) }

url :: { LexedUrl }
url : url_proto { if hasBalancedMustache $1 then
                      LexedUrlSegments (BEL.partitions (Text.pack $1))
                  else
                      LexedUrlFull (Text.pack $1) }

response :: { ResponseSpec }
response : response_parts crlf { mkResponse $1 }

response_parts :: { ([Status], Maybe RhsDict, (Maybe ResponseSquare, Maybe ResponseSquare), Maybe String) }
response_parts : "HTTP" response_codes crlf opt_expected opt_rsqrs opt_body { (map statusFrom $2, $4, $5, $6) }
               | bindings opt_rsqrs opt_body                              { ([], Just (unquoted $1), $2, $3) }
               | response_sqrs opt_body                                   { ([], Nothing, $1, $2) }
               | braced                                                   { ([], Nothing, rpSquaresNothing, Just $1) }

opt_expected :: { Maybe RhsDict }
opt_expected : {- empty -} { Nothing }
             | bindings    { Just (unquoted $1) }

opt_rsqrs :: { (Maybe ResponseSquare, Maybe ResponseSquare) }
opt_rsqrs : {- empty -}   { rpSquaresNothing }
          | response_sqrs { $1 }

response_sqrs :: { (Maybe ResponseSquare, Maybe ResponseSquare)}
response_sqrs : response_sqrs response_sqr crlf { setResponseSquare $2 $1 }
              | response_sqr crlf               { initResponseSquare $1 }

response_sqr :: { ResponseSquare }
response_sqr : "[" "Captures" "]" crlf bindings { ResponseSquareCaptures (unquoted $5) }
             | response_asserts                 {% checkAsserts $1 `thenE` \ls -> returnE (ResponseSquareAsserts ls) }

response_asserts :: { [Token] }
response_asserts : "[" "Asserts" "]" crlf expr_lines { $5 }
                 | "[" "Asserts" "]" crlf            { [] }

expr_lines :: { [Token] }
expr_lines : line crlf            { [$1] }
           | expr_lines line crlf { ($1 ++ [$2]) }

response_codes :: { [Int] }
response_codes : d                { [read $1] }
               | response_codes d { $1 ++ [read $2] }

-- The raw values, for 'verbatim' or 'unquoted'.
bindings :: { [(String, String)] }
bindings : binding          { [$1] }
         | bindings binding { $1 ++ [$2] }

binding :: { (String, String) }
-- A bare name ends its line, so a text line such as @data on stdin@ is a parse
-- error rather than three empty headers.
binding : identifier newline crlf { ($1, "") }
        | identifier s crlf   { ($1, trimQuotes (quotedText $2)) }
        | identifier rhs crlf { ($1, stripRhs $2) }

crlf :: { () }
crlf : {- empty -}  { }
     | crlf newline { }


{

-- | A call item's dependencies and name, as the quoted tokens they were
-- written with (for error positions).
data NameClause = NameClause [Token] Token

quotedText :: Token -> String
quotedText (QUOTED _ t) = t
quotedText _ = ""

nameOf :: Token -> String
nameOf = trimQuotes . quotedText

namedItem :: NameClause -> RequestSpec -> Maybe ResponseSpec -> CallItem
namedItem (NameClause depToks nameTok) rq rp =
    CallItem { ciDeps = map (Text.pack . nameOf) depToks, ciName = Text.pack (nameOf nameTok), ciRequestSpec = rq, ciResponseSpec = rp }

-- | Items run in file order, so a dependency must name an earlier item, and
-- names must be unique. The error points at the offending name.
checkItemNames :: [(CallItem, Maybe NameClause)] -> E [CallItem]
checkItemNames = go []
  where
    go _ [] = returnE []
    go seen ((ci, Nothing) : rest) = fmap (ci :) (go seen rest)
    go seen ((ci, Just (NameClause depToks nameTok)) : rest) =
        case [ d | d <- depToks, nameOf d `notElem` seen ] of
            (d : _) -> nameError d ("\"" ++ nameOf nameTok ++ "\" depends on \"" ++ nameOf d
                                    ++ "\", which isn't the name of an earlier item")
            []
                | nameOf nameTok `elem` seen ->
                    nameError nameTok ("\"" ++ nameOf nameTok ++ "\" names two items")
                | otherwise -> fmap (ci :) (go (nameOf nameTok : seen) rest)
    nameError t msg = case t of
        QUOTED (AlexPn _ l c) _ ->
            failE ("line " ++ show l ++ ", column " ++ show c ++ ": " ++ msg) [t]
        _ -> failE msg [t]

-- | Refuse an assert line BEL would quietly misread, at its position.
checkAsserts :: [Token] -> E [Text.Text]
checkAsserts = mapM check
  where
    check t = case t of
        LINE (AlexPn _ l c) s -> case checkAssert (Text.pack s) of
            Right _ -> returnE (Text.pack s)
            Left msg -> failE ("line " ++ show l ++ ", column " ++ show c ++ ": bad assert `>"
                               ++ s ++ "`: " ++ Text.unpack msg) [t]
        _ -> failE "expected an assert line" [t]

setResponseSquare sq (a, c) = case sq of
    ResponseSquareCaptures _ -> (Just sq, c)
    ResponseSquareAsserts _ ->  (a,       Just sq)
    _                      ->   (a,       c)

initResponseSquare sq = case sq of
    ResponseSquareCaptures _ -> (Just sq, Nothing)
    ResponseSquareAsserts _ ->  (Nothing, Just sq)

hasBalancedMustache :: String -> Bool
hasBalancedMustache s = countOpen > 0 && countOpen == countClose
  where
    braces     = filter (`elem` ['{', '}']) s
    countOpen  = countSub "{{" braces
    countClose = countSub "}}" braces

countSub :: String -> String -> Int
countSub needle = length . filter (isPrefixOf needle) . tails

statusFrom :: Int -> Status
statusFrom n = mkStatus n ""

mkRequest :: String -> LexedUrl -> Maybe RhsDict -> RequestSquares -> Maybe String -> RequestSpec
mkRequest method url mHeaders squares mBody =
    RequestSpec
        { rqMethod = Text.pack method
        , rqUrl = url
        , rqHeaders = fromMaybe mtRhsDict mHeaders
        , rqSquares = squares
        , rqBody = maybe "" Text.pack mBody
        }

mkResponse :: ([Status], Maybe RhsDict, (Maybe ResponseSquare, Maybe ResponseSquare), Maybe String) -> ResponseSpec
mkResponse (statuses, mHeaders, squares, mBody) =
    ResponseSpec
        { rpStatuses = statuses
        , rpResponseHeaders = fromMaybe mtRhsDict mHeaders
        , rpSquares = squares
        , rpBody = maybe "" Text.pack mBody
        }

-- | Bindings that go on the wire (request headers, query, form, cookies), where double
-- quotes are part of the value: @If-None-Match: "abc"@.
verbatim :: [(String, String)] -> RhsDict
verbatim bs = RhsDict [ (Text.pack k, BEL.partitions (Text.pack v)) | (k, v) <- bs ]

-- | Bindings that stay in the script (@[Vars]@, @[Captures]@, @[Configs]@,
-- expected response headers), where one pair of surrounding double quotes only delimits it.
unquoted :: [(String, String)] -> RhsDict
unquoted bs = verbatim [ (k, trimQuotes v) | (k, v) <- bs ]

-- Strip a leading ':' plus surrounding whitespace.
stripRhs :: String -> String
stripRhs = reverse . dropWhile (== ' ') . reverse . dropWhile (\c -> c == ':' || c == ' ')

parseError :: [Token] -> E a
parseError tokens = failE ("Parse error on tokens:\n" ++ prettyTokens tokens) tokens

prettyTokens :: [Token] -> String
prettyTokens = intercalate "\n" . map (("  " ++) . prettyToken) . take 10

prettyToken :: Token -> String
prettyToken t = case t of
    LN p           -> "LN " ++ showPos p
    DIGITS p s     -> "DIGITS " ++ showPos p ++ " " ++ show s
    IDENTIFIER p s -> "IDENTIFIER " ++ showPos p ++ " " ++ show s
    SEP p          -> "SEP " ++ showPos p
    METHOD p s     -> "METHOD " ++ showPos p ++ " " ++ show s
    VERSION p s    -> "VERSION " ++ showPos p ++ " " ++ show s
    BRACE_OPN p    -> "BRACE_OPN " ++ showPos p
    BRACE_CLS p    -> "BRACE_CLS " ++ showPos p
    PAREN_OPN p    -> "PAREN_OPN " ++ showPos p
    PAREN_CLS p    -> "PAREN_CLS " ++ showPos p
    LIST_OPN p     -> "LIST_OPN " ++ showPos p
    LIST_CLS p     -> "LIST_CLS " ++ showPos p
    COLON p        -> "COLON " ++ showPos p
    QUOTE p        -> "QUOTE " ++ showPos p
    KW_THEN p      -> "KW_THEN " ++ showPos p
    KW_HTTP p      -> "KW_HTTP " ++ showPos p
    KW_CONFIGS p   -> "KW_CONFIGS " ++ showPos p
    KW_CAPTURES p  -> "KW_CAPTURES " ++ showPos p
    KW_ASSERTS p   -> "KW_ASSERTS " ++ showPos p
    URL p s        -> "URL " ++ showPos p ++ " " ++ show s
    QUOTED p s     -> "QUOTED " ++ showPos p ++ " " ++ show s
    BRACED p s     -> "BRACED " ++ showPos p ++ " " ++ show s
    BRACE_ENCLOSED p s -> "BRACE_ENCLOSED " ++ showPos p ++ " " ++ show s
    TEXT_BLOCK p _ s -> "TEXT_BLOCK " ++ showPos p ++ " " ++ show s
    RHS p s        -> "RHS " ++ showPos p ++ " " ++ show s
    JSONPATH p s   -> "JSONPATH " ++ showPos p ++ " " ++ show s
    LINE p s       -> "LINE " ++ showPos p ++ " " ++ show s
    KW_COOKIES p -> "KW_COOKIES " ++ showPos p
    KW_VARS p -> "KW_VARS " ++ showPos p
    KW_QUERY p -> "KW_QUERY " ++ showPos p
    KW_FORM p -> "KW_FORM " ++ showPos p
    KW_MULTIPART p -> "KW_MULTIPART " ++ showPos p
    EOF p          -> "EOF " ++ showPos p

showPos :: AlexPosn -> String
showPos (AlexPn _ l c) = "(" ++ show l ++ ":" ++ show c ++ ")"


type E a = ExceptT (String, [Token]) IO a

thenE :: E a -> (a -> E b) -> E b
thenE = (>>=)

returnE :: a -> E a
returnE = return

failE :: String -> [Token] -> E a
failE err tokens = throwE (err, tokens)
}
