{
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
module P where

import           Data.List (isPrefixOf, tails)
import           Data.Maybe (fromMaybe)
import           Text.Read (readMaybe)
import qualified Data.Text as Text
import           Control.Monad.Trans.Except (ExceptT, throwE)
import           Network.HTTP.Types.Status (Status, mkStatus)

import qualified BEL
import           Hh200.Asserts (checkAssert)
import           Hh200.Template (valueParts)
import           Hh200.Types
import           Hh200.Verdict (parseSpec, parseWithin, withFailedSpec)
import           L (Token (..))

}

%name parse script
%tokentype { Token }
%error { parseError }
%token
    d           { DIGITS _ _ }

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

    "Load"              { KW_LOAD _ }
    "Specs"             { KW_SPECS _ }
    spec                { SPEC _ _ }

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
script : crlf opt_load call_items {% checkItemNames $3 `thenE` \cis -> returnE (Script { config = defaultScriptConfig, scriptLoad = $2, scriptAsked = [], callItems = cis, index = emptyDocIndex }) }

-- How many users arrive, and what the whole run must meet. 'Hh200.Scanner'
-- has already refused, at their own positions, entries that mean nothing.
opt_load :: { Maybe Load }
opt_load : {- empty -} { Nothing }
         | "[" "Load" "]" crlf bindings opt_specs {% mkLoad $2 $5 $6 `thenE` \l -> returnE (Just l) }

opt_specs :: { [Token] }
opt_specs : {- empty -} { [] }
          | "[" "Specs" "]" crlf spec_lines { $5 }

-- 'Hh200.Scanner' reads the agreements, the only bindings it lets through.
spec_lines :: { [Token] }
spec_lines : spec crlf            { [$1] }
           | spec_lines spec crlf { $1 ++ [$2] }
           | spec_lines binding   { $1 }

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
response_parts : "HTTP" response_codes crlf opt_expected opt_rsqrs opt_body { ($2, $4, $5, $6) }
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

response_codes :: { [Status] }
response_codes : d                {% statusCode $1 `thenE` \c -> returnE [c] }
               | response_codes d {% statusCode $2 `thenE` \c -> returnE ($1 ++ [c]) }

-- The raw values, for 'verbatim' or 'unquoted'.
bindings :: { [(String, String)] }
bindings : binding          { [$1] }
         | bindings binding { $1 ++ [$2] }

binding :: { (String, String) }
-- A bare name ends its line, so a text line such as @data on stdin@ is a parse
-- error rather than three empty headers.
binding : identifier newline crlf { ($1, "") }
        | identifier ":" newline crlf { ($1, "") }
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
            (d : _) -> nameError d (quote nameTok <> " depends on " <> quote d
                                    <> ", which isn't the name of an earlier item")
            []
                | nameOf nameTok `elem` seen ->
                    nameError nameTok (quote nameTok <> " names two items")
                | otherwise -> fmap (ci :) (go (nameOf nameTok : seen) rest)
    quote t = "\"" <> Text.pack (nameOf t) <> "\""
    nameError t msg = refuse t msg
        "each name is used once, and an item can only depend on items above it"

mkLoad :: Token -> [(String, String)] -> [Token] -> E Load
mkLoad at entries specToks = case (setting "users" >>= parseCount, maybe (Just 0) parseWithin (setting "within")) of
    (Just users, Just within) -> do
        specs <- mapM checkSpec specToks
        returnE Load { loadUsers = users, loadWithin = within, loadSpecs = withFailedSpec specs, loadAgreed = [] }
    _ -> refuse at "[Load] needs a number of users" "write users: 1200, and within: 10s below it"
  where
    setting name = lookup name [ (k, Text.pack (trimQuotes v)) | (k, v) <- entries ]
    checkSpec t = case t of
        SPEC _ s -> either (\(msg, hint) -> refuse t msg hint) returnE (parseSpec (Text.pack s))
        _ -> refuse t "expected a spec" "write failed == 0 or p95 <= 1s"

-- | Refuse an assert line BEL would quietly misread, at its position.
checkAsserts :: [Token] -> E [Text.Text]
checkAsserts = mapM check
  where
    check t = case t of
        LINE _ s -> case checkAssert (Text.pack s) of
            Right _ -> returnE (Text.pack s)
            Left msg -> refuse t ("bad assert: " <> msg)
                "an assert is '>' and one expression, like >jsonpath \"$.id\" == 5"
        _ -> refuse t "expected an assert line" "assert lines start with '>'"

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

-- | An expected status: three digits, not starting with 0.
statusCode :: Token -> E Status
statusCode t = case t of
    DIGITS _ s | length s == 3, take 1 s /= "0", Just n <- readMaybe s -> returnE (mkStatus n "")
    _ -> refuse t "not a status code"
                  "a status code has three digits: HTTP 200, or HTTP 200 201 to accept either"

mkRequest :: String -> LexedUrl -> Maybe RhsDict -> RequestSquares -> Maybe String -> RequestSpec
mkRequest method url mHeaders squares mBody =
    RequestSpec
        { rqMethod = Text.toUpper (Text.pack method)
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
verbatim bs = RhsDict [ (Text.pack k, valueParts (Text.pack v)) | (k, v) <- bs ]

-- | Bindings that stay in the script (@[Vars]@, @[Captures]@, @[Configs]@,
-- expected response headers), where one pair of surrounding double quotes only delimits it.
unquoted :: [(String, String)] -> RhsDict
unquoted bs = verbatim [ (k, trimQuotes v) | (k, v) <- bs ]

-- Strip a leading ':' plus surrounding whitespace.
stripRhs :: String -> String
stripRhs = reverse . dropWhile (== ' ') . reverse . dropWhile (\c -> c == ':' || c == ' ')

-- | Why a token list isn't a script. 'Hh200.Diagnose' words it for the user.
data ParseFailure
    = SyntaxError [Token]
      -- ^ The grammar stopped here: the tokens it couldn't use, empty when
      -- the script ended too early.
    | Refused Token Text.Text Text.Text
      -- ^ It fits the grammar but means nothing: the token at fault, the
      -- message and the hint.
    deriving (Eq, Show)

parseError :: [Token] -> E a
parseError = throwE . SyntaxError

refuse :: Token -> Text.Text -> Text.Text -> E a
refuse t msg hint = throwE (Refused t msg hint)

type E a = ExceptT ParseFailure IO a

thenE :: E a -> (a -> E b) -> E b
thenE = (>>=)

returnE :: a -> E a
returnE = return
}
