{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Hh200.Types
    ( UpperString (..)
    , Snippet (..)
    , snippet
    , RhsDict (..), mtRhsDict
    , mtHM
    , Duration
    , Subject (..)
    , Binding
    , Env
    , TraceEvent (..)
    , Log
    , Script (..)
    , Load (..), Agreement (..), Question (..), Part (..), Phrase (..), quAsked, quPhrases, Spec (..), Bound (..), Limit (..)
    , DocIndex (..), emptyDocIndex
    , SrcPos, SrcSpan (..)
    , DiagCode (..), Diagnostic (..), diagCodeText
    , ScriptConfig (..)
    , DepsClause (..)
    , CallItem (..)
    , RequestSpec (..)
    , ResponseSpec (..)
    , HostInfo (..)
    , LeadKind (..)
    , Lead (..)
    , InternalError (..)
    , HhError (..)
    , defaultScriptConfig
    , defaultDepsClause
    , defaultHostInfo
    , trimQuotes
    , expectUpper, expectUrl
    , showVerb
    , noNews
    , isSensitiveHeader, redactedValue
    , Dat (..)
    , newEnv
    , LexedUrl (..)
    , ResponseSquare (..), rpSquaresNothing
    , RequestSquare (..), RequestSquares (..), rqSquaresNothing, setRequestSquare
    , configTimeout, configEvents, parseDuration, parseCount
    , mkScript, mkCallItem
    ) where

import qualified Data.ByteString.Lazy.Char8 as L8
import qualified Data.HashMap.Strict as HM
import           Text.Read (readMaybe)
import qualified Data.List.NonEmpty as Ls (NonEmpty(..))
import           Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE

import           Network.HTTP.Types.Status (Status)

import qualified BEL


newtype UpperString = UpperString Text
    deriving (Show, Eq)

-- | The input as an 'UpperString', if it's all uppercase ASCII letters.
expectUpper :: Text -> Maybe UpperString
expectUpper s | Text.all (`elem` ['A'..'Z']) s = Just (UpperString s)
expectUpper _ = Nothing

newtype UrlString = UrlString Text
    deriving (Show, Eq)

expectUrl :: Text -> UrlString
expectUrl s = UrlString s

-- | Script source as UTF-8 bytes. Build one from text with 'snippet'.
newtype Snippet = Snippet L8.ByteString

-- | A script given as text, encoded as UTF-8 so non-Latin-1 characters survive.
snippet :: Text -> Snippet
snippet = Snippet . L8.fromStrict . TE.encodeUtf8

-- | @Name: value@ lines in source order. A name may repeat: a repeated query
-- parameter, form field or header is sent as often as it is written.
--
-- Cookie is a native concept in BEL.
newtype RhsDict = RhsDict [(Text, [BEL.Part])]
    deriving (Show, Eq)

mtRhsDict :: RhsDict
mtRhsDict = RhsDict []

mtHM :: HM.HashMap k v
mtHM = HM.empty

type Duration = Int

newtype Subject = Subject Text
    deriving (Show, Eq)

type Binding = (Text, [BEL.Part])

type Env = BEL.Env -- = HM.HashMap String Aeson.Value
newEnv :: Env
newEnv = BEL.Env { BEL.bindings = HM.empty }

-- | A 1-based source position (line, column), matching Alex's 'AlexPosn'.
type SrcPos = (Int, Int)

-- | A half-open source span: inclusive start, exclusive end (1-based).
data SrcSpan = SrcSpan
  { spanStart :: SrcPos
  , spanEnd   :: SrcPos
  } deriving (Show, Eq)

-- | Lightweight semantic index attached to a parsed 'Script': source spans for
-- capture definitions and @{{name}}@ usages, so LSP features (go-to-definition,
-- references) don't have to re-lex the text.
data DocIndex = DocIndex
  { ixCaptures :: [(Text, SrcSpan)]
  , ixUsages   :: [(Text, SrcSpan)]
  } deriving (Show, Eq)

emptyDocIndex :: DocIndex
emptyDocIndex = DocIndex [] []

-- | Kind of a script diagnostic (lexical or parse failure).
data DiagCode = LexicalError | ParseError
  deriving (Eq, Show)

-- | A structured diagnostic with a 1-based source span. Shared by the CLI,
-- LSP, MCP, and runner error paths so they don't each re-derive positions.
data Diagnostic = Diagnostic
  { diagSpan    :: SrcSpan
  , diagCode    :: DiagCode
  , diagMessage :: Text
  , diagHint    :: Text
  } deriving (Eq, Show)

-- | Wire-format code name (matches the MCP @validate_script@ output).
diagCodeText :: DiagCode -> Text
diagCodeText LexicalError = "lexical_error"
diagCodeText ParseError    = "parse_error"

data TraceEvent
  = ScriptStart Int
  | ItemStart Text
  | HttpError Text
  | HttpStatus Int
  | CapturesStart Int
  | Captured Text
  | AssertsFailed
  | AssertsPassed
    deriving (Show, Eq)

type Log = [TraceEvent]


data Script = Script
  { config :: ScriptConfig
  , scriptLoad :: Maybe Load  -- ^ @[Load]@ and @[Specs]@: a run that ends with a verdict
  , scriptAsked :: [Question] -- ^ the quotes of a @.hhs.md@ document
  , callItems :: [CallItem]
  , index :: DocIndex
  } deriving (Show)

-- | A quote of whoever asked for the test.
newtype Question = Question { quParts :: [Part] }
  deriving (Show, Eq)

data Part = Words Text | Linked Phrase
  deriving (Show, Eq)

-- | The quote without its links.
quAsked :: Question -> Text
quAsked q = Text.concat [ case part of { Words t -> t; Linked p -> phText p } | part <- quParts q ]

quPhrases :: Question -> [Phrase]
quPhrases q = [ p | Linked p <- quParts q ]

-- | Words of a question, and the names of the @[Load]@ and @[Specs]@ lines
-- that stand for them.
data Phrase = Phrase
  { phText  :: Text
  , phAbout :: [Text]
  } deriving (Show, Eq)

-- | @[Load]@: users who each run the script once, their starts spread evenly
-- over a time window.
data Load = Load
  { loadUsers  :: Int
  , loadWithin :: Int     -- ^ microseconds; 0 starts everyone at once
  , loadSpecs  :: [Spec]  -- ^ what the whole run must meet
  , loadAgreed :: [(Text, Agreement)]  -- ^ by @users@, @within@ or a spec's text
  } deriving (Show, Eq)

-- | An @agreed:@ line, about the line above it.
data Agreement = Agreement
  { agValue :: Text        -- ^ what was agreed to, which the line may no longer say
  , agBy    :: Maybe Text
  , agAt    :: Text        -- ^ as written
  } deriving (Show, Eq)

-- | One line of @[Specs]@, with its text as written.
data Spec
  = FailedSpec Text Bound Limit       -- ^ users whose script failed
  | PercentileSpec Text Int Bound Int -- ^ response times, in microseconds
  deriving (Show, Eq)

data Bound = AtMost | Below
  deriving (Show, Eq)

data Limit = Users Int | PercentOfUsers Int
  deriving (Show, Eq)

mkScript :: [CallItem] -> Script
mkScript cs = Script
  { config = ScriptConfig { }
  , scriptLoad = Nothing
  , scriptAsked = []
  , callItems = cs
  , index = emptyDocIndex
  }

mkCallItem :: CallItem
mkCallItem = CallItem
  { ciDeps = []
  , ciName = "default"
  , ciRequestSpec = RequestSpec
    { rqMethod = "GET"
    , rqSquares = rqSquaresNothing
    , rqUrl = LexedUrlFull "http://localhost:9999/echo"
    , rqHeaders = mtRhsDict
    , rqBody = ""
    }
  , ciResponseSpec = Nothing
  }

data ScriptConfig = ScriptConfig
  { retries :: Int
  , maxDuration :: Maybe Duration
  , subjects :: Ls.NonEmpty Subject
  -- ??: ScriptConfig definition and its derivatives mean very little until some of them are used in one of Execution modes.
  , useTls :: Maybe Bool
  } deriving (Show, Eq)

data DepsClause = DepsClause
  { deps :: [Text]
  , itemName :: Text
  }

data CallItem = CallItem
  { ciDeps ::         [Text]
  , ciName ::         Text
  , ciRequestSpec ::  RequestSpec
  , ciResponseSpec :: Maybe ResponseSpec
  } deriving (Show)

data LexedUrl =
    LexedUrlFull Text
  | LexedUrlSegments [BEL.Part]
    deriving (Show, Eq)

data RequestSquare =
    RequestSquareConfigs RhsDict
  | RequestSquareQuery RhsDict
  | RequestSquareForm RhsDict
  | RequestSquareMultipart RhsDict
  | RequestSquareCookies RhsDict
  -- | Bindings evaluated before the request is built (phase 1).
  | RequestSquareVars RhsDict
    deriving (Show)

data ResponseSquare =
    ResponseSquareAsserts [Text]
  | ResponseSquareCaptures RhsDict
    deriving (Show)

data RequestSpec = RequestSpec
  { rqMethod ::  Text
  -- The request's square blocks, at most one of each kind.
  , rqSquares :: RequestSquares
  , rqUrl ::     LexedUrl
  , rqHeaders :: RhsDict
  , rqBody ::    Text
  -- , rqDelay ::   Int  -- ??: think time default is 0. here vs at CallItem will be clear if/when implemented.
                         -- a CallItem that sleeps as a delay statement is also planned
  } deriving (Show)

-- | A request's square blocks, at most one of each kind. A later block of the
-- same kind replaces an earlier one.
data RequestSquares = RequestSquares
  { sqConfigs   :: Maybe RequestSquare
  , sqQuery     :: Maybe RequestSquare
  , sqForm      :: Maybe RequestSquare
  , sqMultipart :: Maybe RequestSquare
  , sqCookies   :: Maybe RequestSquare
  , sqVars      :: Maybe RequestSquare
  } deriving (Show)

-- | @[Configs]@ @timeout@, in microseconds.
configTimeout :: RequestSquares -> Maybe Int
configTimeout sqs = configSetting "timeout" sqs >>= parseDuration

-- | @[Configs]@ @events@: how many server-sent events to read.
configEvents :: RequestSquares -> Maybe Int
configEvents sqs = configSetting "events" sqs >>= parseCount

-- | The last value given for a setting.
configSetting :: Text -> RequestSquares -> Maybe Text
configSetting name sqs = case sqConfigs sqs of
    Just (RequestSquareConfigs (RhsDict d)) -> case reverse [ v | (k, [BEL.R v]) <- d, k == name ] of
        v : _ -> Just v
        [] -> Nothing
    _ -> Nothing

-- | A whole number from 1 to a million.
parseCount :: Text -> Maybe Int
parseCount t
    | not (Text.null t), Text.all (`elem` ['0' .. '9']) t
    , Just n <- readMaybe (Text.unpack t) :: Maybe Integer, n >= 1, n <= 1000000 = Just (fromInteger n)
    | otherwise = Nothing

-- | @500ms@, @60s@ or @2m@ in microseconds; more than nothing, and at most a
-- day.
parseDuration :: Text -> Maybe Int
parseDuration t = do
    let (digits, unit) = Text.span (`elem` ['0' .. '9']) t
    perUnit <- lookup unit [("ms", 1000), ("s", 1000000), ("m", 60000000)]
    n <- readMaybe (Text.unpack digits) :: Maybe Integer
    let micros = n * perUnit
    if micros > 0 && micros <= 86400 * 1000000 then Just (fromInteger micros) else Nothing

rqSquaresNothing :: RequestSquares
rqSquaresNothing = RequestSquares Nothing Nothing Nothing Nothing Nothing Nothing

-- | Put a square block into its slot.
setRequestSquare :: RequestSquare -> RequestSquares -> RequestSquares
setRequestSquare sq sqs = case sq of
    RequestSquareConfigs _   -> sqs { sqConfigs   = Just sq }
    RequestSquareQuery _     -> sqs { sqQuery     = Just sq }
    RequestSquareForm _      -> sqs { sqForm      = Just sq }
    RequestSquareMultipart _ -> sqs { sqMultipart = Just sq }
    RequestSquareCookies _   -> sqs { sqCookies   = Just sq }
    RequestSquareVars _      -> sqs { sqVars      = Just sq }

rpSquaresNothing :: (Maybe ResponseSquare, Maybe ResponseSquare)
rpSquaresNothing = (Nothing, Nothing)

data ResponseSpec = ResponseSpec
  { rpStatuses :: [Status]

  -- Static array of hh200 square blocks: Captures, Asserts, Output
  -- [Asserts] List of untyped expr line, input for evaluator.
  , rpSquares :: (Maybe ResponseSquare, Maybe ResponseSquare)

  -- Response and representation headers.
  , rpResponseHeaders :: RhsDict
  , rpBody :: Text
  }
  deriving (Show)

-- Host computer info: /etc/resolv.conf, execution time,
data HostInfo = HostInfo
  { hiHh200Conf ::   Maybe ScriptConfig
  , hiHostname ::    Maybe Text
  , hiOs ::          Maybe Text
  , hiArch ::        Maybe Text
  , hiUptime ::      Maybe Text
  } deriving (Show, Eq)

data LeadKind = Normal | Debug | Non
    deriving (Show, Eq)

-- Everything one could ask for when debugging a failing script.
data Lead = Lead
  { leadKind ::        LeadKind
  , firstFailing ::    Maybe CallItem
  , hostInfo ::        HostInfo
  , interpreterInfo :: (Env, Log)
  , echoScript ::      Maybe Script
  }

data InternalError = OutOfBounds
                   | Todo
    deriving (Show, Eq)

data HhError = LibError
             | SystemError
             | PointableError
    deriving (Show)


defaultScriptConfig :: ScriptConfig
defaultScriptConfig = ScriptConfig
  { retries = 0
  , maxDuration = Nothing
  , subjects = (Subject "a") Ls.:| []
  , useTls = Nothing
  }

defaultDepsClause :: DepsClause
defaultDepsClause = DepsClause { deps = [], itemName = "" }

defaultHostInfo :: HostInfo
defaultHostInfo = HostInfo
  { hiHh200Conf = Nothing
  , hiHostname = Nothing
  , hiOs = Nothing
  , hiArch = Nothing
  , hiUptime = Nothing
  }

showVerb :: UpperString -> Text
showVerb (UpperString s) = s

noNews :: Lead -> Bool
noNews (Lead { leadKind = Non }) = True
noNews _ = False

-- | Header names whose values carry credentials and must not be printed or
-- persisted. Matched case-insensitively.
isSensitiveHeader :: Text -> Bool
isSensitiveHeader name =
    n `elem` ["authorization", "proxy-authorization", "cookie", "set-cookie"]
    || any (`Text.isSuffixOf` n) ["api-key", "apikey", "-token", "-secret"]
  where
    n = Text.toLower name

-- | What a sensitive header's value is replaced with.
redactedValue :: Text
redactedValue = "[REDACTED]"

data Dat = Dat [(Text, Text, Text)]
    deriving (Show)

--------------------------------------------------------------------------------
-- More lib than app code
--------------------------------------------------------------------------------
-- | Strip one pair of surrounding double quotes. String, not Text: the
-- lexer and parser work on Alex's String tokens.
trimQuotes :: String -> String
trimQuotes s =
  case s of
    ('"':xs) -> case reverse xs of
                  ('"':ys) -> reverse ys
                  _        -> s
    _        -> s
