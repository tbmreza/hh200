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
    , show'
    , trimQuotes
    , expectUpper, expectUrl
    , showVerb
    , noNews
    , present
    , showHeaders
    , isSensitiveHeader, redactedValue
    , showPart
    , showResponse
    , Dat (..)
    , newEnv
    , LexedUrl (..)
    , ResponseSquare (..), rpSquaresNothing
    , RequestSquare (..), RequestSquares (..), rqSquaresNothing, setRequestSquare
    , mkScript, mkCallItem
    ) where

import qualified Data.ByteString.Lazy.Char8 as L8
import           Data.Function (on)
import qualified Data.HashMap.Strict as HM
import           Data.List (sortBy)
import qualified Data.List.NonEmpty as Ls (NonEmpty(..))
import           Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE

import qualified Network.HTTP.Client as HC
import           Network.HTTP.Client (Response(..))
import           Network.HTTP.Types.Status
import           Network.URI (parseURI, uriScheme)

import qualified BEL


newtype UpperString = UpperString String
    deriving (Show, Eq)

-- | __Partial__: Asserts uppercase input.
expectUpper :: String -> UpperString
expectUpper s | all (`elem` ['A'..'Z']) s = UpperString s
expectUpper _ = error "partial function expectUpper"

newtype UrlString = UrlString String
    deriving (Show, Eq)

expectUrl :: String -> UrlString
expectUrl s = UrlString s

-- | Script source as UTF-8 bytes. Build one from text with 'snippet'.
newtype Snippet = Snippet L8.ByteString

-- | A script given as text, encoded as UTF-8 so non-Latin-1 characters survive.
snippet :: String -> Snippet
snippet = Snippet . L8.fromStrict . TE.encodeUtf8 . Text.pack

-- Cookie is a native concept in BEL.
newtype RhsDict = RhsDict (HM.HashMap Text [BEL.Part])
    deriving (Show, Eq)

mtRhsDict = RhsDict HM.empty

mtHM :: HM.HashMap k v
mtHM = HM.empty

type Duration = Int

newtype Subject = Subject String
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
  , diagMessage :: String
  , diagHint    :: String
  } deriving (Eq, Show)

-- | Wire-format code name (matches the MCP @validate_script@ output).
diagCodeText :: DiagCode -> String
diagCodeText LexicalError = "lexical_error"
diagCodeText ParseError    = "parse_error"

data TraceEvent
  = ScriptStart Int
  | ItemStart String
  | HttpError String
  | HttpStatus Int
  | CapturesStart Int
  | Captured String
  | AssertsFailed
  | AssertsPassed
    deriving (Show, Eq)

type Log = [TraceEvent]


data Script = Script
  { config :: ScriptConfig
  , callItems :: [CallItem]
  , index :: DocIndex
  } deriving (Show)

mkScript :: [CallItem] -> Script
mkScript cs = Script
  { config = ScriptConfig { }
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
    -- , rqUrl = "http://localhost:80"
    , rqUrl = LexedUrlFull "http://localhost:9999/echo"
    , rqHeaders = RhsDict HM.empty
    , rqBody = ""
    }
  , ciResponseSpec = Nothing
  }

data ScriptConfig = ScriptConfig
  { retries :: Int
  , maxDuration :: Maybe Duration
  , subjects :: Ls.NonEmpty Subject
  -- , respectUrlInsecureHttp :: Maybe Bool  -- ??: ScriptConfig definition and its derivatives mean very little until some of them are used in one of Execution modes.
  , useTls :: Maybe Bool
  } deriving (Show, Eq)

data DepsClause = DepsClause
  { deps :: [String]
  , itemName :: String
  }

data CallItem = CallItem
  { ciDeps ::         [String]
  , ciName ::         String
  , ciRequestSpec ::  RequestSpec
  , ciResponseSpec :: Maybe ResponseSpec
  } deriving (Show)

data LexedUrl =
    LexedUrlFull String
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
    ResponseSquareAsserts [String]
  | ResponseSquareCaptures RhsDict
    deriving (Show)

data RequestSpec = RequestSpec
  { rqMethod ::  String
  -- The request's square blocks, at most one of each kind.
  , rqSquares :: RequestSquares
  , rqUrl ::     LexedUrl
  , rqHeaders :: RhsDict
  , rqBody ::    String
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
  , rpBody :: String
  }
  deriving (Show)

-- Host computer info: /etc/resolv.conf, execution time,
data HostInfo = HostInfo
  { hiHh200Conf ::   Maybe ScriptConfig
  , hiHostname ::    Maybe String
  , hiOs ::          Maybe String
  , hiArch ::        Maybe String
  , hiUptime ::      Maybe String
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

-- mkLead :: Lead
-- mkLead = Lead
--   { leadKind = Non
--   , firstFailing = Nothing
--   , hostInfo = defaultHostInfo
--   -- , interpreterInfo = (HM.empty, [])
--   , echoScript = Nothing
--   }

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

showVerb :: UpperString -> String
showVerb (UpperString s) = s

noNews :: Lead -> Bool
noNews (Lead { leadKind = Non }) = True
noNews _ = False

-- Pretty-print, with credential-bearing request headers redacted.
present :: CallItem -> String
present cg =
    let rs = ciRequestSpec cg
    -- in rqMethod rs ++ " " ++ lexedUrl rs  -- ??
    in rqMethod rs ++ " "
       ++ (showHeaders $ redactRhsDict $ rqHeaders rs)
       ++ "\n" ++ (rqBody rs)
       ++ (showResponse $ ciResponseSpec cg) ++ "\n"

showHeaders :: RhsDict -> String
showHeaders (RhsDict hm) = concatMap fmt $ sortBy (compare `on` fst) $ HM.toList hm
    where
    fmt (k, v) = Text.unpack $ Text.cons '\n' k <> Text.pack (": " ++ unwords (map showPart v))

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

redactRhsDict :: RhsDict -> RhsDict
redactRhsDict (RhsDict hm) = RhsDict (HM.mapWithKey redact hm)
  where
    redact k v
        | isSensitiveHeader k = [BEL.R redactedValue]
        | otherwise           = v

showPart :: BEL.Part -> String
showPart (BEL.R t) = Text.unpack t
showPart (BEL.L t) = Text.unpack t

showResponse :: Maybe ResponseSpec -> String
showResponse Nothing = ""
showResponse (Just rs) = "\nHTTP " ++ (unwords $ map (show . statusCode) (rpStatuses rs))
    ++ (showHeaders $ rpResponseHeaders rs)

data Dat = Dat [(Text, Text, Text)]
    deriving (Show)

--------------------------------------------------------------------------------
-- More lib than app code
--------------------------------------------------------------------------------
show' :: Text -> String
show' t = trimQuotes $ show t

trimQuotes :: String -> String
trimQuotes s =
  case s of
    ('"':xs) -> case reverse xs of
                  ('"':ys) -> reverse ys
                  _        -> s
    _        -> s
