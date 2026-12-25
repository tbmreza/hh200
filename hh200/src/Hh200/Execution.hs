{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE FlexibleContexts #-}

-- | TokenBucketWorkerPool uses this module to execute Scripts.
module Hh200.Execution
  ( runScriptM, runScriptMWith, runScriptFinalEnv, CourierCtx(..), CaptureCtx(..), Exchange(..)
  , AssertionFailure(..)

  , status200
  , ProcM
  , renderHeadersMap
  , renderRequestQuery
  , renderRequestForm
  , renderRequestCookies
  , objectSubset
  , jsonSubset
  , SubsetResult(..)
  , Side(..)
  , experimentalRequestBodyFile'
  , buildRequest
  , applyBody
  , HhRequestBody(..)
  , BodyPart(..)
  , bodyPartToPart
  , renderBody
  , renderJsonBody
  , renderTextBody
  , redactHeader
  , prepareCallItem
  , renderKeepingType
  , unboundNames
  , describeHttpException
  , wasReported
  , localFault
  , plainException
  , Reporter(..)
  , newReporter
  , newReporterWith
  ) where

import           System.IO (hFlush, stderr, hClose, openFile, IOMode(..))
import           Control.Concurrent.MVar (newMVar, withMVar)
import           System.Environment (lookupEnv)
import           System.Timeout (timeout)

import           Control.Exception        (SomeException (..), try, throwIO, Exception, IOException)
import           Control.Concurrent.STM (atomically, TVar, readTVar, writeTVar, TQueue, writeTQueue)
import           Control.Monad.Reader (MonadIO (liftIO), MonadTrans (lift), MonadReader (ask))
import           Control.Monad.State (MonadState (get, put), modify)
import           Control.Monad.Trans.Maybe (MaybeT (runMaybeT))
import           Control.Monad (foldM, forM, mzero)
import qualified Control.Monad.Trans.RWS.Strict as Tf

import           Data.Traversable (for)
import           Data.Char (isAlphaNum, isDigit, isSpace)
import           Data.List (partition)
import           Data.Either (partitionEithers)
import           Data.Int (Int64)
import           Data.Bifunctor (second)
import           Data.Maybe (fromMaybe, isJust, maybeToList)
import           Data.Time.Clock.POSIX (getPOSIXTime)
import           Foreign.C.Error (Errno (..), eADDRNOTAVAIL, eMFILE, eNFILE, eNOBUFS, eNOMEM)
import           GHC.Clock (getMonotonicTime)
import           GHC.IO.Exception (IOException (ioe_errno))
import qualified Data.Text.Encoding as TE
import           Data.Text.Encoding.Error (lenientDecode)
import qualified Data.ByteString.Lazy as BL
import qualified Data.HashMap.Strict as HM
import qualified Data.ByteString.Char8 as BS
import qualified Data.CaseInsensitive as CaseInsensitive
import qualified Data.ByteString.Lazy.Char8 as L8
import           Data.ByteString.Lazy (fromStrict)
import qualified Data.Text as Text
import           Data.Text (Text)
import qualified Data.Text.IO as TIO
import qualified Data.Aeson as Aeson (encode, decode, Value (..))
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Vector as V

import qualified Network.HTTP.Client as HC ( method
                                           , responseTimeout
                                           , responseTimeoutNone
                                           , redirectCount
                                           , secure
                                           , host
                                           , port
                                           , path
                                           , queryString
                                           , requestHeaders
                                           , responseHeaders
                                           , responseBody
                                           , Response
                                           , parseRequest
                                           , requestBody
                                           , shouldStripHeaderOnRedirect
                                           , shouldStripHeaderOnRedirectIfOnDifferentHostOnly
                                           , RequestBody (RequestBodyBS, RequestBodyLBS, RequestBodyBuilder, RequestBodyStream)
                                           , streamFile
                                           )
import qualified Network.HTTP.Client.MultipartFormData as HCMP
import           Network.HTTP.Client.MultipartFormData (partFileSource, formDataBody)
import           Network.HTTP.Types.Status (Status (statusCode, statusMessage), status200)
import           Network.HTTP.Types.URI (urlEncode)
import           Network.HTTP.Types.Header (HeaderName)
import           Network.HTTP.Simple (setRequestBody, setRequestBodyJSON)
import qualified Network.HTTP.Client.Internal as HI

import qualified BEL
import           Hh200.Asserts (assertHolds, checkAssert)
import           Hh200.EventStream (Outcome (..), readEvents)
import qualified Hh200.Http as Http
import qualified Network.HTTP.Client as HCE (HttpException (..), HttpExceptionContent (..))
import           Control.Exception        (displayException, fromException)
import qualified Network.TLS as TLS
import           Hh200.Inputs (FilePolicy, defaultFilePolicy, ScriptInputError (..), readVarValue)
import           Hh200.Database (CapturedRequest (..), RequestRow (..), RequestHeaderRow (..), RequestBodyRow (..))
import           Hh200.Report (failureReport, headerProblem, messageHead, statusProblem)
import           Hh200.Template (Piece (..), Syntax (..), backslashes, pieces, templates)
import           Hh200.Types

-- Set request file body, or no-op if something unexpected happened.
experimentalRequestBodyFile' :: FilePath -> HI.Request -> IO HI.Request
experimentalRequestBodyFile' path req = do
    result <- try @IOException $ do
        handle <- openFile path ReadMode
        hClose handle  -- (auto) just a probe; streamFile will reopen
    pure $ case result of
        Left _err -> req
        Right _  -> setRequestBody (HI.RequestBodyIO (HC.streamFile path)) req

-- | A single multipart part: either a value to send as a file or as text.
data BodyPart =
    BodyPartFile { bpField :: Text, bpPath :: FilePath }
  | BodyPartText { bpField :: Text, bpValue :: Text }
    deriving (Show)

-- | Thrown by 'courseFrom' when a response fails its assertions so callers can
-- propagate a non-zero exit code.
data AssertionFailure = AssertionFailure Text
    deriving (Show)

instance Exception AssertionFailure

-- | Whether a script's failure was already told to the user, where it
-- happened. Anything else (a missing multipart file, ...) is the caller's to
-- report.
wasReported :: SomeException -> Bool
wasReported e = or
    [ isJust (fromException e :: Maybe AssertionFailure)
    , isJust (fromException e :: Maybe Http.HttpException)
    , isJust (fromException e :: Maybe ScriptInputError) ]

-- | An exception's message without the backtrace GHC adds to 'SomeException'.
plainException :: SomeException -> Text
plainException (SomeException e) = Text.strip (Text.pack (displayException e))

type HhValue = Int
data HhRequestBody =
    RBJson        HhValue
  | RBFormUrl     [(Text, Text)]
  | RBMultipart   [BodyPart]
  | RBRaw         BS.ByteString Text  -- raw body + content-type

bodyPartToPart :: BodyPart -> HCMP.Part
bodyPartToPart (BodyPartFile field fp) = partFileSource (partName field) fp
bodyPartToPart (BodyPartText field val) = HCMP.partBS (partName field) (TE.encodeUtf8 val)

-- | A part's name is sent between double quotes; browsers escape one in the
-- name like this too.
partName :: Text -> Text
partName = Text.replace "\"" "%22"

applyBody :: HhRequestBody -> HI.Request -> IO HI.Request
applyBody (RBMultipart parts) req =
    -- Sets the body and the Content-Type. formDataBody also changes the method
    -- to POST; the script's stays.
    (\r -> r { HC.method = HC.method req }) <$> formDataBody (map bodyPartToPart parts) req

applyBody (RBJson v) req =
    pure $ setRequestBodyJSON v req

applyBody (RBFormUrl kvs) req =
    let encoded = BS.intercalate "&"
            [ TE.encodeUtf8 k <> "=" <> TE.encodeUtf8 v
            | (k, v) <- kvs ]
    in pure $ req { HC.requestHeaders = (CaseInsensitive.mk "Content-Type", "application/x-www-form-urlencoded") : HC.requestHeaders req
                  , HC.requestBody = HC.RequestBodyBS encoded
                  }

applyBody (RBRaw body contentType) req =
    pure $ req { HC.requestHeaders = (CaseInsensitive.mk "Content-Type", TE.encodeUtf8 contentType) : HC.requestHeaders req
               , HC.requestBody = HC.RequestBodyBS body
               }


data SubsetResult =
    ASubsetOfB        -- A ⊆ B
  | BSubsetOfA        -- B ⊆ A
  | Equal             -- A = B (mutual subset)
  | Incomparable      -- neither is a subset of the other
  | InvalidJson Side  -- one or both inputs failed to parse
    deriving (Show, Eq)

data Side = SideA | SideB | BothSides deriving (Show, Eq)

-- | Entry point: takes strict ByteStrings
jsonSubset :: BS.ByteString -> BS.ByteString -> SubsetResult
jsonSubset a b =
    case (Aeson.decode (fromStrict a), Aeson.decode (fromStrict b)) of
        (Nothing, Nothing) -> InvalidJson BothSides
        (Nothing, _      ) -> InvalidJson SideA
        (_,       Nothing) -> InvalidJson SideB
        (Just va, Just vb) ->
            case (isSubset va vb, isSubset vb va) of
                (True,  True) ->  Equal
                (True,  False) -> ASubsetOfB
                (False, True) ->  BSubsetOfA
                (False, False) -> Incomparable

-- | @isSubset x y@ — is @x@ structurally contained within @y@?
--
-- Rules:
--   Null     ⊆  null only
--   Scalar   ⊆  same scalar
--   Array a  ⊆  Array b  iff every element of a has a match in b (multiset-style)
--   Object a ⊆  Object b iff every key in a exists in b with a subset value
--   mixed types → False
isSubset :: Aeson.Value -> Aeson.Value -> Bool
isSubset Aeson.Null b = b == Aeson.Null
isSubset _ Aeson.Null = False  -- nothing else is subset of Null

-- Scalar subset relation is eq check.
isSubset (Aeson.Bool x)   (Aeson.Bool y)   = x == y
isSubset (Aeson.Number x) (Aeson.Number y) = x == y
isSubset (Aeson.String x) (Aeson.String y) = x == y

isSubset (Aeson.Array xs)   (Aeson.Array ys)   = arraySubset (V.toList xs) (V.toList ys)
isSubset (Aeson.Object as_) (Aeson.Object bs_) = objectSubset (KeyMap.toHashMap as_) (KeyMap.toHashMap bs_)

isSubset _ _ = False  -- type mismatch

-- For example [1,1] ⊄ [1,2] but [1,2] ⊆ [1,1,2].
arraySubset :: [Aeson.Value] -> [Aeson.Value] -> Bool
arraySubset [] _  =    True
arraySubset (_:_) [] = False

arraySubset (x:xs) ys =
    case removeFirst (isSubset x) ys of
        Nothing  -> False
        Just ys' -> arraySubset xs ys'

removeFirst :: (a -> Bool) -> [a] -> Maybe [a]
removeFirst _ [] = Nothing
removeFirst p (x:xs)
  | p x       = Just xs
  | otherwise = (x :) <$> removeFirst p xs

type Object = HM.HashMap KeyMap.Key Aeson.Value

objectSubset :: Object -> Object -> Bool
objectSubset as_ bs_ =
    all (\(k, v) -> maybe False (isSubset v) (HM.lookup k bs_)) (HM.toList as_)


expectHeadersOrMt :: CallItem -> RhsDict
expectHeadersOrMt ci =
    case ciResponseSpec ci of
        Nothing -> mtRhsDict
        Just rs -> rpResponseHeaders rs

-- Procedure "may" fail early, "reads" an execution context,
-- "writes" log as it runs, modifies environment "states" while doing IO.
type ProcM = MaybeT (Tf.RWST RunCtx Log Env IO)

asBS :: Aeson.Value -> BS.ByteString
asBS (Aeson.String t) = TE.encodeUtf8 t
asBS v                = BL.toStrict (Aeson.encode v)

data CourierCtx = CourierCtx
  { courierName    :: Maybe Text  -- ^ sent as @x-hh-vu@; 'Nothing' for a one-off request
  , courierCapture :: Maybe CaptureCtx
  , courierFiles   :: FilePolicy  -- ^ where @file,@/@base64-file,@ paths resolve
  , courierManager :: Http.Manager  -- ^ reused across iterations (connection pool)
  , courierReporter :: Reporter  -- ^ shared by every courier of a run
  , courierObserve :: Exchange -> IO ()  -- ^ told of each request once it is over
  }

-- | When a request left and what came of it, for judging a run.
data Exchange = Exchange
  { exLeftAt   :: Double  -- ^ on the monotonic clock, in seconds
  , exMillis   :: Double
  , exAnswered :: Bool    -- ^ a whole response came back
  } deriving (Show, Eq)

-- | The reader environment threaded through 'ProcM': the shared HTTP manager,
-- optionally the per-run capture sink that persists requests, and where
-- messages go.
data RunCtx = RunCtx
  { rcManager  :: Http.Manager
  , rcCapture  :: Maybe CaptureCtx
  , rcFiles    :: FilePolicy
  , rcReporter :: Reporter
  , rcObserve  :: Exchange -> IO ()
  }

runCtxOf :: CourierCtx -> RunCtx
runCtxOf ctx = RunCtx (courierManager ctx) (courierCapture ctx) (courierFiles ctx) (courierReporter ctx) (courierObserve ctx)

-- | Everything a courier needs to record its requests: a shared queue drained
-- by a single writer thread, the run id, this worker's id, and a shared
-- sequence counter.
data CaptureCtx = CaptureCtx
  { ccQueue    :: TQueue (Maybe CapturedRequest)
  , ccRunId    :: Int64
  , ccWorkerId :: Int
  , ccSeq      :: TVar Int
  }

runScriptMWith :: CourierCtx -> Script -> Env -> IO ()
runScriptMWith ctx script env = do
    let course :: ProcM CallItem = courseFrom (Just ctx) script
    _undefined <- Tf.runRWST (runMaybeT course) (runCtxOf ctx) env
    pure ()

-- | Like 'runScriptMWith', but return the env after the last call item, which
-- holds the last request and response ('BEL.storedResponse'). Throws like it
-- does: a failed check, a request without a response, or bad input. A script
-- with no call items returns the env it was given, with no stored response.
runScriptFinalEnv :: CourierCtx -> Script -> Env -> IO Env
runScriptFinalEnv ctx script env = do
    let course :: ProcM CallItem = courseFrom (Just ctx) script
    (_, final, _) <- Tf.runRWST (runMaybeT course) (runCtxOf ctx) env
    pure final

runScriptM :: Script -> Env -> IO ()
runScriptM script env = do
    let course :: ProcM CallItem = courseFrom Nothing script
    mgr <- Http.newManager Http.defaultTlsOptions
    reporter <- newReporter
    _undefined <- Tf.runRWST (runMaybeT course) (RunCtx mgr Nothing defaultFilePolicy reporter (const (pure ()))) env
    pure ()

specCapturesOrMt :: CallItem -> RhsDict
specCapturesOrMt ci =
    case ciResponseSpec ci of
        Nothing -> mtRhsDict
        Just rp ->
            case rpSquares rp of
                (Just (ResponseSquareCaptures d), _) -> d
                _ -> mtRhsDict

specCodesOr200 :: CallItem -> [Status]
specCodesOr200 ci =
    case ciResponseSpec ci of
        Nothing -> [status200]
        Just rs -> case rpStatuses rs of
            [] -> [status200]
            expectCodes -> expectCodes

specResponseBody :: CallItem -> Text
specResponseBody ci =
    case ciResponseSpec ci of
        Nothing -> ""
        Just rs -> rpBody rs

specAssertionsOrMt :: CallItem -> [Text]
specAssertionsOrMt ci =
    case ciResponseSpec ci of
        Nothing -> []
        Just rp ->
            case rpSquares rp of
                (_, Just (ResponseSquareAsserts d)) -> d
                _ -> []

-- goal in order: multipartSq, rqUrl, test braced interpolation
buildRequest :: Maybe CourierCtx -> Env -> CallItem -> IO Http.Request
buildRequest mcc env CallItem { ciRequestSpec = spec@RequestSpec { rqMethod
                                                        , rqUrl
                                                        , rqHeaders = RhsDict dHeaders
                                                        , rqBody
                                                        , rqSquares = RequestSquares { sqQuery = querySq, sqForm = formSq, sqMultipart = multipartSq, sqCookies = cookiesSq } }
                               , ciResponseSpec } = do
    eHeaders <- renderRqHeaders
    eUrl <- renderRqUrl

    initReq :: HI.Request <- HC.parseRequest (Text.unpack eUrl)
    -- Redirects are followed, unless the script expects one: then the
    -- redirect itself is the response.
    let expectsRedirect = any ((`elem` [301, 302, 303, 307, 308]) . statusCode) (maybe [] rpStatuses ciResponseSpec)
        req = initReq { HC.method = TE.encodeUtf8 rqMethod
                        -- [Configs] timeout and events limit the whole exchange, when it's sent.
                      , HC.responseTimeout =
                            if isJust (configTimeout (rqSquares spec)) || isJust (configEvents (rqSquares spec))
                                then HC.responseTimeoutNone else HC.responseTimeout initReq
                      , HC.redirectCount = if expectsRedirect then 0 else HC.redirectCount initReq
                      , HC.shouldStripHeaderOnRedirect = isSensitiveHeader . TE.decodeUtf8With lenientDecode . CaseInsensitive.original
                      }

    renderedForm <- renderRequestForm env formSq
    renderedCookies <- renderRequestCookies env cookiesSq

    -- [Cookies] join a Cookie header: a request has only one (RFC 6265, 5.4).
    let (cookieHeaders, otherHeaders) = partition ((== "Cookie") . fst) eHeaders
        withCookies = case renderedCookies of
            [] -> eHeaders
            _ -> ("Cookie", BS.intercalate "; " (map snd (cookieHeaders ++ renderedCookies))) : otherHeaders
        allHeaders = case mcc >>= courierName of
            Nothing -> withCookies
            Just name -> (CaseInsensitive.mk "x-hh-vu", TE.encodeUtf8 name) : withCookies

    built <- case multipartSq of
        Just (RequestSquareMultipart (RhsDict d)) -> handleMultipart req d allHeaders
        _                                         -> handleBody req renderedForm allHeaders
    pure (keepCredentialsOnHost built)

    where
    -- A redirect to another host must not carry credentials along; one to the
    -- same host keeps them. On a same-host redirect http-client also drops
    -- repeated headers in this mode, so it is on only with a credential to keep.
    keepCredentialsOnHost :: HI.Request -> HI.Request
    keepCredentialsOnHost r = r
        { HC.shouldStripHeaderOnRedirectIfOnDifferentHostOnly =
            any (HC.shouldStripHeaderOnRedirect r . fst) (HC.requestHeaders r) }

    handleMultipart :: HI.Request -> [(Text, [BEL.Part])] -> [(HeaderName, BS.ByteString)] -> IO HI.Request
    handleMultipart req d hs = do
        bodyParts <- for d $ \ (fieldName, parts) -> do
            rendered <- BEL.render env (Aeson.String "") parts
            let bsValue = case rendered of
                    Aeson.String t -> TE.encodeUtf8 t
                    v -> BL.toStrict (Aeson.encode v)
            pure $ case BS.stripPrefix "file," bsValue of
                -- hurl-style: `file,<path>` sends the value as a file part.
                Just fp -> BodyPartFile { bpField = fieldName, bpPath = BS.unpack (BS.dropWhile (== ' ') fp) }
                Nothing -> BodyPartText  { bpField = fieldName, bpValue = TE.decodeUtf8 bsValue }
        let eMultipart = RBMultipart bodyParts
        got <- applyBody eMultipart req
        let (types, others) = partition ((== "Content-Type") . fst) hs
            generated = HC.requestHeaders got
            boundary = BS.concat [ snd (BS.breakSubstring "; boundary=" v) | ("Content-Type", v) <- generated ]
            -- The script's own Content-Type gets the boundary, which it can't know.
            headers = case types of
                [] -> generated
                (k, v) : _ | "multipart/" `BS.isPrefixOf` v -> [(k, fst (BS.breakSubstring ";" v) <> boundary)]
                _ -> types
        pure $ got { HC.requestHeaders = headers ++ others }

    handleBody :: HI.Request -> Text -> [(HeaderName, BS.ByteString)] -> IO HI.Request
    handleBody req renderedForm hs = do
        bodyContent <- if Text.null renderedForm
            then TE.encodeUtf8 <$> renderBody env rqBody
            else pure (TE.encodeUtf8 renderedForm)
        -- A body that is one template is JSON if its value is: the template
        -- itself only looks like JSON.
        let bodyIsJson = case loneTemplate rqBody of
                Just _  -> maybe False (const True)
                               (Aeson.decode (BL.fromStrict bodyContent) :: Maybe Aeson.Value)
                Nothing -> looksLikeJson rqBody
            contentType
                | not (Text.null renderedForm) = "application/x-www-form-urlencoded"
                | bodyIsJson                = "application/json"
                | otherwise                 = "text/plain"
            userSetsContentType = any ((== "content-type") . CaseInsensitive.foldedCase . fst) hs
            headers
                | userSetsContentType = hs
                | BS.null bodyContent = hs
                | otherwise           = (CaseInsensitive.mk "Content-Type", contentType) : hs
        pure $ req { HC.requestHeaders = headers
                   , HC.requestBody = HC.RequestBodyLBS (BL.fromStrict bodyContent)
                   }

    looksLikeJson :: Text -> Bool
    looksLikeJson b = case Text.uncons (Text.dropWhile (`elem` (" \t\r\n" :: String)) b) of
        Just ('{', _) -> True
        Just ('[', _) -> True
        _             -> False

    renderRqUrl :: IO Text
    renderRqUrl = do
        renderedQuery <- renderRequestQuery env querySq
        renderRequestUrlHelper rqUrl renderedQuery

    renderRequestUrlHelper :: LexedUrl -> Text -> IO Text
    renderRequestUrlHelper (LexedUrlFull s) renderedQuery = pure (withQuery s renderedQuery)
    renderRequestUrlHelper (LexedUrlSegments urlParts) renderedQuery = do
        renderedUrlParts <- forM urlParts $ \part -> do
            rendered <- BEL.render env (Aeson.String "") [part]
            pure $ case rendered of
                Aeson.String t -> t
                v -> jsonText v
        -- The parts are the template's literal and {{ }} pieces in order, not
        -- path segments, so they join with nothing.
        pure (withQuery (Text.concat renderedUrlParts) renderedQuery)

    -- Add [Query] to a URL that may already have a query of its own.
    withQuery :: Text -> Text -> Text
    withQuery url qs
        | Text.null qs = url
        | not ("?" `Text.isInfixOf` url) = url <> "?" <> qs
        | Text.takeEnd 1 url `elem` ["?", "&"] = url <> qs
        | otherwise = url <> "&" <> qs

    renderRqHeaders :: IO [(HeaderName, BS.ByteString)]
    renderRqHeaders = for dHeaders
        (\ (k, v :: [BEL.Part]) -> do
            e <- renderOrEmpty env v
            pure (asHeaderName k, TE.encodeUtf8 e))

-- Exceptions:  when running ProcM
-- offline HttpExceptionRequest  -handling->  print
-- http client lib internal error  -handling->  halt (graceful if free)
courseFrom :: Maybe CourierCtx -> Script -> ProcM CallItem
courseFrom mcc x = do
    lift $ Tf.tell [ScriptStart (length $ callItems x)]
    ctx <- ask
    go ctx (callItems x)

    where  -- goal in order: multipartSq, rqUrl, test braced interpolation
    -- ??: print offline HttpExceptionRequest to user right away (or otherwise).
    -- ??: handle multipart file not found
    go _ [] = mzero
    go ctx (ci:rest) = do
        lift $ Tf.tell [ItemStart (ciName ci)]

        -- [Vars] and the unbound-variable check, before anything is sent.
        envBefore <- get
        prepared <- liftIO $ prepareCallItem (rcReporter ctx) (rcFiles ctx) envBefore ci
        env <- case prepared of
            Left msg -> liftIO $ do
                reportError (rcReporter ctx) ("error: " <> callItemLabel ci <> ": " <> msg)
                throwIO (ScriptInputError msg)
            Right e -> put e >> pure e
        built <- liftIO $ try (buildRequest mcc env ci)
        reqOrThrow <- case built of
            Left (e :: Http.HttpException) -> liftIO $ reportRequestError ctx ci e
            Right req -> pure req
        liftIO $ reportDebug (rcReporter ctx) ("request: " <> TE.decodeUtf8With lenientDecode (HC.method reqOrThrow)
            <> " " <> renderReqUrl reqOrThrow
            <> "\n" <> traceHeaders (HC.requestHeaders reqOrThrow))

        -- Credentials the script sends are redacted; what the server answers
        -- is what --verbose is for, so it is shown as it came.
        liftIO $ reportVerbose (rcReporter ctx) $ messageHead ">"
            (TE.decodeUtf8With lenientDecode (HC.method reqOrThrow) <> " " <> renderReqUrl reqOrThrow)
            (map (rawHeader . redactHeader) (HC.requestHeaders reqOrThrow))
        eitherResp <- liftIO $ do
            t0 <- getPOSIXTime
            leftAt <- getMonotonicTime
            let squares = rqSquares (ciRequestSpec ci)
                late = throwIO (HCE.HttpExceptionRequest reqOrThrow HCE.ResponseTimeout)
                whole = (\resp -> (resp, Nothing)) <$> Http.httpLbs reqOrThrow (rcManager ctx)
            r <- try $ case (configEvents squares, configTimeout squares) of
                (Nothing, Nothing) -> whole
                (Nothing, Just micros) -> maybe late pure =<< timeout micros whole
                (Just wanted, limit) ->
                    maybe late (pure . second (eventsProblem wanted limit)) =<<
                        readEvents wanted (fromMaybe defaultEventsLimit limit) reqOrThrow (rcManager ctx)
            t1 <- getPOSIXTime
            doneAt <- getMonotonicTime
            rcObserve ctx Exchange { exLeftAt = leftAt, exMillis = (doneAt - leftAt) * 1000
                                   , exAnswered = either (const False) (const True) r }
            capture ctx reqOrThrow (fst <$> r) (realToFrac ((t1 - t0) * 1000) :: Double)
            pure r
        case eitherResp of
            Left e -> do
                -- https://hackage-content.haskell.org/package/http-client-0.7.19/docs/src/Network.HTTP.Client.Types.html#HttpException

                lift $ Tf.tell [HttpError (Text.pack (show e))]
                liftIO $ reportRequestError ctx ci e
            Right (gotResp, tooFewEvents) -> do
                let status = Http.getStatus gotResp
                liftIO $ reportVerbose (rcReporter ctx) $ messageHead "<"
                    (Text.pack (show (statusCode status)) <> " " <> TE.decodeUtf8With lenientDecode (statusMessage status))
                    (map rawHeader (HC.responseHeaders gotResp))
                liftIO $ reportDebug (rcReporter ctx) ("response: status=" <> Text.pack (show (statusCode (Http.getStatus gotResp)))
                    <> " body=" <> Text.take 1000 (TE.decodeUtf8With lenientDecode (BL.toStrict (HC.responseBody gotResp))))
                let envWithResp = env { BEL.storedResponse = gotResp
                                      , BEL.storedRequest = reqOrThrow
                                      }
                f <- liftIO (upsertCaptures envWithResp ci)
                modify f

                env' <- get

                problems <- liftIO (failedChecks env' ci tooFewEvents)
                if null problems then
                    go ctx rest
                else liftIO $ do
                    reportError (rcReporter ctx)
                        (failureReport (callItemLabel ci) problems (HC.responseBody gotResp))
                    throwIO (AssertionFailure (ciName ci))

    rawHeader :: (HeaderName, BS.ByteString) -> (BS.ByteString, BS.ByteString)
    rawHeader (k, v) = (CaseInsensitive.original k, v)

    -- Without a [Configs] timeout, a stream gets the time any other response
    -- gets to start.
    defaultEventsLimit :: Int
    defaultEventsLimit = 30 * 1000000

    eventsProblem :: Int -> Maybe Int -> Outcome -> Maybe Text
    eventsProblem wanted limit outcome = case outcome of
        Enough -> Nothing
        Ended n -> Just ("the response ended after " <> counted n <> ", expected " <> shown wanted)
        TimedOut n -> Just ("got " <> counted n <> " within " <> maybe "30s" (\t -> shown (t `div` 1000) <> "ms") limit
            <> ", expected " <> shown wanted
            <> maybe " (allow more with [Configs] timeout: 60s)" (const " ([Configs] timeout)") limit)
      where
        shown = Text.pack . show
        counted n = shown n <> (if n == 1 then " event" else " events")

    -- The request couldn't be made, or got no response.
    reportRequestError :: RunCtx -> CallItem -> Http.HttpException -> IO a
    reportRequestError ctx ci e = do
        let reason = case (e, configTimeout (rqSquares (ciRequestSpec ci))) of
                (HCE.HttpExceptionRequest _ HCE.ResponseTimeout, Just micros) ->
                    "the response wasn't complete within " <> Text.pack (show (micros `div` 1000)) <> "ms ([Configs] timeout)"
                _ -> describeHttpException e
        reportError (rcReporter ctx) ("error: " <> callItemLabel ci <> ": " <> reason)
        throwIO e

    -- What is wrong with the response: the status first and alone, then all
    -- other checks (events, headers, body, and expressions about the response).
    failedChecks :: BEL.Env -> CallItem -> Maybe Text -> IO [Text]
    failedChecks env' ci tooFewEvents = do
        let expectCodes = specCodesOr200 ci
            gotResp :: HC.Response L8.ByteString = BEL.storedResponse env'
            gotStatus = Http.getStatus gotResp

        if gotStatus `notElem` expectCodes then
            pure [statusProblem gotStatus (maybe [] rpStatuses (ciResponseSpec ci))]
        else do
            -------------------------------------------------------------------
            -- Collect response headers checks. Can contain BEL parts.
            -------------------------------------------------------------------
            renderedHeaders <- renderHeadersMap env' (expectHeadersOrMt ci)

            let headerProblems =
                    -- Assert subset of actual response headers. A response
                    -- may repeat a header (Set-Cookie): any one may match.
                    [ headerProblem (CaseInsensitive.original k) (shownValue k (asBS v)) (map (shownValue k) got)
                    | (k, v) <- renderedHeaders
                    , let got = [ found | (k', found) <- HC.responseHeaders gotResp, k' == k ]
                    , asBS v `notElem` got ]
                shownValue k value = snd (redactHeader (k, value))

            -------------------------------------------------------------------
            -- Check response body. Can contain BEL parts.
            --
            -- Default: assert subset of actual response body if it's json.
            -------------------------------------------------------------------

            let expectRespBody :: L8.ByteString = BL.fromStrict (TE.encodeUtf8 (specResponseBody ci))
            let gotRespBody :: L8.ByteString = HC.responseBody gotResp
            let completeCheckedJsonBody =
                    let expectedBs = BL.toStrict expectRespBody
                        gotBs = BL.toStrict gotRespBody
                    in case (expectedBs, jsonSubset expectedBs gotBs) of
                        ("", _) -> True
                        (_v, ASubsetOfB) -> True
                        -- An expected body identical to the response is a (non-strict) subset.
                        (_v, Equal) -> True
                        (_, _) -> False


            -------------------------------------------------------------------
            -- Collect [Asserts] expressions checks.
            --
            -- BEL evaluates all lines at once (for desired effect of visible
            -- BEL prints), but a single line that isn't true fails the whole
            -- [Asserts] block.
            -------------------------------------------------------------------
            let assertLines = specAssertionsOrMt ci
            expressions <- BEL.mapEval env' assertLines
            let failedAsserts = [ line | (line, e) <- zip assertLines expressions
                                       , not (assertHolds line (BEL.finalValue e)) ]

            pure $ maybeToList tooFewEvents ++ headerProblems
                ++ [ "the response body doesn't contain the expected JSON" | not completeCheckedJsonBody ]
                ++ [ "this assert isn't true: >" <> line | line <- failedAsserts ]

    -- Reduce captures to Env extensions.
    upsertCaptures :: BEL.Env -> CallItem -> IO (b0 -> BEL.Env)
    upsertCaptures env' ci = do
        let RhsDict c = specCapturesOrMt ci

        ext <- foldM
            (\ acc (bK, bV :: [BEL.Part]) -> do
                v <- renderKeepingType acc bV
                pure (acc { BEL.bindings = HM.insert bK v (BEL.bindings acc) }))
            env'
            c

        pure (const ext)

-- | The value of a @[Captures]@ or @[Vars]@ entry. An entry that is exactly
-- one @{{ }}@ template (surrounding whitespace aside) is the template's value
-- with its JSON type kept, so @{{jsonpath "$.id"}}@ binds the number @5@, not
-- the string @"5"@, and compares equal to it in @[Asserts]@. Any other entry,
-- such as @Bearer {{TOKEN}}@, is rendered to a string.
renderKeepingType :: BEL.Env -> [BEL.Part] -> IO Aeson.Value
renderKeepingType env parts = case filter (not . blank) parts of
    [BEL.L expr] -> pure (BEL.evalText env (Text.strip expr))
    _ -> BEL.render env (Aeson.String "") parts
  where
    blank (BEL.R t) = Text.all isSpace t
    blank _ = False

-- | Evaluate a call item's @[Vars]@ block into the env, then refuse the call
-- item if any @{{NAME}}@ it sends refers to an unbound variable.
--
-- @[Vars]@ entries are rendered against the env from before the block, so an
-- entry can use external variables and earlier captures but not a sibling
-- entry (a block has no defined order). An entry rendering to @file,PATH@ or
-- @base64-file,PATH@ reads that file under the 'FilePolicy'.
prepareCallItem :: Reporter -> FilePolicy -> BEL.Env -> CallItem -> IO (Either Text BEL.Env)
prepareCallItem reporter policy env ci = do
    reportDebug reporter ("external vars: " <> summarizeBindings (BEL.bindings env))
    let varsDict = case sqVars (rqSquares (ciRequestSpec ci)) of
            Just (RequestSquareVars (RhsDict d)) -> d
            _ -> []
        unboundInVars = unboundIn env (concatMap snd varsDict)
    results <- for varsDict $ \(name, parts) -> do
        rendered <- renderKeepingType env parts
        value <- case rendered of
            Aeson.String t -> readVarValue policy t
            other -> pure (Right other)
        pure $ either (\e -> Left ("[Vars] " <> name <> ": " <> e)) (\v -> Right (name, v)) value
    let (errs, bound) = partitionEithers results
        env' = env { BEL.bindings = HM.union (HM.fromList bound) (BEL.bindings env) }
        unbound = unboundInVars ++ unboundNames env' ci ++ unboundInAsserts env' ci
    reportDebug reporter ("after [Vars]: " <> summarizeBindings (BEL.bindings env'))
    pure $ case (errs, unbound) of
        (e : _, _) -> Left e
        ([], []) -> Right env'
        ([], names) -> Left $
            "unbound variable" <> (if length names > 1 then "s " else " ")
            <> Text.intercalate ", " (map (\n -> "{{" <> n <> "}}") (dedupe names))
            <> "; bind with --var NAME=VALUE, HH200_VAR_NAME, [Vars] or [Captures]"
  where
    dedupe = foldr (\x acc -> if x `elem` acc then acc else x : acc) []

-- | Names in @{{NAME}}@ templates that a call item would send (URL, headers,
-- query, form, multipart, cookies, body) and that the env doesn't bind. Only
-- bare names count: an expression like @jsonpath "$.id"@ may legitimately be
-- null.
unboundNames :: BEL.Env -> CallItem -> [Text]
unboundNames env CallItem { ciRequestSpec = rs } =
    unboundIn env (urlParts ++ dictParts (rqHeaders rs) ++ squareParts ++ bodyParts)
  where
    urlParts = case rqUrl rs of
        LexedUrlSegments ps -> ps
        LexedUrlFull _ -> []
    sqs = rqSquares rs
    squareParts = concat
        [ dictParts d
        | Just sq <- [sqQuery sqs, sqForm sqs, sqMultipart sqs, sqCookies sqs]
        , d <- [squareDict sq] ]
    squareDict sq = case sq of
        RequestSquareQuery d -> d
        RequestSquareForm d -> d
        RequestSquareMultipart d -> d
        RequestSquareCookies d -> d
        RequestSquareConfigs d -> d
        RequestSquareVars d -> d
    dictParts (RhsDict d) = concatMap snd d
    bodyParts = map BEL.L (templates (rqBody rs))

-- | Names in @[Asserts]@ lines that neither the env nor the item's own
-- @[Captures]@ bind. BEL reads such a name as @null@, so a misspelled one
-- would make @!=@ pass.
unboundInAsserts :: BEL.Env -> CallItem -> [Text]
unboundInAsserts env ci =
    [ name
    | line <- specAssertionsOrMt ci
    , Right names <- [checkAssert line]
    , name <- names
    , not (HM.member name (BEL.bindings env))
    , name `notElem` captured ]
  where
    captured = let RhsDict d = specCapturesOrMt ci in map fst d

unboundIn :: BEL.Env -> [BEL.Part] -> [Text]
unboundIn env parts =
    [ name
    | BEL.L raw <- parts
    , let name = Text.strip raw
    , isBareName name
    , not (HM.member name (BEL.bindings env)) ]
  where
    isBareName n = case Text.uncons n of
        Just (c, _) -> not (isDigit c)
                       && Text.all (\x -> isAlphaNum x || x == '_' || x == '.') n
                       && n `notElem` ["true", "false", "null"]
        Nothing -> False

-- | A short name for a call item in error messages.
callItemLabel :: CallItem -> Text
callItemLabel ci
    | not (Text.null (ciName ci)) = "\"" <> ciName ci <> "\" (" <> request <> ")"
    | otherwise = request
  where
    rs = ciRequestSpec ci
    request = rqMethod rs <> " " <> url
    url = case rqUrl rs of
        LexedUrlFull s -> s
        LexedUrlSegments ps -> Text.concat (map urlPart ps)
    urlPart (BEL.R t) = t
    urlPart (BEL.L t) = "{{" <> t <> "}}"

-- | Where a run's messages go. Create one per run with 'newReporter' and share
-- it among the run's couriers.
data Reporter = Reporter
  { reportError :: Text -> IO ()
    -- ^ Write a message and a newline to stderr in one piece. Every VU reports
    -- from its own thread: without the shared lock, messages written at once
    -- interleave (character by character on an unbuffered stderr), and the VUs
    -- queue on the handle long enough that a timed run can end before they
    -- report failing. The CLI line-buffers stderr so a message costs a write
    -- per line, not per character.
  , reportDebug :: Text -> IO ()
    -- ^ A @[hh200]@ debug line on stderr, only when @HH200_DEBUG@ is set.
    -- Purely a diagnostic aid (e.g. verifying a Resend email run); normal runs
    -- stay quiet.
  , reportVerbose :: Text -> IO ()
    -- ^ A request's or response's head on stderr, only with @--verbose@.
  }

newReporter :: IO Reporter
newReporter = newReporterWith False

-- | 'newReporter', given whether to show each exchange (@--verbose@).
newReporterWith :: Bool -> IO Reporter
newReporterWith verbose = do
    lock <- newMVar ()
    debug <- lookupEnv "HH200_DEBUG"
    let line msg = withMVar lock $ \() -> TIO.hPutStr stderr (msg <> "\n") >> hFlush stderr
    pure Reporter
        { reportError = line
        , reportDebug = case debug of
            Just _  -> \msg -> line ("[hh200] " <> msg)
            Nothing -> \_ -> pure ()
        , reportVerbose = if verbose then line else \_ -> pure ()
        }

-- | One line saying why a request got no response (connection refused,
-- timeout, bad URL, ...), for the user rather than for a debugger.
describeHttpException :: Http.HttpException -> Text
describeHttpException = Text.pack . describeHttpExceptionString

-- | Why a script stopped, when that says nothing about the target: this
-- machine ran out of something, or the request couldn't be made at all.
-- 'Nothing' for a failed check or a missing answer.
localFault :: SomeException -> Maybe Text
localFault e
    | Just (AssertionFailure _) <- fromException e = Nothing
    | Just (HCE.HttpExceptionRequest _ content) <- fromException e = case content of
        HCE.ConnectionFailure inner -> exhausted inner
        HCE.InternalException inner -> exhausted inner
        _ -> Nothing
    | Just (HCE.InvalidUrlException _ _) <- fromException e = Just "the URL isn't valid"
    | Just (ScriptInputError msg) <- fromException e = Just msg
    | otherwise = Just (plainException e)
  where
    exhausted inner = do
        code <- ioe_errno =<< fromException inner
        lookup code
            [ (n, why) | (Errno n, why) <-
                [ (eMFILE, "too many open files (raise the limit with ulimit -n)")
                , (eNFILE, "this machine has too many open files")
                , (eADDRNOTAVAIL, "this machine ran out of ports")
                , (eNOBUFS, "this machine ran out of network buffers")
                , (eNOMEM, "this machine ran out of memory") ] ]

describeHttpExceptionString :: Http.HttpException -> String
describeHttpExceptionString (HCE.InvalidUrlException url reason) =
    "invalid URL " ++ show url ++ ": " ++ reason
    ++ " (nothing was sent; write special characters percent-encoded, such as %5B for [)"
describeHttpExceptionString (HCE.HttpExceptionRequest _ content) = case content of
    HCE.ConnectionFailure e -> "connection failed: " ++ Text.unpack (plainException e)
    HCE.ConnectionTimeout   -> "connection timed out"
    HCE.ResponseTimeout     -> "no response within 30s (allow more with [Configs] timeout: 60s)"
    HCE.InternalException se
        | Just tlsErr <- fromException se -> "TLS: " ++ describeTlsException tlsErr
    other                   -> show other

-- | The reason inside a TLS failure. @tls@ already words certificate problems
-- for people ("certificate has unknown CA", "certificate has expired",
-- "certificate rejected: [NameMismatch ...]"); this strips the wrapping.
describeTlsException :: TLS.TLSException -> String
describeTlsException ex = case ex of
    TLS.HandshakeFailed e      -> "handshake failed: " ++ describeTlsError e
    TLS.Terminated _ reason e  -> reason ++ ": " ++ describeTlsError e
    TLS.PostHandshake e        -> describeTlsError e
    TLS.Uncontextualized e     -> describeTlsError e
    other                      -> show other

describeTlsError :: TLS.TLSError -> String
describeTlsError e = case e of
    TLS.Error_Protocol msg _         -> msg
    TLS.Error_Protocol_Warning msg _ -> msg
    TLS.Error_Certificate msg        -> msg
    TLS.Error_HandshakePolicy msg    -> msg
    TLS.Error_Misc msg               -> msg
    TLS.Error_EOF                    -> "the server closed the connection"
    TLS.Error_Packet_Parsing _       -> "the server did not answer with TLS (is it plain HTTP?)"
    other                            -> show other

-- | Render an env's bindings as @NAME=value@ lines. Short values (secrets,
-- tokens, capture ids) print in full; anything longer than 80 chars — a base64
-- attachment, say — is summarized with a length so we don't dump megabytes.
summarizeBindings :: HM.HashMap Text Aeson.Value -> Text
summarizeBindings = Text.unlines . map fmt . HM.toList
  where
    fmt (k, v) = k <> "=" <> summarizeValue v

summarizeValue :: Aeson.Value -> Text
summarizeValue (Aeson.String s)
    | Text.length s > 80 = Text.take 40 s <> "…<len " <> Text.pack (show (Text.length s)) <> ">"
    | otherwise          = s
summarizeValue v = jsonText v

-- | Render request headers as @Name: value@ lines, values in full.
traceHeaders :: [(HeaderName, BS.ByteString)] -> Text
traceHeaders = Text.unlines . map fmt
  where
    fmt (k, v) = lenient (CaseInsensitive.original k) <> ": " <> lenient v
    lenient = TE.decodeUtf8With lenientDecode


asHeaderName :: Text -> HeaderName
asHeaderName t = CaseInsensitive.mk (TE.encodeUtf8 t)


renderOrEmpty :: BEL.Env -> [BEL.Part] -> IO Text
renderOrEmpty env parts = do
    av <- BEL.render env (Aeson.String "") parts
    pure $ case av of
        Aeson.String s -> s
        v -> jsonText v

-- | Render expected response headers.
renderHeadersMap :: BEL.Env -> RhsDict
                 -> IO [(CaseInsensitive.CI BS.ByteString, Aeson.Value)]
renderHeadersMap env (RhsDict expectHeaders) =
    for expectHeaders $ \ (k, parts) -> do
        rendered <- BEL.render env (Aeson.String "") parts
        pure (CaseInsensitive.mk (TE.encodeUtf8 k), rendered)

renderRequestQuery :: BEL.Env -> Maybe RequestSquare -> IO Text
renderRequestQuery _ Nothing = pure ""
renderRequestQuery env' (Just (RequestSquareQuery (RhsDict qp))) = do
    pairs <- forM qp $ \ (k, parts) -> do
        rendered <- BEL.render env' (Aeson.String "") parts
        -- ??: pattern matching might not be necessary if BEL.render Aeson output is stable
        let bsValue = case rendered of
                Aeson.String t -> TE.encodeUtf8 t
                v -> BL.toStrict (Aeson.encode v)
        -- urlEncode leaves only ASCII, so the bytes decode as they are.
        pure $ TE.decodeLatin1 (urlEncode True (TE.encodeUtf8 k) <> "=" <> urlEncode True bsValue)
    pure $ Text.intercalate "&" pairs
renderRequestQuery _ _ = pure ""

renderRequestForm :: BEL.Env -> Maybe RequestSquare -> IO Text
renderRequestForm _ Nothing = pure ""
renderRequestForm env' (Just (RequestSquareForm (RhsDict formFields))) = do
    pairs <- forM formFields $ \ (k, parts) -> do
        rendered <- BEL.render env' (Aeson.String "") parts
        let bsValue = case rendered of
                Aeson.String t -> TE.encodeUtf8 t
                v -> BL.toStrict (Aeson.encode v)
        -- urlEncode leaves only ASCII, so the bytes decode as they are.
        pure $ TE.decodeLatin1 (urlEncode True (TE.encodeUtf8 k) <> "=" <> urlEncode True bsValue)
    pure $ Text.intercalate "&" pairs
renderRequestForm _ _ = pure ""

renderRequestCookies :: BEL.Env -> Maybe RequestSquare -> IO [(HeaderName, BS.ByteString)]
renderRequestCookies _ Nothing = pure []
renderRequestCookies env' (Just (RequestSquareCookies (RhsDict ck))) = do
    pairs <- forM ck $ \ (k, parts) -> do
        rendered <- BEL.render env' (Aeson.String "") parts
        let bsValue = case rendered of
                Aeson.String t -> TE.encodeUtf8 t
                v -> BL.toStrict (Aeson.encode v)
        pure (TE.encodeUtf8 k <> "=" <> bsValue)
    let cookieHeader = BS.intercalate "; " pairs
    pure [(CaseInsensitive.mk "Cookie", cookieHeader)]
renderRequestCookies _ _ = pure []

-- | Interpolate a request body. A body that is one template, such as
-- @{{BODY}}@, is that value: a string as its text (so @--var 'BODY={"a":1}'@
-- sends the object), anything else as its JSON encoding. Any other body that
-- looks like JSON goes through 'renderJsonBody', the rest 'renderTextBody'.
renderBody :: BEL.Env -> Text -> IO Text
renderBody env body = case loneTemplate body of
    Just expr -> pure $ around $ case BEL.evalText env (Text.strip expr) of
        Aeson.String s -> s
        other -> jsonText other
    Nothing
        | Text.take 1 (Text.stripStart body) `elem` ["{", "["] -> renderJsonBody env body
        | otherwise -> renderTextBody env body
  where
    -- A fenced body ends with a line break, which is part of it.
    around value = Text.takeWhile isSpace body <> value <> Text.takeWhileEnd isSpace body

-- | The expression of a body that is exactly one @{{ }}@ template (surrounding
-- whitespace aside).
loneTemplate :: Text -> Maybe Text
loneTemplate body = do
    inner <- Text.stripPrefix "{{" (Text.strip body) >>= Text.stripSuffix "}}"
    if "{{" `Text.isInfixOf` inner || "}}" `Text.isInfixOf` inner
        then Nothing
        else Just inner

-- | Interpolate @{{expr}}@ in a request body, JSON-aware.
--
-- Inside a JSON string literal the value is spliced as escaped string content
-- (a string as its text, anything else as its JSON encoding), so quotes,
-- backslashes and non-ASCII text stay valid JSON. Outside a string the value
-- is spliced as JSON (@{{NAME}}@ bound to @"x"@ becomes @"x"@ with quotes).
-- An unterminated @{{@ is left as is, @\\{{@ is a literal @{{@, and a body without @{{@ is unchanged.
renderJsonBody :: BEL.Env -> Text -> IO Text
renderJsonBody = renderBodyWith Json (\inStr v -> if inStr then escapeInString v else jsonText v)

-- | Interpolate @{{expr}}@ in a body that isn't JSON (e.g. a form body from
-- curl's @-d a=b@): a string is spliced as its raw text, anything else as its
-- JSON encoding.
renderTextBody :: BEL.Env -> Text -> IO Text
renderTextBody = renderBodyWith Plain (\_ v -> case v of
    Aeson.String s -> s
    other -> jsonText other)

-- | Shared scanner for body interpolation. The splice function gets whether
-- the template sits inside a JSON string literal, and the value.
renderBodyWith :: Syntax -> (Bool -> Aeson.Value -> Text) -> BEL.Env -> Text -> IO Text
renderBodyWith syntax splice env = pure . Text.concat . go False . pieces
  where
    go :: Bool -> [Piece] -> [Text]
    go _ [] = []
    go inStr (p : rest) = case p of
        Raw t -> t : go (stringStateAfter inStr t) rest
        Braces n -> backslashes syntax n : "{{" : go inStr rest
        -- Pure: no printing and no clipboard side effects (bel-expr 'evalText').
        Template n expr ->
            backslashes syntax n : splice inStr (BEL.evalText env (Text.strip expr)) : go inStr rest

jsonText :: Aeson.Value -> Text
jsonText = TE.decodeUtf8With lenientDecode . BL.toStrict . Aeson.encode

-- | A value as the content of a JSON string literal (without the quotes).
escapeInString :: Aeson.Value -> Text
escapeInString v =
    let raw = case v of
            Aeson.String s -> s
            other          -> jsonText other
        quoted = jsonText (Aeson.String raw)
    in Text.drop 1 (Text.dropEnd 1 quoted)

-- | Whether a JSON scanner is inside a string literal after reading @t@,
-- starting in the given state. Backslash escapes are honoured.
stringStateAfter :: Bool -> Text -> Bool
stringStateAfter st t = fst (Text.foldl' step (st, False) t)
  where
    step (inStr, escaped) c
        | not inStr  = (c == '"', False)
        | escaped    = (True, False)
        | c == '\\' = (True, True)
        | c == '"'   = (False, False)
        | otherwise  = (True, False)

--------------------------------------------------------------------------------
-- Request capture (persists requests for the dashboard run detail)
--------------------------------------------------------------------------------

-- | Maximum bytes of a request/response body we persist before truncating.
maxBodyCapture :: Int
maxBodyCapture = 65536

-- | Record a single request/response exchange on the capture queue (no-op when
-- this run was not launched with a capture sink).
capture :: RunCtx -> Http.Request -> Either Http.HttpException Http.Response -> Double -> IO ()
capture ctx reqOrThrow eitherResp durMs =
    case rcCapture ctx of
        Nothing -> pure ()
        Just cap -> do
            seqNo <- atomically $ do
                n <- readTVar (ccSeq cap)
                writeTVar (ccSeq cap) (n + 1)
                pure n
            sentAt <- (round <$> getPOSIXTime) :: IO Int64
            let (mbBytesOut, mbReqBody) = requestBodyInfo (HC.requestBody reqOrThrow)
                (status, errMsg, mbBytesIn, respHeaders, respBody) =
                    case eitherResp of
                        Left e  -> (Nothing, Just (Text.pack (show e)), Nothing, [], BL.empty)
                        Right r -> ( Just (statusCode (Http.getStatus r))
                                   , Nothing
                                   , Just (fromIntegral (BL.length (HC.responseBody r)))
                                   , HC.responseHeaders r
                                   , HC.responseBody r
                                   )
                row = RequestRow
                    { requestId         = 0
                    , requestRunId      = ccRunId cap
                    , requestSeq        = seqNo
                    , requestSentAt     = sentAt
                    , requestDurationMs = Just durMs
                    , requestMethod     = TE.decodeUtf8With lenientDecode (HC.method reqOrThrow)
                    , requestUrl        = renderReqUrl reqOrThrow
                    , requestStatus     = status
                    , requestError      = errMsg
                    , requestBytesIn    = mbBytesIn
                    , requestBytesOut   = mbBytesOut
                    , requestWorkerId   = Just (ccWorkerId cap)
                    }
                hdrs = map (mkHeaderRow "request" . redactHeader) (HC.requestHeaders reqOrThrow)
                    ++ map (mkHeaderRow "response" . redactHeader) respHeaders
                bodies = requestBodies mbReqBody ++ [responseBodyRow respBody]
            atomically $ writeTQueue (ccQueue cap) (Just (CapturedRequest row hdrs bodies))

-- | Replace the value of a credential-bearing header (see 'isSensitiveHeader')
-- so it never reaches the run database.
redactHeader :: (HeaderName, BS.ByteString) -> (HeaderName, BS.ByteString)
redactHeader h@(name, _)
    | isSensitiveHeader (TE.decodeUtf8With lenientDecode (CaseInsensitive.original name)) =
        (name, TE.encodeUtf8 redactedValue)
    | otherwise = h

mkHeaderRow :: Text -> (HeaderName, BS.ByteString) -> RequestHeaderRow
mkHeaderRow dir (name, value) =
    RequestHeaderRow
        dir
        (TE.decodeUtf8With lenientDecode (CaseInsensitive.original name))
        (TE.decodeUtf8With lenientDecode value)

requestBodies :: Maybe BS.ByteString -> [RequestBodyRow]
requestBodies Nothing  = []
requestBodies (Just b) = [mkBodyRow "request" b]

responseBodyRow :: BL.ByteString -> RequestBodyRow
responseBodyRow = mkBodyRow "response" . BL.toStrict

mkBodyRow :: Text -> BS.ByteString -> RequestBodyRow
mkBodyRow dir bs =
    let (content, truncated) = truncateBody bs
    in RequestBodyRow dir content truncated

truncateBody :: BS.ByteString -> (Maybe BS.ByteString, Bool)
truncateBody bs
    | BS.length bs > maxBodyCapture = (Just (BS.take maxBodyCapture bs), True)
    | otherwise                     = (Just bs, False)

-- | Reconstruct a printable URL from the underlying http-client 'Request'.
renderReqUrl :: Http.Request -> Text
renderReqUrl r =
    let scheme = if HC.secure r then "https" else "http"
        host' = BS.unpack (HC.host r)
        port' = if (HC.secure r && HC.port r == 443) || (not (HC.secure r) && HC.port r == 80)
                then "" else ":" ++ show (HC.port r)
        path' = BS.unpack (HC.path r)
        qs    = BS.unpack (HC.queryString r)
    in Text.pack $ scheme ++ "://" ++ host' ++ port' ++ path'
        ++ case qs of
            ""      -> ""
            '?' : _ -> qs  -- as http-client keeps it
            _       -> '?' : qs

-- | Best-effort byte length and raw bytes of a request body. Streamed/IO
-- bodies (multipart) are counted but their bytes are not captured.
requestBodyInfo :: HC.RequestBody -> (Maybe Int, Maybe BS.ByteString)
requestBodyInfo (HC.RequestBodyLBS lbs) =
    let s = BL.toStrict lbs in (Just (BS.length s), Just s)
requestBodyInfo (HC.RequestBodyBS bs) = (Just (BS.length bs), Just bs)
requestBodyInfo (HC.RequestBodyBuilder n _) = (Just (fromIntegral n), Nothing)
requestBodyInfo (HC.RequestBodyStream n _) = (Just (fromIntegral n), Nothing)
requestBodyInfo _ = (Nothing, Nothing)
