{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE FlexibleContexts #-}

-- | TokenBucketWorkerPool uses this module to execute Scripts.
module Hh200.Execution
  ( runScriptM, runScriptMWith, runScriptFinalEnv, CourierCtx(..), CaptureCtx(..)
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
  , reportError
  ) where

-- import           System.IO (hPutStrLn, stderr, stdout, hClose, openFile, IOMode(..))
import           System.IO (hPutStr, hFlush, stderr, hClose, openFile, IOMode(..))
import           System.IO.Unsafe (unsafePerformIO)
import           Control.Concurrent.MVar (MVar, newMVar, withMVar)
import           System.Environment (lookupEnv)
import           Debug.Trace (traceM)

-- import           Control.Concurrent
-- import           Control.Concurrent.STM
-- import           Control.Concurrent.QSemN
-- import           Control.Exception        (bracket, bracket_, try, SomeException, IOException)
import           Control.Exception        (try, throwIO, Exception, IOException)
-- import           Control.Concurrent.Async (mapConcurrently, replicateConcurrently_)
import           Control.Concurrent.STM (atomically, TVar, readTVar, writeTVar, TQueue, writeTQueue)
import           Control.Monad.Reader
import           Control.Monad.State
import           Control.Monad.Trans.Maybe
-- import           Control.Monad.Trans.Except (runExceptT, ExceptT(..))
-- import           Control.Monad (foldM, forM, mzero, forever, void)
import           Control.Monad (foldM, forM, mzero)
-- import           Control.Monad (forM_, replicateM, replicateM_, when)
import qualified Control.Monad.Trans.RWS.Strict as Tf

import           Data.Traversable (for)
import           Data.Char (isAlphaNum, isDigit, isSpace)
import           Data.Either (partitionEithers)
-- import           Data.Maybe (fromMaybe)
import           Data.Int (Int64)
import           Data.Time.Clock.POSIX (getPOSIXTime)
import qualified Data.Text.Encoding as TE
import           Data.Text.Encoding.Error (lenientDecode)
-- import qualified Data.Text.Encoding.Error as TEE
import qualified Data.ByteString.Lazy as BL
import qualified Data.HashMap.Strict as HM
import qualified Data.ByteString.Char8 as BS
import qualified Data.CaseInsensitive as CaseInsensitive
import qualified Data.ByteString.Lazy.Char8 as L8
import           Data.ByteString.Lazy (fromStrict)
import qualified Data.Text as Text
import           Data.Text (Text)
import qualified Data.Aeson as Aeson (encode, decode, Value (..))
-- import           Data.Aeson (object, (.=))
-- import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Vector as V

-- import           Control.Lens ((&), (?~))
-- import           Control.Lens.At (at)

import qualified Network.HTTP.Client as HC ( method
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
                                           , RequestBody (RequestBodyBS, RequestBodyLBS, RequestBodyBuilder, RequestBodyStream)
                                           , streamFile
                                           )
import qualified Network.HTTP.Client.MultipartFormData as HCMP
import           Network.HTTP.Client.MultipartFormData (partFileSource, formDataBody)
import           Network.HTTP.Types.Status
import           Network.HTTP.Types.URI (urlEncode)
-- import           Network.HTTP.Types.Header (HeaderName, ResponseHeaders)
import           Network.HTTP.Types.Header (HeaderName)
-- import           Network.HTTP.Simple (setRequestBodyFile, setRequestBody, setRequestBodyJSON)
import           Network.HTTP.Simple (setRequestBody, setRequestBodyJSON)
import qualified Network.HTTP.Client.Internal as HI

import qualified BEL
import qualified Hh200.Http as Http
import qualified Network.HTTP.Client as HCE (HttpException (..), HttpExceptionContent (..))
import           Control.Exception        (displayException, fromException)
import qualified Network.TLS as TLS
import           Hh200.Inputs (FilePolicy, defaultFilePolicy, ScriptInputError (..), readVarValue)
import           Hh200.Database (CapturedRequest (..), RequestRow (..), RequestHeaderRow (..), RequestBodyRow (..))
import           Hh200.Types
-- import           Hh200.Scanner (gatherHostInfo)

-- experimentalRequestBodyFile = setRequestBody . HI.RequestBodyIO . HC.streamFile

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
data AssertionFailure = AssertionFailure String
    deriving (Show)

instance Exception AssertionFailure

type HhValue = Int
data HhRequestBody =
    RBJson        HhValue
  | RBFormUrl     [(Text, Text)]
  | RBMultipart   [BodyPart]
  | RBRaw         BS.ByteString Text  -- raw body + content-type

bodyPartToPart :: BodyPart -> HCMP.Part
bodyPartToPart (BodyPartFile field fp) = partFileSource field fp
bodyPartToPart (BodyPartText field val) = HCMP.partBS field (TE.encodeUtf8 val)

applyBody :: HhRequestBody -> HI.Request -> IO HI.Request
applyBody (RBMultipart parts) req =
    -- formDataBody :: MonadIO m => [Part] -> Request -> m Request
    -- Add form data to the Request. This sets a new requestBody, adds a content-type request header and changes the method to POST.

    formDataBody (map bodyPartToPart parts) req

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


-- -- experimentalRequestBodyFile'' :: FilePath -> H.Request -> IO (Either IOException H.Request)
-- experimentalRequestBodyFile'' path req = runExceptT $ do
--   bytes <- ExceptT $ try @IOException (BS.readFile path)
--   pure $ setRequestBody (HI.RequestBodyBS bytes) req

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
--   Null     ⊆  anything
--   Scalar   ⊆  same scalar
--   Array a  ⊆  Array b  iff every element of a has a match in b (multiset-style)
--   Object a ⊆  Object b iff every key in a exists in b with a subset value
--   mixed types → False
isSubset :: Aeson.Value -> Aeson.Value -> Bool
isSubset Aeson.Null _ = True
isSubset _ Aeson.Null = False  -- nothing is subset of Null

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
        Nothing -> RhsDict HM.empty
        Just rs -> rpResponseHeaders rs

-- Procedure "may" fail early, "reads" an execution context,
-- "writes" log as it runs, modifies environment "states" while doing IO.
type ProcM = MaybeT (Tf.RWST RunCtx Log Env IO)

-- -- Mechanically, this is a corollary to http-client's defaultRequest.
-- --
-- -- "A default request value, a GET request of localhost/:80, with an empty
-- -- request body." - http-client hoogle
-- defaultCallItem :: CallItem
-- defaultCallItem = CallItem
--   { ciDeps = []
--   , ciName = "default"
--   , ciRequestSpec = RequestSpec
--     { rqMethod = "GET"
--     -- , rqUrl = "http://localhost:80"
--     , rqHeaders = RhsDict HM.empty
--     -- , rqConfigs = RhsDict HM.empty
--     , rqBody = ""
--     }
--   , ciResponseSpec = Nothing
--   }

-- headersToAeson :: [(HeaderName, BS.ByteString)] -> Aeson.Value
-- headersToAeson hdrs = Aeson.Object $ KeyMap.fromList $ 
--     map (\(k, v) -> (Key.fromText (Text.pack (BS.unpack (CaseInsensitive.original k))), Aeson.String (TE.decodeUtf8With TEE.lenientDecode v))) hdrs

asBS :: Aeson.Value -> BS.ByteString
asBS (Aeson.String t) = TE.encodeUtf8 t
asBS v                = BL.toStrict (Aeson.encode v)

data CourierCtx = CourierCtx
  { courierName    :: Text
  , courierCapture :: Maybe CaptureCtx
  , courierFiles   :: FilePolicy  -- ^ where @file,@/@base64-file,@ paths resolve
  , courierManager :: Http.Manager  -- ^ reused across iterations (connection pool)
  }

-- | The reader environment threaded through 'ProcM': the shared HTTP manager
-- plus, optionally, the per-run capture sink that persists requests.
data RunCtx = RunCtx
  { rcManager :: Http.Manager
  , rcCapture :: Maybe CaptureCtx
  , rcFiles   :: FilePolicy
  }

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
    _undefined <- Tf.runRWST (runMaybeT course) (RunCtx (courierManager ctx) (courierCapture ctx) (courierFiles ctx)) env
    pure ()

-- | Like 'runScriptMWith', but return the env after the last call item, which
-- holds the last request and response ('BEL.storedResponse'). Throws like it
-- does: a failed check, a request without a response, or bad input. A script
-- with no call items returns the env it was given, with no stored response.
runScriptFinalEnv :: CourierCtx -> Script -> Env -> IO Env
runScriptFinalEnv ctx script env = do
    let course :: ProcM CallItem = courseFrom (Just ctx) script
    (_, final, _) <- Tf.runRWST (runMaybeT course) (RunCtx (courierManager ctx) (courierCapture ctx) (courierFiles ctx)) env
    pure final

runScriptM :: Script -> Env -> IO ()
runScriptM script env = do
    let course :: ProcM CallItem = courseFrom Nothing script
    mgr <- Http.newManager Http.defaultTlsOptions
    _undefined <- Tf.runRWST (runMaybeT course) (RunCtx mgr Nothing defaultFilePolicy) env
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

specResponseBody :: CallItem -> String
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
                (_, Just (ResponseSquareAsserts d)) -> map Text.pack d
                _ -> []

-- isHhFilePrefix :: Text -> Bool
-- isHhFilePrefix _ = False

-- goal in order: multipartSq, rqUrl, test braced interpolation
buildRequest :: Maybe CourierCtx -> Env -> CallItem -> IO Http.Request
buildRequest mcc env CallItem { ciRequestSpec = RequestSpec { rqMethod
                                                        , rqUrl
                                                        , rqHeaders = RhsDict dHeaders
                                                        , rqBody
                                                        , rqSquares = RequestSquares { sqQuery = querySq, sqForm = formSq, sqMultipart = multipartSq, sqCookies = cookiesSq } } } = do
    eHeaders <- renderRqHeaders
    eUrl <- renderRqUrl

    initReq :: HI.Request <- HC.parseRequest eUrl
    let req = initReq { HC.method = BS.pack rqMethod }

    renderedForm <- renderRequestForm env formSq
    renderedCookies <- renderRequestCookies env cookiesSq

    let allHeaders = renderedCookies ++ case mcc of
            Nothing -> eHeaders
            Just cc -> (CaseInsensitive.mk "x-hh-vu", TE.encodeUtf8 $ courierName cc) : eHeaders

    case multipartSq of
        Just (RequestSquareMultipart (RhsDict d)) -> handleMultipart req d allHeaders
        _                                         -> handleBody req renderedForm allHeaders

    where
    handleMultipart :: HI.Request -> HM.HashMap Text [BEL.Part] -> [(HeaderName, BS.ByteString)] -> IO HI.Request
    handleMultipart req d hs = do
        bodyParts <- for (HM.toList d) $ \ (fieldName, parts) -> do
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
        let existingHdrs = HC.requestHeaders got
        pure $ got { HC.requestHeaders = existingHdrs ++ hs }

    handleBody :: HI.Request -> String -> [(HeaderName, BS.ByteString)] -> IO HI.Request
    handleBody req renderedForm hs = do
        bodyContent <- if null renderedForm
            then TE.encodeUtf8 <$> renderBody env (Text.pack rqBody)
            else pure (TE.encodeUtf8 (Text.pack renderedForm))
        -- A body that is one template is JSON if its value is: the template
        -- itself only looks like JSON.
        let bodyIsJson = case loneTemplate (Text.pack rqBody) of
                Just _  -> maybe False (const True)
                               (Aeson.decode (BL.fromStrict bodyContent) :: Maybe Aeson.Value)
                Nothing -> looksLikeJson rqBody
            contentType
                | not (null renderedForm)   = "application/x-www-form-urlencoded"
                | bodyIsJson                = "application/json"
                | otherwise                 = "text/plain"
            userSetsContentType = any ((== "content-type") . CaseInsensitive.foldedCase . fst) hs
            headers
                | userSetsContentType = hs
                | otherwise           = (CaseInsensitive.mk "Content-Type", contentType) : hs
        pure $ req { HC.requestHeaders = headers
                   , HC.requestBody = HC.RequestBodyLBS (BL.fromStrict bodyContent)
                   }

    looksLikeJson :: String -> Bool
    looksLikeJson b = case dropWhile (`elem` (" \t\r\n" :: String)) b of
        ('{':_) -> True
        ('[':_) -> True
        _       -> False

    renderRqUrl :: IO String
    renderRqUrl = do
        renderedQuery <- renderRequestQuery env querySq
        renderRequestUrlHelper rqUrl renderedQuery

    renderRequestUrlHelper :: LexedUrl -> String -> IO String
    renderRequestUrlHelper (LexedUrlFull s) renderedQuery = pure $ case renderedQuery of
        "" -> s
        qs -> s ++ "?" ++ qs
    renderRequestUrlHelper (LexedUrlSegments urlParts) renderedQuery = do
        renderedUrlParts <- forM urlParts $ \part -> do
            rendered <- BEL.render env (Aeson.String "") [part]
            pure $ case rendered of
                Aeson.String t -> Text.unpack t
                v -> BS.unpack (BL.toStrict (Aeson.encode v))
        -- The parts are the template's literal and {{ }} pieces in order, not
        -- path segments, so they join with nothing.
        let fullUrl = concat renderedUrlParts
        pure $ case renderedQuery of
            "" -> fullUrl
            qs -> fullUrl ++ "?" ++ qs

    renderRqHeaders :: IO [(HeaderName, BS.ByteString)]
    renderRqHeaders = for (HM.toList dHeaders)
        (\ (k, v :: [BEL.Part]) -> do
            e <- renderOrEmpty env v
            pure (asHeaderName k, TE.encodeUtf8 e))

    -- -- renderRequestUrl :: BEL.Env -> LexedUrl -> String -> IO String
    -- renderRequestUrl :: String -> IO String
    -- renderRequestUrl renderedQuery = case rqUrl of
    --     LexedUrlFull s -> pure $ case renderedQuery of
    --         "" -> s
    --         qs -> s ++ "?" ++ qs
    --     LexedUrlSegments urlParts -> do
    --         renderedUrlParts <- forM urlParts $ \part -> do
    --             rendered <- BEL.render env (Aeson.String "") [part]
    --             pure $ case rendered of
    --                 Aeson.String t -> Text.unpack t
    --                 v -> BS.unpack (BL.toStrict (Aeson.encode v))
    --         let fullUrl = intercalate "/" renderedUrlParts
    --         pure $ case renderedQuery of
    --             "" -> fullUrl
    --             qs -> fullUrl ++ "?" ++ qs

-- Exceptions:  when running ProcM
-- offline HttpExceptionRequest  -handling->  print
-- http client lib internal error  -handling->  halt (graceful if free)
courseFrom :: Maybe CourierCtx -> Script -> ProcM CallItem
-- courseFrom :: Script -> ProcM CallItem
courseFrom mcc x = do
    lift $ Tf.tell [ScriptStart (length $ callItems x)]
    ctx <- ask
    go ctx (callItems x)

    where  -- goal in order: multipartSq, rqUrl, test braced interpolation
    -- ??: print offline HttpExceptionRequest to user right away (or otherwise).
    -- ??: handle multipart file not found
    -- go :: RunCtx -> [CallItem] -> ProcM CallItem
    go _ [] = mzero
    go ctx (ci:rest) = do
    -- go [] = mzero
        lift $ Tf.tell [ItemStart (ciName ci)]

        -- [Vars] and the unbound-variable check, before anything is sent.
        envBefore <- get
        prepared <- liftIO $ prepareCallItem (rcFiles ctx) envBefore ci
        env <- case prepared of
            Left msg -> liftIO $ do
                reportError ("error: " ++ callItemLabel ci ++ ": " ++ msg)
                throwIO (ScriptInputError msg)
            Right e -> put e >> pure e
        reqOrThrow <- liftIO $ buildRequest mcc env ci
        liftIO $ whenDebug ("request: " ++ BS.unpack (HC.method reqOrThrow)
            ++ " " ++ Text.unpack (renderReqUrl reqOrThrow)
            ++ "\n" ++ traceHeaders (HC.requestHeaders reqOrThrow))

        eitherResp <- liftIO $ do
            t0 <- getPOSIXTime
            r <- (try (Http.httpLbs reqOrThrow (rcManager ctx))) :: IO (Either Http.HttpException Http.Response)
            t1 <- getPOSIXTime
            capture ctx reqOrThrow r (realToFrac ((t1 - t0) * 1000) :: Double)
            pure r
        case eitherResp of
            Left e -> do
                -- https://hackage-content.haskell.org/package/http-client-0.7.19/docs/src/Network.HTTP.Client.Types.html#HttpException

                lift $ Tf.tell [HttpError (show e)]
                liftIO $ reportError ("error: " ++ callItemLabel ci ++ ": " ++ describeHttpException e
                                      ++ "\n" ++ present ci)
                liftIO $ throwIO e
            Right gotResp -> do
                liftIO $ whenDebug ("response: status=" ++ show (statusCode (Http.getStatus gotResp))
                    ++ " body=" ++ take 1000 (L8.unpack (HC.responseBody gotResp)))
                let envWithResp = env { BEL.storedResponse = gotResp
                                      , BEL.storedRequest = reqOrThrow
                                      }
                f <- liftIO (upsertCaptures envWithResp ci)
                modify f

                env' <- get

                ok <- liftIO (userAssertions env' ci)
                if not ok then do
                    liftIO $ reportError (present ci)
                    liftIO (throwIO (AssertionFailure (ciName ci)))
                else
                    go ctx rest

    -- Status code assertion first, then all other checks (headers, body, and
    -- expressions about the response).
    userAssertions :: BEL.Env -> CallItem -> IO Bool
    userAssertions env' ci = do
        let expectCodes = specCodesOr200 ci
            gotResp :: HC.Response L8.ByteString = BEL.storedResponse env'
            gotStatus = Http.getStatus gotResp

        if gotStatus `notElem` expectCodes then
            failWith ("status=" ++ show gotStatus ++ ", expect=" ++ show
                      expectCodes)
        else do
            -------------------------------------------------------------------
            -- Collect response headers checks. Can contain BEL parts.
            -------------------------------------------------------------------
            renderedHeaders <- renderHeadersMap env' (expectHeadersOrMt ci)

            let completeCheckedHeaders =
                    case length renderedHeaders of
                        -- Nothing to collect.
                        0 -> True
                        -- Default: assert subset of actual response headers.
                        _ ->
                            let gotRespHeaders =
                                    HM.fromList (HC.responseHeaders gotResp) in

                            HM.isSubmapOfBy (\ a b -> (asBS a) == b)
                                            renderedHeaders
                                            gotRespHeaders

            -------------------------------------------------------------------
            -- Check response body. Can contain BEL parts.
            --
            -- Default: assert subset of actual response body if it's json.
            -------------------------------------------------------------------

            let expectRespBody :: L8.ByteString = BL.fromStrict (TE.encodeUtf8 (Text.pack (specResponseBody ci)))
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
            -- BEL prints), but single False indicates for the whole [Asserts]
            -- block to be failing.
            -------------------------------------------------------------------
            expressions <- BEL.mapEval env' (specAssertionsOrMt ci)
            let aesonValues = map BEL.finalValue expressions

            pure $ and [ Aeson.Bool False `notElem` aesonValues
                       , completeCheckedHeaders
                       , completeCheckedJsonBody
                       ]

    -- Reduce captures to Env extensions.
    upsertCaptures :: BEL.Env -> CallItem -> IO (b0 -> BEL.Env)
    upsertCaptures env' ci = do
        let RhsDict c = specCapturesOrMt ci

        ext <- foldlWithKeyM'
            (\ acc bK (bV :: [BEL.Part]) -> do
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
prepareCallItem :: FilePolicy -> BEL.Env -> CallItem -> IO (Either String BEL.Env)
prepareCallItem policy env ci = do
    whenDebug ("external vars: " ++ summarizeBindings (BEL.bindings env))
    let varsDict = case sqVars (rqSquares (ciRequestSpec ci)) of
            Just (RequestSquareVars (RhsDict d)) -> d
            _ -> HM.empty
        unboundInVars = unboundIn env (concat (HM.elems varsDict))
    results <- for (HM.toList varsDict) $ \(name, parts) -> do
        rendered <- renderKeepingType env parts
        value <- case rendered of
            Aeson.String t -> readVarValue policy t
            other -> pure (Right other)
        pure $ either (\e -> Left ("[Vars] " ++ Text.unpack name ++ ": " ++ e)) (\v -> Right (name, v)) value
    let (errs, bound) = partitionEithers results
        env' = env { BEL.bindings = HM.union (HM.fromList bound) (BEL.bindings env) }
        unbound = unboundInVars ++ unboundNames env' ci
    whenDebug ("after [Vars]: " ++ summarizeBindings (BEL.bindings env'))
    pure $ case (errs, unbound) of
        (e : _, _) -> Left e
        ([], []) -> Right env'
        ([], names) -> Left $
            "unbound variable" ++ (if length names > 1 then "s " else " ")
            ++ intercalate ", " (map (\n -> "{{" ++ Text.unpack n ++ "}}") (dedupe names))
            ++ "; bind with --var NAME=VALUE, HH200_VAR_NAME, [Vars] or [Captures]"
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
    dictParts (RhsDict d) = concat (HM.elems d)
    bodyParts = map BEL.L (templates (Text.pack (rqBody rs)))
    templates t = case Text.breakOn "{{" t of
        (_, rest) | Text.null rest -> []
        (_, rest) -> case Text.breakOn "}}" (Text.drop 2 rest) of
            (_, close) | Text.null close -> []
            (expr, close) -> expr : templates (Text.drop 2 close)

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
callItemLabel :: CallItem -> String
callItemLabel ci
    | not (null (ciName ci)) = ciName ci
    | otherwise = rqMethod rs ++ " " ++ url
  where
    rs = ciRequestSpec ci
    url = case rqUrl rs of
        LexedUrlFull s -> s
        LexedUrlSegments ps -> concatMap urlPart ps
    urlPart (BEL.R t) = Text.unpack t
    urlPart (BEL.L t) = "{{" ++ Text.unpack t ++ "}}"

failWith :: String -> IO Bool
failWith msg = reportError msg >> pure False

-- | Write a message and a newline to stderr in one piece. Every VU reports
-- from its own thread: without the lock, messages written at once interleave
-- (character by character on an unbuffered stderr), and the VUs queue on the
-- handle long enough that a timed run can end before they report failing.
-- The CLI line-buffers stderr so a message costs a write per line, not per
-- character.
reportError :: String -> IO ()
reportError msg = withMVar stderrLock $ \() -> hPutStr stderr (msg ++ "\n") >> hFlush stderr

stderrLock :: MVar ()
stderrLock = unsafePerformIO (newMVar ())
{-# NOINLINE stderrLock #-}

-- | One line saying why a request got no response (connection refused,
-- timeout, bad URL, ...), for the user rather than for a debugger.
describeHttpException :: Http.HttpException -> String
describeHttpException (HCE.InvalidUrlException url reason) =
    "invalid URL " ++ show url ++ ": " ++ reason
describeHttpException (HCE.HttpExceptionRequest _ content) = case content of
    HCE.ConnectionFailure e -> "connection failed: " ++ displayException e
    HCE.ConnectionTimeout   -> "connection timed out"
    HCE.ResponseTimeout     -> "no response before the timeout"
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

-- | Print a debug line to stderr, but only when @HH200_DEBUG@ is set. Purely a
-- diagnostic aid (e.g. verifying a Resend email run); normal runs stay quiet.
whenDebug :: String -> IO ()
whenDebug msg = do
    mDbg <- lookupEnv "HH200_DEBUG"
    case mDbg of
        Just _  -> traceM ("[hh200] " ++ msg)
        Nothing -> pure ()

-- | Render an env's bindings as @NAME=value@ lines. Short values (secrets,
-- tokens, capture ids) print in full; anything longer than 80 chars — a base64
-- attachment, say — is summarized with a length so we don't dump megabytes.
summarizeBindings :: HM.HashMap Text Aeson.Value -> String
summarizeBindings = unlines . map fmt . HM.toList
  where
    fmt (k, v) = Text.unpack k ++ "=" ++ summarizeValue v

summarizeValue :: Aeson.Value -> String
summarizeValue (Aeson.String s)
    | Text.length s > 80 = Text.unpack (Text.take 40 s) ++ "…<len " ++ show (Text.length s) ++ ">"
    | otherwise          = Text.unpack s
summarizeValue v = BS.unpack (BL.toStrict (Aeson.encode v))

-- | Render request headers as @Name: value@ lines, values in full.
traceHeaders :: [(HeaderName, BS.ByteString)] -> String
traceHeaders = unlines . map fmt
  where
    fmt (k, v) = BS.unpack (CaseInsensitive.original k) ++ ": " ++ BS.unpack v


-- triggerEmergencyShutdown :: TVar Bool -> IO ()
-- triggerEmergencyShutdown flag = do
--     putStrLn "🚨 EMERGENCY SHUTDOWN TRIGGERED"
--     atomically $ writeTVar flag True

asHeaderName :: Text -> HeaderName
asHeaderName t = CaseInsensitive.mk (TE.encodeUtf8 t)


-- renderRhsDict :: BEL.Env -> RhsDict -> IO [(HeaderName, BS.ByteString)]
-- renderRhsDict env (RhsDict dict) = do
--     results <- HM.traverseWithKey (renderHeader env) dict
--     let toByteStringPairs = map (\(k, v) -> (CaseInsensitive.mk (TE.encodeUtf8 k), v))
--     pure $ toByteStringPairs $ HM.toList results
--
--     where
--     renderHeader :: BEL.Env -> Text -> [BEL.Part] -> IO BS.ByteString
--     renderHeader env _ parts = do
--         val <- BEL.render env (Aeson.String "") parts
--         pure $ case val of
--             Aeson.String s -> TE.encodeUtf8 s
--             _ -> TE.encodeUtf8 (Text.pack $ show val)

renderOrEmpty :: BEL.Env -> [BEL.Part] -> IO Text
renderOrEmpty env parts = do
    av <- BEL.render env (Aeson.String "") parts
    pure $ case av of
        Aeson.String s -> s
        _ -> error "shouldn't have happened"

-- | Render expected response headers.
renderHeadersMap :: BEL.Env -> RhsDict
                 -> IO (HM.HashMap (CaseInsensitive.CI BS.ByteString) Aeson.Value)
renderHeadersMap env (RhsDict expectHeaders) =
    foldM (\ acc (k, parts) -> do
               rendered <- BEL.render env (Aeson.String "") parts
               let ciKey = CaseInsensitive.mk (TE.encodeUtf8 k)
               pure $ HM.insert ciKey rendered acc )
          HM.empty
          (HM.toList expectHeaders)

renderRequestQuery :: BEL.Env -> Maybe RequestSquare -> IO String
renderRequestQuery _ Nothing = pure ""
renderRequestQuery env' (Just (RequestSquareQuery (RhsDict qp))) = do
    pairs <- forM (HM.toList qp) $ \ (k, parts) -> do
        rendered <- BEL.render env' (Aeson.String "") parts
        -- ??: pattern matching might not be necessary if BEL.render Aeson output is stable
        let bsValue = case rendered of
                Aeson.String t -> TE.encodeUtf8 t
                v -> BL.toStrict (Aeson.encode v)
        pure $ BS.unpack (urlEncode True (TE.encodeUtf8 k) <> "=" <> urlEncode True bsValue)
    pure $ intercalate "&" pairs
renderRequestQuery _ _ = pure ""

renderRequestForm :: BEL.Env -> Maybe RequestSquare -> IO String
renderRequestForm _ Nothing = pure ""
renderRequestForm env' (Just (RequestSquareForm (RhsDict formFields))) = do
    pairs <- forM (HM.toList formFields) $ \ (k, parts) -> do
        rendered <- BEL.render env' (Aeson.String "") parts
        let bsValue = case rendered of
                Aeson.String t -> TE.encodeUtf8 t
                v -> BL.toStrict (Aeson.encode v)
        pure $ BS.unpack (urlEncode True (TE.encodeUtf8 k) <> "=" <> urlEncode True bsValue)
    pure $ intercalate "&" pairs
renderRequestForm _ _ = pure ""

renderRequestCookies :: BEL.Env -> Maybe RequestSquare -> IO [(HeaderName, BS.ByteString)]
renderRequestCookies _ Nothing = pure []
renderRequestCookies env' (Just (RequestSquareCookies (RhsDict ck))) = do
    pairs <- forM (HM.toList ck) $ \ (k, parts) -> do
        rendered <- BEL.render env' (Aeson.String "") parts
        let bsValue = case rendered of
                Aeson.String t -> TE.encodeUtf8 t
                v -> BL.toStrict (Aeson.encode v)
        pure (Text.unpack k ++ "=" ++ BS.unpack bsValue)
    let cookieHeader = BS.pack $ intercalate "; " pairs
    pure [(CaseInsensitive.mk "Cookie", cookieHeader)]
renderRequestCookies _ _ = pure []

-- | Interpolate a request body. A body that is one template, such as
-- @{{BODY}}@, is that value: a string as its text (so @--var 'BODY={"a":1}'@
-- sends the object), anything else as its JSON encoding. Any other body that
-- looks like JSON goes through 'renderJsonBody', the rest 'renderTextBody'.
renderBody :: BEL.Env -> Text -> IO Text
renderBody env body = case loneTemplate body of
    Just expr -> pure $ case BEL.evalText env (Text.strip expr) of
        Aeson.String s -> s
        other -> jsonText other
    Nothing
        | Text.take 1 (Text.stripStart body) `elem` ["{", "["] -> renderJsonBody env body
        | otherwise -> renderTextBody env body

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
-- An unterminated @{{@ is left as is; a body without @{{@ is unchanged.
renderJsonBody :: BEL.Env -> Text -> IO Text
renderJsonBody = renderBodyWith (\inStr v -> if inStr then escapeInString v else jsonText v)

-- | Interpolate @{{expr}}@ in a body that isn't JSON (e.g. a form body from
-- curl's @-d a=b@): a string is spliced as its raw text, anything else as its
-- JSON encoding.
renderTextBody :: BEL.Env -> Text -> IO Text
renderTextBody = renderBodyWith (\_ v -> case v of
    Aeson.String s -> s
    other -> jsonText other)

-- | Shared scanner for body interpolation. The splice function gets whether
-- the template sits inside a JSON string literal, and the value.
renderBodyWith :: (Bool -> Aeson.Value -> Text) -> BEL.Env -> Text -> IO Text
renderBodyWith splice env = fmap Text.concat . go False
  where
    go :: Bool -> Text -> IO [Text]
    go inStr t
        | Text.null t = pure []
        | otherwise =
            case Text.breakOn "{{" t of
                (before, rest)
                    | Text.null rest -> pure [t]
                    | otherwise ->
                        case Text.breakOn "}}" (Text.drop 2 rest) of
                            (_, close) | Text.null close -> pure [t]
                            (expr, close) -> do
                                let inStr' = stringStateAfter inStr before
                                v <- evalExpr expr
                                let spliced = splice inStr' v
                                more <- go inStr' (Text.drop 2 close)
                                pure (before : spliced : more)

    -- Pure: no printing and no clipboard side effects (bel-expr 'evalText').
    evalExpr :: Text -> IO Aeson.Value
    evalExpr expr = pure (BEL.evalText env (Text.strip expr))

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
-- More lib than app code
--------------------------------------------------------------------------------
intercalate :: String -> [String] -> String
intercalate _ [] = ""
intercalate _ [x] = x
intercalate sep (x:xs) = x ++ sep ++ intercalate sep xs

foldlWithKeyM' :: (Monad m) => (a -> k -> v -> m a)
                            -> a
                            -> HM.HashMap k v
                            -> m a
foldlWithKeyM' f z0 hm = foldM step z0 (HM.toList hm)
    where
    step !acc (k, v) = f acc k v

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
        ++ if null qs then "" else "?" ++ qs

-- | Best-effort byte length and raw bytes of a request body. Streamed/IO
-- bodies (multipart) are counted but their bytes are not captured.
requestBodyInfo :: HC.RequestBody -> (Maybe Int, Maybe BS.ByteString)
requestBodyInfo (HC.RequestBodyLBS lbs) =
    let s = BL.toStrict lbs in (Just (BS.length s), Just s)
requestBodyInfo (HC.RequestBodyBS bs) = (Just (BS.length bs), Just bs)
requestBodyInfo (HC.RequestBodyBuilder n _) = (Just (fromIntegral n), Nothing)
requestBodyInfo (HC.RequestBodyStream n _) = (Just (fromIntegral n), Nothing)
requestBodyInfo _ = (Nothing, Nothing)
