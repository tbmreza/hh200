-- goal: subcommand generate writes latest-report.json
-- asserts xdg installed sqlite
{-# LANGUAGE DuplicateRecordFields #-}
-- {-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE InstanceSigs #-}

module Hh200.Cli
  ( cli
  , mkArgs
  , go, Args(..)
  ) where


import           Options.Applicative
import           Control.Monad (forM_, void, when)
import           System.Posix.Signals (installHandler, sigINT, Handler(CatchOnce))
import           System.Exit (exitWith, ExitCode(ExitFailure))
import           System.IO (BufferMode (..), hPutStrLn, hSetBinaryMode, hSetBuffering, stderr, stdout)
import qualified System.IO (hFlush)
import           System.Directory (getCurrentDirectory, doesFileExist)
import           System.Environment (getEnvironment)
import           System.FilePath (takeDirectory, takeFileName)
import           Hh200.Inputs (RunInputs (..), FilePolicy (..), externalVars, parseVarArg)
import qualified Data.Aeson as Json (encode)
import           Data.Maybe (fromMaybe)
import           Data.Text (Text, pack)
import qualified Data.ByteString.Lazy as BL


import           Hh200.Version (versionString)
import           Hh200.Types
import qualified Hh200.Scanner as Scanner
import qualified Hh200.Curl as Curl
import           Hh200.Database (HtmlReportData, initDb)
import qualified Hh200.Database as AppDb
import           Hh200.LanguageServer (runTcp, runStdio)
import           Hh200.McpServer (runMcpStdio)
import           Hh200.Dashboard (startServer)
import           Hh200.Runner (ForegroundRun (..), defaultRunName, fetchBody, runForeground)
import qualified Hh200.Http as Http


data Args = Args
  { mode ::        MainThread
  , source ::      Maybe String  -- used for both FilePath and Snippet sources
  , version ::     Bool
  , call ::        Bool
  , nvu ::         Int
  , duration ::    Int
  , lsp ::         Maybe Int
  , lspStdio ::    Bool
  , mcpStdio ::    Bool
  , vars ::        [String]  -- ^ raw --var NAME=VALUE arguments
  , curlSnippet :: Bool      -- ^ --curl: SOURCE is a curl snippet (or - for stdin)
  , emitHhs ::     Bool      -- ^ --emit-hhs: print the snippet as .hhs instead of running it
  , insecure ::    Bool      -- ^ --insecure: don't verify TLS certificates
  , caCerts ::     [FilePath] -- ^ --cacert PATH: extra CAs to trust (repeatable)
  , output ::      Maybe FilePath -- ^ -o PATH: write the last response body there (- for stdout)
  } deriving (Show, Eq)

data MainThread =
    HttpLoad
  | Browse { browsePort :: Int }
  | Generate { generateOut :: Maybe FilePath }
  | Lsp { lspTcp :: Maybe Int }
  | Analyze { analyzeOpts :: AnalyzeOptions }
    deriving (Show, Eq)

-- | How `hh200 analyze` renders its result. Open to future formats (YAML, ...).
data OutputFormat =
    FmtText
  | FmtJson
    deriving (Show, Eq)

-- | Options for the analyze (static-check / config-resolution) mode. Kept open
-- so future use cases (snippet/stdin source, more formats, file output,
-- selecting config sources) are additive fields rather than new top-level flags.
data AnalyzeOptions = AnalyzeOptions
  { analyzeSource :: Maybe String   -- path; future: snippet, stdin
  , analyzeFormat :: OutputFormat
  , analyzeOut    :: Maybe FilePath -- where to write; Nothing = stdout
  } deriving (Show, Eq)


cli :: IO ()
cli = do
    -- Unbuffered (the default), stderr writes a character at a time, which
    -- is slow when thousands of VUs report errors (see 'reportError').
    hSetBuffering stderr LineBuffering
    go =<< execParser inst

inst :: ParserInfo Args
inst = info (helper <*> (subcommands <|> mainCommand))
            (fullDesc <> header "Run hh200 scripts")
    where
    subcommands :: Parser Args
    subcommands = subparser
      ( command "browse"   (info (helper <*> subBrowse)   (progDesc "Launch the dashboard"))
     <> command "generate" (info (helper <*> subGenerate) (progDesc "Write an HTML report"))
     <> command "lsp"      (info (helper <*> subLsp)      (progDesc "Run the language server (stdio by default)"))
     <> command "analyze"  (info (helper <*> subAnalyze)  (progDesc "Resolve config / static-check without running side effects"))
      )

    subBrowse :: Parser Args
    subBrowse = setBrowseMode <$> portOption where
        setBrowseMode :: Int -> Args
        setBrowseMode p = mkArgs { mode = Browse { browsePort = p } }

        portOption :: Parser Int
        portOption = option auto
          ( long "port"
         <> short 'p'
         <> help "HTTP port for dashboard"
         <> value 8089
         <> showDefault
          )

    subGenerate :: Parser Args
    subGenerate = setGenerateMode <$> outOption where
        setGenerateMode :: Maybe FilePath -> Args
        setGenerateMode out = mkArgs { mode = Generate { generateOut = out } }

        outOption :: Parser (Maybe FilePath)
        outOption = optional $ strOption
          ( long "out"
         <> short 'o'
         <> metavar "PATH"
         <> help "Where to write the report (default: XDG data dir / latest-report.html)"
          )

    subLsp :: Parser Args
    subLsp = setLspMode <$> tcpOption where
        setLspMode :: Maybe Int -> Args
        setLspMode p = mkArgs { mode = Lsp { lspTcp = p } }

        tcpOption :: Parser (Maybe Int)
        tcpOption = optional $ option auto
          ( long "tcp"
         <> metavar "PORT"
         <> help "Serve the language server over TCP on 127.0.0.1:PORT (default: stdio)"
          )

    subAnalyze :: Parser Args
    subAnalyze = setAnalyzeMode <$> sourceArg <*> formatFlag <*> outOption where
        setAnalyzeMode :: Maybe String -> OutputFormat -> Maybe FilePath -> Args
        setAnalyzeMode src fmt out = mkArgs { mode = Analyze (AnalyzeOptions src fmt out) }

        sourceArg :: Parser (Maybe String)
        sourceArg = optional $ argument str
            (metavar "SOURCE" <> help "Path of source program")

        formatFlag :: Parser OutputFormat
        formatFlag = flag FmtText FmtJson
            (long "json" <> help "Emit the resolved config / analysis as JSON")

        outOption :: Parser (Maybe FilePath)
        outOption = optional $ strOption
          ( long "out"
         <> short 'o'
         <> metavar "PATH"
         <> help "Write output to PATH (default: stdout)"
          )

mainCommand :: Parser Args
mainCommand = build <$> sourceArgument
                    <*> versionFlag
                    <*> callFlag
                    <*> nvuOption
                    <*> durationOption
                    <*> lspPortOption
                    <*> lspStdioFlag
                    <*> mcpStdioFlag
                    <*> varOptions
                    <*> curlFlag
                    <*> emitHhsFlag
                    <*> insecureFlag
                    <*> caCertOptions
                    <*> outputOption
    where
    build :: Maybe String -> Bool -> Bool -> Int -> Int -> Maybe Int -> Bool -> Bool -> [String] -> Bool -> Bool -> Bool -> [FilePath] -> Maybe FilePath -> Args
    build src ver cl n dur lspP lspS mcpS vs cu em ins cas out = mkArgs
      { source      = src
      , version     = ver
      , call        = cl
      , nvu         = n
      , duration    = dur
      , lsp         = lspP
      , lspStdio    = lspS
      , mcpStdio    = mcpS
      , vars        = vs
      , curlSnippet = cu
      , emitHhs     = em
      , insecure    = ins
      , caCerts     = cas
      , output      = out
      }

sourceArgument :: Parser (Maybe String)
sourceArgument = optional $ argument str
    (metavar "SOURCE" <> help "Path of source program")
 
versionFlag :: Parser Bool
versionFlag = switch
    (long "version" <> short 'V' <> help "Print version info and exit")

nvuOption :: Parser Int
nvuOption = option auto
  ( long "nvu"
 <> short 'n'
 <> metavar "N"
 <> help "Number of virtual users"
 <> value 1
 <> showDefault
  )
 
callFlag :: Parser Bool
callFlag = switch
    (long "call" <> short 'C' <> help "Execute a script snippet directly")
 
durationOption :: Parser Int
durationOption = option auto
  ( long "duration"
 <> short 't'
 <> metavar "S"
 <> help "Set duration of load test execution in seconds"
 <> value 0
 <> showDefault
  )
 
lspPortOption :: Parser (Maybe Int)
lspPortOption = optional $ option auto
    (long "lsp" <> short 'd' <> metavar "PORT" <> help "Run hh200 language server over TCP (deprecated: use `hh200 lsp --tcp PORT`)")

lspStdioFlag :: Parser Bool
lspStdioFlag = switch
    (long "lsp-stdio" <> help "Run hh200 language server over stdio (deprecated: use `hh200 lsp`)")

varOptions :: Parser [String]
varOptions = many $ strOption
  ( long "var"
 <> metavar "NAME=VALUE"
 <> help "Bind {{NAME}} for the script (repeatable). Environment variables \
         \named HH200_VAR_NAME are bound too; --var wins over them."
  )

curlFlag :: Parser Bool
curlFlag = switch
    (long "curl" <> help "SOURCE is a curl snippet (- for stdin): NAME=... assignments, \
                         \NAME=$(base64 -w 0 PATH), and one curl command, run without a shell")

emitHhsFlag :: Parser Bool
emitHhsFlag = switch
    (long "emit-hhs" <> help "With --curl: print the equivalent .hhs script instead of running it")

insecureFlag :: Parser Bool
insecureFlag = switch
    (long "insecure" <> short 'k' <> help "Don't verify TLS certificates (self-signed dev servers); \
                                          \prefer --cacert, which still checks them")

caCertOptions :: Parser [FilePath]
caCertOptions = many $ strOption
  ( long "cacert"
 <> metavar "PATH"
 <> help "Also trust the CA certificate(s) in PATH, a PEM file or a directory \
         \of them, on top of the system store (repeatable)"
  )

outputOption :: Parser (Maybe FilePath)
outputOption = optional $ strOption
  ( long "output"
 <> short 'o'
 <> metavar "PATH"
 <> help "Run the script once and write the last response body to PATH \
         \(- for stdout), only if every request passed its checks. \
         \Records no run. E.g. hh200 -o - -C 'GET URL' | sh"
  )

mcpStdioFlag :: Parser Bool
mcpStdioFlag = switch
    (long "mcp-stdio" <> help "Run hh200 MCP control server over stdio")

--         <*> optional ((\n a -> a { nvu = n, duration = 0 }) <$>
--                       option auto ( long "shotgun"
--                                  <> help "Alias for --nvu=N --duration=0"
--                                  <> metavar "N" ))

touch :: FilePath -> IO ()
touch = undefined

-- go and goMode indirection: debug programming directly in Script structs.
go :: Args -> IO ()

-- Print executable version.
-- hh200 --version
go Args { version = True } = do
    putStrLn versionString
    System.IO.hFlush stdout

-- Run language server.
-- hh200 --lsp=3000
go Args { lsp = Just port } = runTcp port

-- Run language server over stdio.
-- hh200 --lsp-stdio
go Args { lspStdio = True } = runStdio

-- Run MCP control server over stdio.
-- hh200 --mcp-stdio
go Args { mcpStdio = True } = runMcpStdio

-- Run language server over stdio (the editor-facing default).
-- hh200 lsp
go Args { mode = Lsp { lspTcp = Nothing } } = runStdio

-- Run language server over TCP (debug/diagnostic affordance).
-- hh200 lsp --tcp 3000
go Args { mode = Lsp { lspTcp = Just port } } = runTcp port

-- Browse/dashboard mode.
-- hh200 browse
go Args { mode = Browse { browsePort } } = startServer (show browsePort)

-- 
-- hh200 generate
go Args { mode = Generate { generateOut } } = do
    conn <- initDb
    res <- AppDb.joinLatestReport conn

    out <- maybe getCurrentDirectory
                 pure
                 generateOut

    case res of
        Left _ -> do
            touch out
            exitWith (ExitFailure 1)
        Right Nothing ->
            -- info: paths ok, no data to generate report for
            touch out
        Right (Just (lr :: HtmlReportData)) -> do
            BL.writeFile out (Json.encode lr)

-- Analyze (static-check / config-resolution) mode.
-- hh200 analyze flow.hhs [--json] [--out PATH]
go Args { mode = Analyze { analyzeOpts } } = runAnalyze analyzeOpts

-- curl snippet, run without a shell, or printed as .hhs.
-- hh200 --curl send.sh [--emit-hhs]
go args@Args { curlSnippet = True, source = Just src } = do
    text <- if src == "-" then getContents else do
        exists <- doesFileExist src
        if exists then readFile src else do
            hPutStrLn stderr $ "error: file not found: " ++ src
            exitWith (ExitFailure 1)
    case Curl.curlToScript text of
        Left d -> do
            let (l, c) = spanStart (diagSpan d)
            hPutStrLn stderr (src ++ ":" ++ show l ++ ":" ++ show c ++ ": error: " ++ diagMessage d)
            exitWith (ExitFailure 1)
        Right (script, warnings) -> do
            mapM_ (\w -> hPutStrLn stderr ("warning: " ++ w)) warnings
            if emitHhs args
                then case mapM Curl.emitHhs (callItems script) of
                    Right outs -> putStr (concat outs)
                    Left err -> do
                        hPutStrLn stderr ("error: " ++ err)
                        exitWith (ExitFailure 1)
                else goMode script args

go Args { emitHhs = True } = do
    hPutStrLn stderr "error: --emit-hhs needs --curl SOURCE"
    exitWith (ExitFailure 1)

-- Script execution.
-- hh200 flow.hhs
-- go args@Args { duration = 1, call = False, rps = False, source = Just path } = do
go args@Args { duration = 1, call = False, source = Just path } = do
    exists <- doesFileExist path
    if not exists then do
        hPutStrLn stderr $ "error: file not found: " ++ path
        exitWith (ExitFailure 1)
    else do
        analyzed <- Scanner.analyze path
        case analyzed of
            Right script -> goMode script args
            Left err -> do
                hPutStrLn stderr ("error: " ++ err)
                exitWith (ExitFailure 1)

-- Inline program execution.
-- hh200 --call "GET http://localhost:9999/health"
go args@Args { call = True, source = Just snip } = do
    analyzed <- Scanner.analyze (snippet snip)
    case analyzed of
        Right script -> goMode script args
        Left err -> do
            hPutStrLn stderr ("error: " ++ err)
            exitWith (ExitFailure 1)

-- Shotgun.
-- hh200 flow.hhs --nvu=4 --duration=0
        -- Just script  -> testShotgun n script
-- Load test mode.
-- hh200 flow.hhs --duration=30
go args@Args { duration = _n, call = False, source = Just path } = do
    mScript <- Scanner.analyze path
    case mScript of
        Left err -> do
            hPutStrLn stderr ("error: " ++ err)
            exitWith (ExitFailure 1)
        -- Right script  -> trace "this goMode!!!!" $ goMode script args
        Right script  -> goMode script args

-- Verifiable with `echo $?` which prints last exit code in shell.
go _ = exitWith (ExitFailure 1)

-- | Resolve config / static-check a script without executing its side effects.
-- Body is intentionally stubbed; the signature is the contract. Future work:
-- reuse `Scanner.analyze` + `Validate`, then render per 'OutputFormat'.
runAnalyze :: AnalyzeOptions -> IO ()
runAnalyze (AnalyzeOptions mSrc _fmt _out) =
    case mSrc of
        Nothing -> do
            hPutStrLn stderr "error: hh200 analyze requires a SOURCE path"
            exitWith (ExitFailure 1)
        Just path -> undefined path

goMode :: Script -> Args -> IO ()

goMode script args = do
    inputs <- runInputs
    case output args of
        Nothing -> testSimple inputs
        Just path -> writeBody inputs path

    where
    -- Script of single call item, repeatedly fired for duration unless
    -- interrupted.
    -- External variables and the file policy. Files named by a script file
    -- resolve against its directory; a --call snippet's against the working
    -- directory. The CLI user is trusted, so reads aren't confined to a root.
    runInputs :: IO RunInputs
    runInputs = do
        environment <- getEnvironment
        cliVars <- case mapM parseVarArg (vars args) of
            Right vs -> pure vs
            Left err -> do
                hPutStrLn stderr ("error: " ++ err)
                exitWith (ExitFailure 1)
        let baseDir = if call args then "." else maybe "." takeDirectory (source args)
            tls = Http.TlsOptions { Http.tlsCaCerts = caCerts args, Http.tlsInsecure = insecure args }
        -- A bad --cacert is reported here: inside a run it would only fail
        -- the worker.
        forM_ (caCerts args) $ \p -> Http.loadCaStore p >>= either
            (\err -> hPutStrLn stderr ("error: " ++ err) >> exitWith (ExitFailure 1))
            (const (pure ()))
        mapM_ (hPutStrLn stderr) (Http.tlsWarnings tls)
        pure RunInputs
            { riVars = externalVars environment cliVars
            , riFiles = FilePolicy { fpBaseDir = baseDir, fpRoot = Nothing }
            , riTls = tls
            }

    -- -o PATH: one request sequence, nothing recorded, and the body written
    -- only once it has been read whole and passed every check.
    writeBody :: RunInputs -> FilePath -> IO ()
    writeBody inputs path = do
        when (nvu args /= 1 || duration args /= 0) $ do
            hPutStrLn stderr "error: --output runs the script once: it can't be combined with --nvu or --duration"
            exitWith (ExitFailure 2)
        fetched <- fetchBody inputs script
        case fetched of
            Nothing -> exitWith (ExitFailure 1)
            Just body
                | path == "-" -> do
                    hSetBinaryMode stdout True
                    BL.hPut stdout body
                    System.IO.hFlush stdout
                | otherwise -> BL.writeFile path body

    testSimple :: RunInputs -> IO ()
    testSimple inputs = do
        failed <- runForeground
            -- Ctrl+C stops the run; a second Ctrl+C kills the process.
            (\stop -> void $ installHandler sigINT (CatchOnce stop) Nothing)
            ForegroundRun
                { frName = cliRunName args
                , frScriptPath = if call args then "" else pack (fromMaybe "" (source args))
                , frInputs = inputs
                , frScript = script
                , frNvu = nvu args
                , frDuration = duration args
                }
        when failed $
            exitWith (ExitFailure 1)

-- | A CLI run is named after its script file; a @--call@ snippet or stdin
-- gets the default name.
cliRunName :: Args -> Text
cliRunName args = case source args of
    Just path | not (call args), path /= "-", not (null path) -> pack (takeFileName path)
    _ -> defaultRunName


-- -- persistMetrics :: Db.Connection -> TQueue LiveEvent -> Flag -> IO ()
-- -- persistMetrics conn e shutdownFlag = loop
-- persistMetrics :: Connection -> IO ()
-- persistMetrics conn = loop
-- -- flushTQueue :: TQueue a -> STM [a]
--     where
--     loop = do
--         case True of
--             True -> pure ()

-- Globally interruptible worker(s) running Script.
-- Worker(s) are dropped after the last CallItem.

mkArgs :: Args
mkArgs = Args { mode = HttpLoad
              , source = Nothing
              , version = False
              , call = False
              -- , rps = False
              , nvu = 1
              , duration = 0
              , lsp = Nothing
              , lspStdio = False
              , mcpStdio = False
              , vars = []
              , curlSnippet = False
              , emitHhs = False
              , insecure = False
              , caCerts = []
              , output = Nothing
              -- , browse = Nothing
              }
