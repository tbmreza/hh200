-- goal: subcommand generate writes latest-report.json
-- asserts xdg installed sqlite
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE InstanceSigs #-}

module Hh200.Cli
  ( cli
  , mkArgs
  , go, Args(..)
  , MainThread(..), AnalyzeOptions(..), OutputFormat(..)
  ) where


import           Options.Applicative
import           Control.Monad (forM_, void, when)
import           System.Posix.Signals (installHandler, sigINT, Handler(CatchOnce))
import           System.Exit (exitWith, ExitCode(ExitFailure))
import           GHC.IO.Encoding (mkTextEncoding, setFileSystemEncoding, setLocaleEncoding)
import           System.IO (BufferMode (..), hPutStrLn, hSetBinaryMode, hSetBuffering, hSetEncoding, stderr, stdin, stdout, utf8)
import qualified System.IO (hFlush)
import           System.Directory (canonicalizePath, getCurrentDirectory, doesFileExist)
import           System.Environment (getEnvironment)
import           System.FilePath (takeDirectory, takeFileName, (</>))
import           Hh200.Agreement (readingReport)
import           Hh200.Inputs (RunInputs (..), FilePolicy (..), externalVars, parseVarArg)
import qualified Data.Aeson as Json (encode)
import           Data.Maybe (isJust)
import           Data.Text (Text, pack)
import qualified Data.Text as Text
import qualified Data.Text.IO as TIO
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
import           Hh200.Runner (ForegroundRun (..), defaultRunName, runForeground, runLoad, runOnce)
import           Hh200.Verdict (Outcome (..), Verdict (..))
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
  , record ::      Bool      -- ^ --record: record a run that isn't recorded by default
  , verbose ::     Bool      -- ^ --verbose: show each request's and response's headers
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
    -- Scripts, arguments and variables are UTF-8 whatever the locale. Under
    -- LANG=C (containers, CI) a non-ASCII argument would be sent corrupted.
    -- ROUNDTRIP keeps file names that aren't UTF-8 usable.
    setLocaleEncoding utf8
    mkTextEncoding "UTF-8//ROUNDTRIP" >>= setFileSystemEncoding
    mapM_ (`hSetEncoding` utf8) [stdin, stdout, stderr]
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
     <> command "analyze"  (info (helper <*> subAnalyze)  (progDesc "Resolve config / static-check without running side effects (not implemented yet)"))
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
                    <*> recordFlag
                    <*> verboseFlag
    where
    build :: Maybe String -> Bool -> Bool -> Int -> Int -> Maybe Int -> Bool -> Bool -> [String] -> Bool -> Bool -> Bool -> [FilePath] -> Maybe FilePath -> Bool -> Bool -> Args
    build src ver cl n dur lspP lspS mcpS vs cu em ins cas out rec' verb = mkArgs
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
      , record      = rec'
      , verbose     = verb
      }

sourceArgument :: Parser (Maybe String)
sourceArgument = optional $ argument str
    (metavar "SOURCE" <> help "Path of a script, or - for stdin; with --call, the script itself")
 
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
    (long "call" <> short 'C' <> help "SOURCE is the script itself (- for stdin). \
                                         \Prints the last response body if every check passed; records no run")
 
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
    (long "insecure" <> help "Don't verify TLS certificates (self-signed dev servers); \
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
         \Records no run"
  )

verboseFlag :: Parser Bool
verboseFlag = switch
    (long "verbose" <> help "Show each request and response, status and headers, on stderr \
                            \(credentials the script sends are redacted)")

recordFlag :: Parser Bool
recordFlag = switch
    (long "record" <> help "Record this run in the database, headers and bodies included, when it \
                           \otherwise wouldn't be (--call, --output)")

mcpStdioFlag :: Parser Bool
mcpStdioFlag = switch
    (long "mcp-stdio" <> help "Run hh200 MCP control server over stdio")

-- | Create @path@ if it doesn't exist, leaving an existing file's contents alone.
touch :: FilePath -> IO ()
touch path = appendFile path ""

-- | Report a fatal CLI error on stderr as @error: MSG@ and exit with status 1.
dieWith :: Text -> IO a
dieWith msg = do
    TIO.hPutStrLn stderr ("error: " <> msg)
    exitWith (ExitFailure 1)

-- | Report a script that doesn't compile and exit with status 2, which says
-- nothing was sent; a failed request or check exits with 1.
dieUncompiled :: Text -> Text -> [Diagnostic] -> IO a
dieUncompiled name src diags = do
    mapM_ (TIO.hPutStrLn stderr . Scanner.renderDiagnostic name src) diags
    exitWith (ExitFailure 2)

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
go Args { mode = Browse { browsePort } } = startServer browsePort

-- 
-- hh200 generate
go Args { mode = Generate { generateOut } } = do
    conn <- initDb
    res <- AppDb.joinLatestReport conn

    out <- maybe ((</> "latest-report.json") <$> getCurrentDirectory)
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
    text <- fmap pack $ if src == "-" then getContents else do
        exists <- doesFileExist src
        if exists then readFile src else do
            dieWith ("file not found: " <> pack src)
    case Curl.curlToScript text of
        Left d -> dieUncompiled (if src == "-" then "<stdin>" else pack src) text [d]
        Right (script, warnings) -> do
            mapM_ (\w -> TIO.hPutStrLn stderr ("warning: " <> w)) warnings
            if emitHhs args
                then case mapM Curl.emitHhs (callItems script) of
                    Right outs -> TIO.putStr (Text.concat outs)
                    Left err -> do
                        dieWith err
                else goMode text script args

go Args { emitHhs = True } = do
    dieWith "--emit-hhs needs --curl SOURCE"

-- Inline program execution, from the argument or stdin.
-- hh200 --call "GET http://localhost:9999/health"
-- hh200 --call - <<'EOF'
go args@Args { call = True, source = Just "-" } = do
    src <- TIO.getContents
    runSource "<stdin>" src args
go args@Args { call = True, source = Just snip } = runSource "<call>" (pack snip) args

-- Script execution, once or as a load test.
-- hh200 flow.hhs
-- hh200 flow.hhs --duration=30
go args@Args { source = Just path } = do
    exists <- doesFileExist path
    if exists
        then readFile path >>= \src -> runSource (pack path) (pack src) args
        else dieWith ("file not found: " <> pack path)

-- Verifiable with `echo $?` which prints last exit code in shell.
go _ = exitWith (ExitFailure 1)

-- | Compile a script and run it; the name goes in front of its errors.
runSource :: Text -> Text -> Args -> IO ()
runSource name src args =
    Scanner.parseNamed name src >>= either (dieUncompiled name src) (\script -> goMode src script args)

-- | Resolve config / static-check a script without executing its side effects.
-- Not implemented yet: it exits with an error. Future work:
-- reuse `Scanner.analyze` + `Validate`, then render per 'OutputFormat'.
runAnalyze :: AnalyzeOptions -> IO ()
runAnalyze (AnalyzeOptions mSrc _fmt _out) =
    case mSrc of
        Nothing -> do
            dieWith "hh200 analyze requires a SOURCE path"
        Just _ -> dieWith "hh200 analyze is not implemented yet"

-- | Run a script; its source is kept with the recorded run.
goMode :: Text -> Script -> Args -> IO ()
goMode src script args = do
    when (isJust (scriptLoad script) && (nvu args /= 1 || duration args /= 0 || isJust (output args))) $ do
        hPutStrLn stderr "error: [Load] says how the script runs: it can't be combined with --nvu, --duration or --output"
        exitWith (ExitFailure 2)
    inputs <- runInputs
    case output args of
        _ | Just load <- scriptLoad script -> testLoad inputs load
        Just path -> writeBody inputs path
        Nothing | oneOff -> writeBody inputs "-"
                | otherwise -> testSimple inputs

    where
    -- A script given on the spot is a request whose answer someone wants; a
    -- script file, or any load, is a check.
    oneOff = call args && nvu args == 1 && duration args == 0

    -- Absolute, so that the dashboard can tell which file a run is of.
    absoluteScriptPath = case source args of
        Just path | not (call args), path /= "-" -> pack <$> canonicalizePath path
        _ -> pure ""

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
                dieWith err
        let baseDir = if call args then "." else maybe "." takeDirectory (source args)
            tls = Http.TlsOptions { Http.tlsCaCerts = caCerts args, Http.tlsInsecure = insecure args }
        -- A bad --cacert is reported here: inside a run it would only fail
        -- the worker.
        forM_ (caCerts args) $ \p -> Http.loadCaStore p >>= either
            dieWith
            (const (pure ()))
        mapM_ (TIO.hPutStrLn stderr) (Http.tlsWarnings tls)
        pure RunInputs
            { riVars = externalVars environment cliVars
            , riFiles = FilePolicy { fpBaseDir = baseDir, fpRoot = Nothing }
            , riTls = tls
            , riVerbose = verbose args
            }

    -- One request sequence, recorded only with --record, and the body written
    -- only once it has been read whole and passed every check.
    writeBody :: RunInputs -> FilePath -> IO ()
    writeBody inputs path = do
        when (nvu args /= 1 || duration args /= 0) $ do
            hPutStrLn stderr "error: --output runs the script once: it can't be combined with --nvu or --duration"
            exitWith (ExitFailure 2)
        scriptPath <- absoluteScriptPath
        let recording = if record args then Just (cliRunName args, scriptPath, src) else Nothing
        fetched <- runOnce recording inputs script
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
        failed <- runForeground stopOnCtrlC =<< foregroundRun inputs
        when failed $
            exitWith (ExitFailure 1)

    -- A script with [Load]: the verdict goes to stdout, and to the exit status.
    testLoad :: RunInputs -> Load -> IO ()
    testLoad inputs load = do
        run <- foregroundRun inputs
        verdict <- runLoad stopOnCtrlC run load
        TIO.putStr (vdReport verdict <> readingReport (scriptAsked script) load)
        System.IO.hFlush stdout
        case vdOutcome verdict of
            Passed -> pure ()
            Failed -> exitWith (ExitFailure 1)
            Inconclusive -> exitWith (ExitFailure 3)

    -- Ctrl+C stops the run; a second Ctrl+C kills the process.
    stopOnCtrlC stop = void $ installHandler sigINT (CatchOnce stop) Nothing

    foregroundRun inputs = do
        scriptPath <- absoluteScriptPath
        pure ForegroundRun
            { frName = cliRunName args
            , frScriptPath = scriptPath
            , frSource = src
            , frInputs = inputs
            , frScript = script
            , frNvu = nvu args
            , frDuration = duration args
            }

-- | A CLI run is named after its script file; a @--call@ snippet or stdin
-- gets the default name.
cliRunName :: Args -> Text
cliRunName args = case source args of
    Just path | not (call args), path /= "-", not (null path) -> pack (takeFileName path)
    _ -> defaultRunName


-- Globally interruptible worker(s) running Script.
-- Worker(s) are dropped after the last CallItem.

mkArgs :: Args
mkArgs = Args { mode = HttpLoad
              , source = Nothing
              , version = False
              , call = False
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
              , record = False
              , verbose = False
              }
