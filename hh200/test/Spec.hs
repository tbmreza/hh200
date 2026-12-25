-- | Every spec, in one run.
module Main (main) where

import           Test.Tasty
import           Test.Tasty.Runners (NumThreads (..))

import qualified CliSpec
import qualified LoadVerdictSpec
import qualified LspSpec
import qualified ScannerSpec
import qualified ReportSpec
import qualified TestSuiteSpec
import qualified TlsSpec
import qualified DashboardSpec
import qualified DatabaseSpec
import qualified DiagnoseSpec
import qualified DocumentSpec
import qualified ForegroundRunSpec
import qualified EventStreamSpec
import qualified FetchBodySpec
import qualified TokenBucketWorkerPoolSpec
import qualified McpProtocolSpec
import qualified McpResourceSpec
import qualified InterplaySpec
import qualified ValidateSpec
import qualified CurlSpec
import qualified CurlUnitSpec
import qualified CurlFrontendSpec
import qualified VariablesSpec
import qualified VerdictSpec
import qualified CorpusSpec
import qualified QuestionsSpec
import qualified ReleaseScriptSpec
import qualified VersionSpec
import qualified WireSpec

-- Run tests on a single thread: the Dashboard mutates process-global
-- environment variables (HH200_SQLITE, HH200_CONTROL_SOCKET), so they must
-- not run concurrently with one another.
main :: IO ()
main = defaultMain $ localOption (NumThreads 1) $ testGroup "Hh200 Tests"
  [ CliSpec.spec
  , LoadVerdictSpec.spec
  , LspSpec.spec
  , ScannerSpec.spec
  , VerdictSpec.spec
  , VariablesSpec.spec
  , TlsSpec.spec
  , ReportSpec.spec
  , DashboardSpec.spec
  , DatabaseSpec.spec
  , DiagnoseSpec.spec
  , DocumentSpec.spec
  , QuestionsSpec.spec
  , ForegroundRunSpec.spec
  , EventStreamSpec.spec
  , WireSpec.spec
  , FetchBodySpec.spec
  , TokenBucketWorkerPoolSpec.spec
  , McpResourceSpec.spec
  , McpProtocolSpec.spec
  , InterplaySpec.spec
  , ValidateSpec.spec
  , CurlSpec.spec
  , CurlUnitSpec.spec
  , CurlFrontendSpec.spec
  , CorpusSpec.spec
  , ReleaseScriptSpec.spec
  , VersionSpec.spec
  , TestSuiteSpec.spec
  ]
