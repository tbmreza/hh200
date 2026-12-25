{-# LANGUAGE OverloadedStrings #-}

-- | Where values from outside a script come from (@--var@, @HH200_VAR_*@ and
-- files), and that a script with a value missing or out of bounds is refused
-- before anything is sent. "WireSpec" has what the values look like once sent.
module VariablesSpec (spec) where

import qualified BEL
import           Data.Aeson (Value (..))
import qualified Data.ByteString as BS
import           Data.Either (isLeft)
import qualified Data.HashMap.Strict as HM
import           Data.List (sort)
import           System.Directory (createDirectory)
import           System.FilePath ((</>))
import           Test.Tasty
import           Test.Tasty.HUnit

import           Hh200.Curl (curlToScript)
import           Hh200.Execution (unboundNames)
import           Hh200.Inputs (FilePolicy (..), RunInputs (..), defaultRunInputs, externalVars, parseVarArg)
import           Hh200.Types (callItems, newEnv)
import           Support.Env (withTempDir)
import           Support.Script (compiled)
import           Support.Verdict (Outcome (..), expectWith, outcomeOf)

spec :: TestTree
spec = testGroup "Variables"
  [ testGroup "--var and HH200_VAR_*"
      [ testCase "--var splits on the first =" $ do
          assertEqual "plain" (Right ("A", "b")) (parseVarArg "A=b")
          assertEqual "value with =" (Right ("TOKEN", "a=b=c")) (parseVarArg "TOKEN=a=b=c")
          assertEqual "empty value" (Right ("E", "")) (parseVarArg "E=")
      , testCase "--var rejects bad names" $
          mapM_ (\a -> assertBool a (isLeft (parseVarArg a))) ["", "=x", "noequals", "1A=x", "A-B=x", "A B=x"]
      , testCase "HH200_VAR_ prefix only, --var wins" $ do
          let env = [ ("HH200_VAR_KEY", "from-env"), ("HH200_VAR_ONLY_ENV", "e"), ("KEY", "not-exposed")
                    , ("HOME", "/root"), ("HH200_VAR_", "nameless") ]
          assertEqual "vars" (HM.fromList [("KEY", String "from-cli"), ("ONLY_ENV", String "e")])
              (externalVars env [("KEY", "from-cli")])
      ]
  , testGroup "files"
      [ given Ok "relative paths resolve against the policy's base directory, not the cwd" (`FilePolicy` Nothing)
          "GET http://127.0.0.1:PORT/json\n[Vars]\nNOTE: file,../note.txt\n"
      , given Ok "a file under the script root is allowed" (\sub -> FilePolicy sub (Just sub))
          "GET http://127.0.0.1:PORT/json\n[Vars]\nNOTE: file,inside.txt\n"
        -- The refusals below point at port 1: had a request gone out, the
        -- outcome would be HttpErr, so InputErr shows nothing was sent.
      , given InputErr "a path escaping the script root is refused" (\sub -> FilePolicy sub (Just sub))
          "GET http://127.0.0.1:1/\n[Vars]\nNOTE: base64-file,../note.txt\n"
      , given InputErr "an absolute path outside the script root is refused" (\sub -> FilePolicy sub (Just sub))
          "GET http://127.0.0.1:1/\n[Vars]\nP: file,/etc/passwd\n"
      , given InputErr "a missing file is refused" (`FilePolicy` Nothing)
          "GET http://127.0.0.1:1/\n[Vars]\nP: base64-file,nope.png\n"
      , given InputErr "file, refuses non-UTF-8 bytes" (`FilePolicy` Nothing)
          "GET http://127.0.0.1:1/\n[Vars]\nP: file,../binary.dat\n"
      ]
  , testGroup "an unbound {{NAME}} is refused"
      [ unbound "in the URL" "GET http://127.0.0.1:1/{{MISSING}}\n"
      , unbound "at the start of a URL" "GET {{MISSING}}/json\n"
      , unbound "in a header" "GET http://127.0.0.1:1/\nAuthorization: Bearer {{MISSING}}\n"
      , unbound "in [Query]" "GET http://127.0.0.1:1/\n[Query]\nq: {{MISSING}}\n"
      , unbound "in the body" "POST http://127.0.0.1:1/\n{\"a\": \"{{MISSING}}\"}\n"
      , unbound "in a [Vars] entry" "POST http://127.0.0.1:1/\n[Vars]\nA: x{{MISSING}}\n{\"a\": \"{{A}}\"}\n"
      , testCase "in a curl snippet" $ do
          let snip = "curl -H \"Authorization: Bearer $MISSING\" -d x http://127.0.0.1:1/\n"
          (script, _) <- either (assertFailure . show) pure (curlToScript snip)
          (got, _) <- outcomeOf defaultRunInputs script
          got @?= InputErr
      , testCase "all of them are found, and expressions aren't names" $ do
          script <- compiled "POST http://h/{{PATH}}\nAuthorization: Bearer {{TOKEN}}\nX-N: {{ 1 + 2 }}\n[Query]\nq: {{Q}}\n\
              \{\"a\": \"{{BODY}}\", \"b\": {{true}}, \"c\": \"{{jsonpath \\\"$.x\\\"}}\", \"d\": \"{{BOUND}}\"}\n"
          let env = newEnv { BEL.bindings = HM.fromList [("BOUND", String "x")] }
          map (sort . unboundNames env) (callItems script) @?= [["BODY", "PATH", "Q", "TOKEN"]]
      ]
  ]
  where
    unbound name = expectWith InputErr name ($ defaultRunInputs)

-- | The verdict on a script run with this policy for a folder that holds
-- inside.txt; the folder above it holds note.txt and binary.dat.
given :: Outcome -> String -> (FilePath -> FilePolicy) -> String -> TestTree
given want name policy = expectWith want name $ \run -> withTempDir $ \dir -> do
    let sub = dir </> "sub"
    createDirectory sub
    writeFile (sub </> "inside.txt") "inside"
    writeFile (dir </> "note.txt") "note"
    BS.writeFile (dir </> "binary.dat") (BS.pack [0x89, 0x50, 0x00, 0xFF])
    run defaultRunInputs { riFiles = policy sub }
