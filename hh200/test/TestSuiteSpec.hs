-- | The rules for test files that a machine can check. AGENTS.md ("Tests") has
-- all of them, and the reasons.
module TestSuiteSpec (spec) where

import           Control.Monad (filterM)
import           Data.List (isInfixOf, isPrefixOf, isSuffixOf, sort)
import qualified Data.ByteString as BS
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import           System.Directory (doesDirectoryExist, listDirectory)
import           System.FilePath (takeBaseName, takeDirectory, takeFileName, (</>))
import           Test.Tasty
import           Test.Tasty.HUnit

spec :: TestTree
spec = testGroup "The test suite"
    [ rule "a file starts by saying what it covers, in a comment above its module line" $ \_ src ->
        [ "no comment starting with \"-- |\" above the module line" | not (any ("-- |" `isPrefixOf`) (takeWhile (not . isModule) src)) ]
    , rule ("a file has at most " ++ show maxLines ++ " lines") $ \_ src ->
        [ show (length src) ++ " lines; split it by what it covers, or move a table to test/fixtures" | length src > maxLines ]
    , rule "a spec doesn't import another spec" $ \path src ->
        [ l ++ "; move what both need to test/Support" | takeFileName path /= "Spec.hs", l <- src, imported l ]
    , rule "only test/Support touches temporary files and environment variables" $ \path src ->
        [ name ++ "; use Support.Env"
        | takeFileName (takeDirectory path) /= "Support", takeFileName path /= "TestSuiteSpec.hs"
        , name <- borrowing, any (name `isInfixOf`) (filter (not . isComment) src) ]
    , testCase "Spec.hs runs every spec" $ do
        files <- testFiles
        main <- linesOf "test/Spec.hs"
        let runs path = any ((takeBaseName path ++ ".spec") `isInfixOf`) main
        report [ path ++ ": not in Spec.hs" | path <- files, "Spec.hs" `isSuffixOf` path, takeFileName path /= "Spec.hs", not (runs path) ]
    ]
  where
    maxLines = 500 :: Int
    borrowing = ["getTemporaryDirectory", "openTempFile", "setEnv", "unsetEnv"]
    isModule = ("module " `isPrefixOf`)
    isComment = ("--" `isPrefixOf`) . dropWhile (== ' ')
    imported l = case filter (/= "qualified") (words l) of
        "import" : name : _ -> "Spec" `isSuffixOf` name
        _ -> False

-- | Every file breaking a rule is listed, not only the first.
rule :: String -> (FilePath -> [String] -> [String]) -> TestTree
rule name problems = testCase name $ do
    files <- testFiles
    assertBool "no test files found" (not (null files))
    found <- mapM (\path -> map ((path ++ ": ") ++) . problems path <$> linesOf path) files
    report (concat found)

report :: [String] -> Assertion
report problems = assertBool (unlines ("see \"Tests\" in AGENTS.md:" : problems)) (null problems)

linesOf :: FilePath -> IO [String]
linesOf path = lines . Text.unpack . TE.decodeUtf8 <$> BS.readFile path

testFiles :: IO [FilePath]
testFiles = under "test"
  where
    under dir = do
        entries <- map (dir </>) . sort <$> listDirectory dir
        dirs <- filterM doesDirectoryExist entries
        (filter (".hs" `isSuffixOf`) entries ++) . concat <$> mapM under dirs
