-- | What the language server answers: definitions, references and formatting.
module LspSpec (spec) where

import Test.Tasty
import Test.Tasty.HUnit
import qualified Data.Text as Text

import Hh200.Scanner as Hh
import Hh200.Types (Script, SrcSpan(..), snippet)

-- | Lex and parse an inline script into its indexed 'Script'.
parseScript :: String -> IO Script
parseScript input = do
    res <- Hh.analyze (snippet (Text.pack input))
    case res of
        Right s -> pure s
        Left err -> assertFailure ("parse failed: " ++ Text.unpack err)

-- | 'Hh.formatRange' over String, so the case below reads as plain strings.
formatRangeS :: String -> ((Int, Int), (Int, Int)) -> [((Int, Int), (Int, Int), String)]
formatRangeS input range = [ (a, b, Text.unpack t) | (a, b, t) <- Hh.formatRange (Text.pack input) range ]

spec :: TestTree
spec = testGroup "LSP features"
  [ testLSP_definition
  , testLSP_references
  , testLSP_formatting
  ]

testLSP_definition :: TestTree
testLSP_definition = testGroup "LSP definition"
    [ testCase "Go to definition of capture" $ do
        script <- parseScript "GET http://example.com/api\n\nHTTP 200\n[Captures]\nmyVar: $.id\n\nGET http://example.com/{{myVar}}\n"
        -- cursor over the {{myVar}} usage on line 7 (1-based col 26)
        case Hh.definitionAt script (7, 26) of
            Just (SrcSpan (defLine, _) _) -> assertEqual "Definition line" 5 defLine
            Nothing -> assertFailure "Should have found definition"
    ]

testLSP_references :: TestTree
testLSP_references = testGroup "LSP references"
    [ testCase "Find references of capture" $ do
        script <- parseScript "GET http://example.com/api\n\nHTTP 200\n[Captures]\nmyVar: $.id\n\nGET http://example.com/{{myVar}}\n"
        -- cursor over the myVar definition on line 5
        let refs = Hh.referencesAt script (5, 1)
        assertEqual "References count" 2 (length refs)
        let lines = [ l | SrcSpan (l, _) _ <- refs ]
        assertBool "Contains definition line" (5 `elem` lines)
        assertBool "Contains usage line" (7 `elem` lines)
    ]

testLSP_formatting :: TestTree
testLSP_formatting = testGroup "LSP formatting"
    [ testCase "Format JSON body" $ do
        let input = "POST http://api.com\n{\"a\":1, \"b\":2}"
        let range = ((2, 1), (2, 16))
        let edits = formatRangeS input range
        
        assertEqual "Edits count" 1 (length edits)
        let (_, _, newText) = head edits
        -- Check exact formatting output: Aeson pretty print
        -- Normally formats to precisely something like: {\n    "a": 1,\n    "b": 2\n}
        assertEqual "Contains newlines" "{\n  \"a\":1,\n  \"b\":2\n}" newText
    ]
