{-# LANGUAGE OverloadedStrings #-}
-- | Checks on @[Asserts]@ lines that BEL leaves out.
--
-- BEL is forgiving: it reads a line it can't tokenize as a string, and drops
-- whatever follows the first complete expression. An assert only fails on
-- @false@, so @>jsonpath "$.id" > 100@ or a misspelled @jsnpath@ used to pass.
-- 'checkAssert' refuses such a line when the script is parsed, and
-- 'assertHolds' accepts only @true@ from the ones that remain.
module Hh200.Asserts
  ( checkAssert
  , assertHolds
  ) where

import qualified Data.Aeson as Aeson (Value (..))
import           Data.Char (isAlphaNum, isDigit, isSpace)
import           Data.Text (Text)
import qualified Data.Text as Text

data Tok =
    Op Text        -- ^ a binary operator
  | Word Text      -- ^ a keyword or a variable name
  | Num
  | Quoted
  | ParenOpn
  | ParenCls
    deriving (Eq)

-- | Check that a whole line (without its @>@) is one BEL expression. Returns
-- the variable names it uses, or what is wrong with it.
checkAssert :: Text -> Either Text [Text]
checkAssert line = do
    toks <- tokenize line
    (names, rest) <- expression toks
    case rest of
        [] -> Right names
        (t : _) -> Left ("unexpected " <> showTok t <> " after a complete expression; " <> supported)

-- | Whether an assert's value passes: only @true@ does. A line ending in
-- @copy@ is there for its side effect, so any value but @false@ passes.
assertHolds :: Text -> Aeson.Value -> Bool
assertHolds line value = case value of
    Aeson.Bool b -> b
    _ -> either (const False) endsInCopy (tokenize line)
  where
    endsInCopy toks = case reverse toks of
        (Word "copy" : _) -> True
        _ -> False

supported :: Text
supported = "asserts support == != <= >= + - * /, jsonpath \"$.x\", and header \"X\" exists / not exists"

expression :: [Tok] -> Either Text ([Text], [Tok])
expression toks = operand toks >>= uncurry more
  where
    more names rest = case rest of
        (Op _ : rest') -> do
            (names', rest'') <- operand rest'
            more (names ++ names') rest''
        (Word "copy" : rest') -> more names rest'
        _ -> Right (names, rest)

operand :: [Tok] -> Either Text ([Text], [Tok])
operand toks = case toks of
    [] -> Left ("the expression is incomplete; " <> supported)
    (Op "-" : rest) -> operand rest
    (Num : rest) -> Right ([], rest)
    (Quoted : rest) -> Right ([], rest)
    (ParenOpn : rest) -> do
        (names, rest') <- expression rest
        case rest' of
            (ParenCls : rest'') -> Right (names, rest'')
            _ -> Left "missing ')'"
    (Word "debug" : rest) -> expression rest
    (Word "jsonpath" : Quoted : rest) -> Right ([], rest)
    (Word "jsonpath" : _) -> Left "jsonpath needs a path in double quotes, like jsonpath \"$.id\""
    -- BEL reads a header check only at the very end of a line.
    [Word "header", Quoted, Word "exists"] -> Right ([], [])
    [Word "header", Quoted, Word "not", Word "exists"] -> Right ([], [])
    (Word "header" : _) -> Left "a header assert is header \"X\" exists or header \"X\" not exists; to check a header's value, write `X: value` after the HTTP line"
    (Word w : rest)
        | w `elem` ["true", "false", "null"] -> Right ([], rest)
        | w `notElem` ["copy", "not", "exists"] -> Right ([w], rest)
    (t : _) -> Left ("unexpected " <> showTok t <> "; " <> supported)

showTok :: Tok -> Text
showTok t = case t of
    Op o     -> "'" <> o <> "'"
    Word w   -> "'" <> w <> "'"
    Num      -> "number"
    Quoted   -> "quoted string"
    ParenOpn -> "'('"
    ParenCls -> "')'"

-- | The same tokens as BEL's own lexer, which isn't exported.
tokenize :: Text -> Either Text [Tok]
tokenize input = case Text.uncons t of
    Nothing -> Right []
    Just (c, rest)
        | Text.take 2 t `elem` ["==", "!=", "<=", ">="] -> (Op (Text.take 2 t) :) <$> tokenize (Text.drop 2 t)
        | c `elem` ("+-*/" :: String) -> (Op (Text.singleton c) :) <$> tokenize rest
        | c == '(' -> (ParenOpn :) <$> tokenize rest
        | c == ')' -> (ParenCls :) <$> tokenize rest
        | c == '"' -> closeQuote rest >>= fmap (Quoted :) . tokenize
        | isDigit c -> (Num :) <$> tokenize (afterNumber t)
        | isWordChar c -> let (w, rest') = Text.span isWordChar t in (Word w :) <$> tokenize rest'
        | "{{" `Text.isPrefixOf` t -> Left "asserts take a variable's bare name, without {{ }}"
        | otherwise -> Left ("unexpected '" <> Text.singleton c <> "'; " <> supported)
  where
    t = Text.dropWhile isSpace input
    isWordChar x = isAlphaNum x || x == '_' || x == '.'

    closeQuote s = case Text.uncons (Text.dropWhile (`notElem` ['"', '\\']) s) of
        Just ('"', rest) -> Right rest
        Just (_, rest)   -> closeQuote (Text.drop 1 rest)
        Nothing          -> Left "a string is missing its closing '\"'"

    -- Digits, then an optional fraction and exponent, each only with digits.
    afterNumber = part "eE" . part "." . Text.dropWhile isDigit
    part :: String -> Text -> Text
    part marks s = case Text.uncons s of
        Just (m, rest)
            | m `elem` marks
            , let digits = if m == '.' then rest else dropSign rest
            , Text.any isDigit (Text.take 1 digits) -> Text.dropWhile isDigit digits
        _ -> s
    dropSign s = if Text.take 1 s `elem` ["+", "-"] then Text.drop 1 s else s
