{-# LANGUAGE OverloadedStrings #-}

-- | Where the @{{ }}@ templates in a script's text are, and which braces are
-- escaped.
--
-- @\\{{@ is a literal @{{@. In plain text, backslashes right before a @{{@ are
-- halved, so @\\\\{{X}}@ is one backslash and X's value. In a JSON body they
-- are JSON's own: @"\\\\{{X}}"@ already is an escaped backslash and a template,
-- and @\\{@ is never valid JSON, so the escape can't change what a valid body
-- meant.
module Hh200.Template
    ( Piece (..)
    , Syntax (..)
    , pieces
    , backslashes
    , templates
    , valueParts
    , toSource
    ) where

import           Data.Text (Text)
import qualified Data.Text as Text

import qualified BEL

data Piece
    = Raw Text          -- ^ text without templates
    | Braces Int        -- ^ a literal @{{@, after this many backslashes
    | Template Int Text -- ^ an expression, after this many backslashes
    deriving (Eq, Show)

-- | How backslashes read.
data Syntax = Plain | Json
    deriving (Eq, Show)

-- | An unterminated @{{@ is left as it is.
pieces :: Text -> [Piece]
pieces t = case Text.breakOn "{{" t of
    (_, rest) | Text.null rest -> raw t
    (before, rest)
        | odd n -> raw base ++ Braces n : pieces inner
        | otherwise -> case Text.breakOn "}}" inner of
            (_, close) | Text.null close -> raw t
            (expr, close) -> raw base ++ Template n expr : pieces (Text.drop 2 close)
      where
        base = Text.dropWhileEnd (== '\\') before
        n = Text.length before - Text.length base
        inner = Text.drop 2 rest
  where raw s = [ Raw s | not (Text.null s) ]

-- | The backslashes to send for a piece written with this many.
backslashes :: Syntax -> Int -> Text
backslashes syntax n = Text.replicate sent "\\"
  where sent = case syntax of
            Plain -> n `div` 2
            Json -> n - n `mod` 2

-- | The expressions in a text.
templates :: Text -> [Text]
templates t = [ e | Template _ e <- pieces t ]

-- | A header, query or other @Name: value@ value.
valueParts :: Text -> [BEL.Part]
valueParts t
    | "\\{{" `Text.isInfixOf` t = joined (concatMap part (pieces t))
    | otherwise = BEL.partitions t
  where
    part p = case p of
        Raw s -> [BEL.R s]
        Braces n -> [BEL.R (backslashes Plain n <> "{{")]
        Template n e -> [ BEL.R (backslashes Plain n) | n > 0 ] ++ [BEL.L e]

-- | The text that reads back as these parts. 'Nothing' if there is none: a
-- @{@ right before a template, or in JSON, a stray backslash before braces.
toSource :: Syntax -> [BEL.Part] -> Maybe Text
toSource syntax = go . joined
  where
    go parts = case parts of
        [] -> Just ""
        BEL.L e : rest -> (("{{" <> e <> "}}") <>) <$> go rest
        [BEL.R t] -> literal t
        BEL.R t : rest
            | "{" `Text.isSuffixOf` t -> Nothing
            | otherwise -> (\a b c -> a <> b <> c) <$> literal t <*> doubled t <*> go rest

    -- Escape every {{ in a text.
    literal t = case Text.breakOn "{{" t of
        (_, rest) | Text.null rest -> Just t
        (before, rest) -> (\more again -> before <> more <> "\\{{" <> again)
            <$> doubled before <*> literal (Text.drop 2 rest)

    -- The backslashes to add after a text that comes right before braces.
    doubled t = case (syntax, Text.length (Text.takeWhileEnd (== '\\') t)) of
        (Plain, n) -> Just (Text.replicate n "\\")
        (Json, n) | even n -> Just ""
                  | otherwise -> Nothing

joined :: [BEL.Part] -> [BEL.Part]
joined (BEL.R a : BEL.R b : rest) = joined (BEL.R (a <> b) : rest)
joined (p : rest) = p : joined rest
joined [] = []
