{-# LANGUAGE OverloadedStrings #-}

-- | Reads a @.hhs.md@ document: Markdown whose @```hhs@ blocks, put together,
-- are the script, and whose block quotes hold the words of whoever asked.
--
-- In a quote, a link to a line of the script says which line stands for those
-- words: @[at the same time](#within)@.
module Hh200.Document
    ( Document (..)
    , Quote (..)
    , isDocument
    , readDocument
    ) where

import           Data.Char (isDigit)
import           Data.Text (Text)
import qualified Data.Text as Text

import           Hh200.Types (DiagCode (..), Diagnostic (..), Phrase (..), Question (..), SrcPos, SrcSpan (..))

data Document = Document
    { docScript :: Text
      -- ^ The document with every line outside a @hhs@ block left empty, so
      -- that a position in the script is the same position in the document.
    , docQuotes :: [Quote]  -- ^ the ones that link to the script
    }

-- | A block quote, and where its phrases are.
data Quote = Quote
    { quQuestion :: Question
    , quSpans    :: [SrcSpan]  -- ^ one per phrase
    }

isDocument :: FilePath -> Bool
isDocument path = ".hhs.md" `Text.isSuffixOf` Text.toLower (Text.pack path)

data Line
    = Script Text
    | Quoted Int Text
    | Other

readDocument :: Text -> Either Diagnostic Document
readDocument src = do
    ls <- prose False (zip [1 ..] (Text.splitOn "\n" src))
    if null [ () | Script _ <- ls ]
        then Left (problem 1 1 1 "this document has no script"
            "put the script between a ```hhs line and a ``` line")
        else Right Document
            { docScript = Text.intercalate "\n" [ case l of { Script t -> t; _ -> "" } | l <- ls ]
            , docQuotes = [ q | q <- map quote (quotes ls), not (null (quSpans q)) ]
            }

-- | A line that opens a code block: its indentation, fence and language.
data Fence = Fence Int Text Text

-- | Lines outside code blocks. The flag is on right after a @hhs@ block.
prose :: Bool -> [(Int, Text)] -> Either Diagnostic [Line]
prose afterScript ls = case ls of
    [] -> Right []
    (n, l) : rest
        | afterScript, not (Text.null (Text.strip l)) ->
            Left (problem n 1 (Text.length l) "this comes right after a ```hhs block, so it isn't part of the script"
                "leave an empty line after the block; if the script has a ``` body, open and close the block with ````")
        | Just (Fence indent fence lang) <- openFence l -> case lang of
            "hhs" | indent > 0 -> Left (misplaced n l)
                  | otherwise -> (Other :) <$> code n fence True rest
            _ -> (Other :) <$> code n fence False rest
        | "```hhs" `Text.isPrefixOf` unnested l || "~~~hhs" `Text.isPrefixOf` unnested l -> Left (misplaced n l)
        | otherwise -> (maybe Other (uncurry Quoted) (quotedText l) :) <$> prose False rest
  where
    misplaced n l = problem n 1 (Text.length l) "a ```hhs block starts at the left margin"
        "move it out of the quote or list, or it would be left out of the script"
    unnested = Text.dropWhile (\c -> isDigit c || c `elem` (" \t>*+-.)" :: String))

-- | Lines of the code block that opened with this fence, on this line.
code :: Int -> Text -> Bool -> [(Int, Text)] -> Either Diagnostic [Line]
code opened fence isScript ls = case ls of
    [] -> Left (problem opened 1 (Text.length fence) "this code block is never closed"
        ("close it with a " <> fence <> " line"))
    (_, l) : rest
        | closes l -> (Other :) <$> prose isScript rest
        | otherwise -> ((if isScript then Script l else Other) :) <$> code opened fence isScript rest
  where
    closes l =
        let (indent, afterIndent) = Text.span (== ' ') l
            bare = Text.stripEnd afterIndent
        in Text.length indent <= 3 && Text.all (== Text.head fence) bare && Text.length bare >= Text.length fence

openFence :: Text -> Maybe Fence
openFence l
    | Text.length indent <= 3, Just (c, _) <- Text.uncons afterIndent, c `elem` ("`~" :: String)
    , (fence, info) <- Text.span (== c) afterIndent
    , Text.length fence >= 3, c == '~' || not (Text.any (== '`') info) =
        Just (Fence (Text.length indent) fence (Text.toLower (Text.takeWhile (`notElem` (" \t\r" :: String)) (Text.stripStart info))))
    | otherwise = Nothing
  where (indent, afterIndent) = Text.span (== ' ') l

-- ---------------------------------------------------------------------------
-- Quotes
-- ---------------------------------------------------------------------------

-- | What a @>@ line quotes, and the column it starts at.
quotedText :: Text -> Maybe (Int, Text)
quotedText l = do
    let (indent, afterIndent) = Text.span (== ' ') l
    afterMark <- if Text.length indent <= 3 then Text.stripPrefix ">" afterIndent else Nothing
    let text = Text.stripStart afterMark
    Just (Text.length l - Text.length text + 1, Text.stripEnd text)

-- | Each quote's characters and their positions, its lines joined by spaces.
quotes :: [Line] -> [[(Char, SrcPos)]]
quotes = go . zip [1 ..]
  where
    go ls = case break (isQuoted . snd) ls of
        (_, []) -> []
        (_, rest) ->
            let (quoted, after) = span (isQuoted . snd) rest
            in joined [ located n col t | (n, Quoted col t) <- quoted, not (Text.null t) ] : go after
    isQuoted l = case l of { Quoted _ _ -> True; _ -> False }
    located n col t = zip (Text.unpack t) [ (n, c) | c <- [col ..] ]
    joined parts = case parts of
        part : more@(((_, at) : _) : _) -> part ++ (' ', at) : joined more
        _ -> concat parts

-- | Take the links out of a quote, leaving their text.
quote :: [(Char, SrcPos)] -> Quote
quote chars = Quote { quQuestion = Question (Text.pack asked) [ p | (p, _) <- found ], quSpans = map snd found }
  where
    (asked, found) = go chars
    go cs = case cs of
        [] -> ("", [])
        ('[', _) : rest | Just (text, target, after) <- link rest ->
            let (more, others) = go after
                here = [ (Phrase (Text.pack (map fst text)) (Text.splitOn "," (Text.pack names)), spanOf target)
                       | '#' : names <- [map fst target] ]
            in (map fst text ++ more, here ++ others)
        (c, _) : rest -> let (more, others) = go rest in (c : more, others)

    link cs = case break ((`elem` ("[]" :: String)) . fst) cs of
        (text@(_ : _), (']', _) : ('(', _) : rest)
            | (target@(_ : _), (')', _) : after) <- break ((== ')') . fst) rest -> Just (text, target, after)
        _ -> Nothing
    spanOf target = case (target, reverse target) of
        ((_, (l, c)) : _, (_, (l', c')) : _) | l == l' -> SrcSpan (l, c) (l, c' + 1)
                                             | otherwise -> SrcSpan (l, c) (l, c + 1)
        _ -> SrcSpan (1, 1) (1, 2)

problem :: Int -> Int -> Int -> Text -> Text -> Diagnostic
problem line col len = Diagnostic (SrcSpan (line, col) (line, col + max 1 len)) ParseError
