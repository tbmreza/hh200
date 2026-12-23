{-# LANGUAGE OverloadedStrings #-}

-- | Counting server-sent events, however the bytes are split into chunks.
module EventStreamSpec (spec) where

import           Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import           Test.Tasty
import           Test.Tasty.HUnit

import           Hh200.EventStream (feed, newScan, seen)

spec :: TestTree
spec = testGroup "Server-sent events"
    [ counts "events end at an empty line" "data: a\n\ndata: b\n\n" 2
    , counts "an unfinished event doesn't count" "data: a\n\ndata: b\n" 1
    , counts "CRLF and CR end lines too" "data: a\r\n\r\ndata: b\r\rdata: c\n\r\n" 3
    , counts "comments, and events without data, don't count" ": ping\n\nevent: x\nid: 1\n\n\n\nretry: 5\n\n" 0
    , counts "several data lines are one event" "event: x\ndata: a\ndata: b\nid: 1\n\n" 1
    , counts "data without a colon counts, a longer field name doesn't" "data\n\ndatabase: x\n\n data: x\n\n" 1
    , counts "a byte order mark may come first" "\xEF\xBB\xBF\&data: a\n\n" 1
    , cutsAt "nothing after the wanted event is kept" 2 "data: a\n\n: x\n\ndata: b\n\n" "data: c\n\n"
    , cutsAt "a CRLF stays whole" 1 "data: a\r\n\r\n" "data: b\r\n\r\n"
    ]

counts :: TestName -> ByteString -> Int -> TestTree
counts name stream expected = testCase name $
    mapM_ (\n -> assertEqual ("in chunks of " ++ show n) expected (seen (feedAll (chunksOf n stream))))
        [1 .. BS.length stream]
  where feedAll = foldl (\scan chunk -> fst (feed maxBound scan chunk)) newScan

cutsAt :: TestName -> Int -> ByteString -> ByteString -> TestTree
cutsAt name wanted kept rest = testCase name $
    snd (feed wanted newScan (kept <> rest)) @?= Just (BS.length kept)

chunksOf :: Int -> ByteString -> [ByteString]
chunksOf n s | BS.null s = []
             | otherwise = let (a, b) = BS.splitAt n s in a : chunksOf n b
