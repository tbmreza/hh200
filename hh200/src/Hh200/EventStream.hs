{-# LANGUAGE OverloadedStrings #-}

-- | Reading a set number of server-sent events, for @[Configs]@ @events@.
module Hh200.EventStream
    ( Outcome (..)
    , readEvents
    , Scan
    , newScan
    , seen
    , feed
    ) where

import           Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import           Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import           Data.Maybe (fromMaybe, isJust)
import           Data.Word (Word8)
import qualified Network.HTTP.Client as HC
import           System.Timeout (timeout)

import           Hh200.Http (withResponse)

-- | How reading stopped. The numbers are the events that arrived.
data Outcome = Enough | Ended Int | TimedOut Int
    deriving (Eq, Show)

-- | Send a request and read its response up to the end of the given number of
-- events, within a time in microseconds, then close the connection. The body
-- is what arrived, without anything after the last event wanted. 'Nothing' if
-- not even the headers came in time.
readEvents :: Int -> Int -> HC.Request -> HC.Manager -> IO (Maybe (HC.Response BL.ByteString, Outcome))
readEvents wanted micros req manager = do
    arrived <- newIORef Nothing
    chunks <- newIORef []
    count <- newIORef 0
    let loop reader scan = do
            chunk <- HC.brRead reader
            if BS.null chunk then pure (Ended (seen scan)) else do
                let (scan', end) = feed wanted scan chunk
                modifyIORef' chunks (maybe chunk (`BS.take` chunk) end :)
                writeIORef count (seen scan')
                if isJust end then pure Enough else loop reader scan'
    finished <- timeout micros $ withResponse uncompressed manager $ \resp -> do
        writeIORef arrived (Just ("" <$ resp))
        loop (HC.responseBody resp) newScan
    outcome <- maybe (TimedOut <$> readIORef count) pure finished
    body <- BL.fromChunks . reverse <$> readIORef chunks
    fmap (\resp -> (body <$ resp, outcome)) <$> readIORef arrived
  where
    -- http-client asks for gzip by default, and holds decompressed bytes back
    -- until it has a buffer full. An empty value makes it not ask.
    uncompressed
        | isJust (lookup "Accept-Encoding" (HC.requestHeaders req)) = req
        | otherwise = req { HC.requestHeaders = ("Accept-Encoding", "") : HC.requestHeaders req }

-- | Where in a stream the bytes read so far end.
data Scan = Scan
    { seen      :: !Int        -- ^ complete events so far
    , lineStart :: !ByteString -- ^ the first bytes of the current line
    , hasData   :: !Bool       -- ^ the current event has a @data@ field
    , afterCR   :: !Bool       -- ^ a line feed now belongs to the last line's end
    }

newScan :: Scan
newScan = Scan { seen = 0, lineStart = "", hasData = False, afterCR = False }

-- | Read a chunk. Gives the length of the part up to the end of the wanted
-- event, if that is in this chunk.
--
-- As in the HTML standard, an event ends at an empty line and counts only if
-- it has a @data@ field, so keep-alive comments don't. A line ends with LF, CR
-- or CRLF.
feed :: Int -> Scan -> ByteString -> (Scan, Maybe Int)
feed wanted = go 0
  where
    go i scan chunk = case BS.indexMaybe chunk i of
        Nothing -> (scan, Nothing)
        Just byte
            | seen scan' >= wanted -> (scan', Just (if crlf then i + 2 else i + 1))
            | otherwise -> go (i + 1) scan' chunk
          where
            scan' = step scan byte
            crlf = byte == cr && BS.indexMaybe chunk (i + 1) == Just lf

step :: Scan -> Word8 -> Scan
step scan byte
    | byte == lf && afterCR scan = scan { afterCR = False }
    | byte == lf || byte == cr = (endLine scan) { lineStart = "", afterCR = byte == cr }
    | BS.length (lineStart scan) < 8 = scan { lineStart = BS.snoc (lineStart scan) byte, afterCR = False }
    | otherwise = scan { afterCR = False }

endLine :: Scan -> Scan
endLine scan
    | BS.null (lineStart scan) = scan { seen = seen scan + fromEnum (hasData scan), hasData = False }
    | line == "data" || "data:" `BS.isPrefixOf` line = scan { hasData = True }
    | otherwise = scan
  where
    -- A stream may start with a byte order mark.
    line = fromMaybe (lineStart scan) (BS.stripPrefix "\xEF\xBB\xBF" (lineStart scan))

lf, cr :: Word8
lf = 10
cr = 13
