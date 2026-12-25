{-# LANGUAGE OverloadedStrings #-}

-- | An MCP client: 'runMcp' on a pair of pipes, and ways to read its answers.
module Support.Mcp
  ( Client (..)
  , withMcp
  , sendRaw
  , send
  , recv
  , request
  , notification
  , call
  , callTool
  , at
  , toolText
  , isToolError
  ) where

import           Control.Concurrent (forkIO)
import           Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar)
import           Control.Exception (SomeException, finally, try)
import           Data.Aeson (Value (..), eitherDecodeStrict, encode, object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as BL
import           Data.Text (Text)
import qualified Data.Vector as V
import           System.IO (Handle, hClose, hFlush)
import           System.Process (createPipe)
import           System.Timeout (timeout)
import           Test.Tasty.HUnit (assertFailure)

import           Hh200.McpServer (runMcp)

data Client = Client
  { cIn  :: Handle   -- ^ we write requests here
  , cOut :: Handle   -- ^ we read responses here
  , cDone :: MVar ()  -- ^ filled when 'runMcp' returns
  }

-- | Run the server on pipes for the duration of the action.
withMcp :: (Client -> IO a) -> IO a
withMcp act = do
    (srvIn, cliIn) <- createPipe
    (cliOut, srvOut) <- createPipe
    done <- newEmptyMVar
    _ <- forkIO $ (runMcp srvIn srvOut `finally` hClose srvOut) `finally` putMVar done ()
    act (Client cliIn cliOut done) `finally` (try (hClose cliIn) :: IO (Either SomeException ()))

sendRaw :: Client -> BS.ByteString -> IO ()
sendRaw c bs = BS.hPut (cIn c) (bs <> "\n") >> hFlush (cIn c)

send :: Client -> Value -> IO ()
send c = sendRaw c . BL.toStrict . encode

-- | Read one response line, failing the test after 5 s.
recv :: Client -> IO Value
recv c = do
    mLine <- timeout 5000000 (C8.hGetLine (cOut c))
    case mLine of
        Nothing -> assertFailure "no response within 5 s" >> pure Null
        Just line -> case eitherDecodeStrict line of
            Right v -> pure v
            Left e -> assertFailure ("response is not JSON (" ++ e ++ "): " ++ show line) >> pure Null

request :: Int -> Text -> Value -> Value
request i method params = object
    [ "jsonrpc" .= ("2.0" :: Text), "id" .= i, "method" .= method, "params" .= params ]

notification :: Text -> Value
notification method = object [ "jsonrpc" .= ("2.0" :: Text), "method" .= method ]

call :: Client -> Int -> Text -> Value -> IO Value
call c i method params = send c (request i method params) >> recv c

callTool :: Client -> Int -> Text -> Value -> IO Value
callTool c i name args = call c i "tools/call" (object ["name" .= name, "arguments" .= args])

-- | Follow a path of object keys.
at :: [Text] -> Value -> Maybe Value
at [] v = Just v
at (k:ks) (Object o) = KM.lookup (Key.fromText k) o >>= at ks
at _ _ = Nothing

-- | The text of a tool result's first content item.
toolText :: Value -> Text
toolText v = case at ["result", "content"] v of
    Just (Array xs) | Just (Object o) <- xs V.!? 0, Just (String t) <- KM.lookup "text" o -> t
    _ -> ""

isToolError :: Value -> Bool
isToolError v = at ["result", "isError"] v == Just (Bool True)
