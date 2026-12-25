-- | Compiling a test's script, and sockets for the servers warp can't be.
module Support.Script
  ( compiled
  , compiledAt
  , loopbackSocket
  , refusedPort
  ) where

import           Control.Exception (bracket)
import qualified Data.Text as Text
import qualified Network.Socket as N
import           Test.Tasty.HUnit (assertFailure)

import           Hh200.Scanner (analyze, replaceStr)
import           Hh200.Types (Script, snippet)

-- | The script, or a failed test with the compiler's error.
compiled :: String -> IO Script
compiled src = analyze (snippet (Text.pack src)) >>= either failed pure
  where failed e = assertFailure ("script doesn't compile: " ++ Text.unpack e ++ "\n" ++ src)

-- | 'compiled', with @PORT@ in the script standing for this port.
compiledAt :: Int -> String -> IO Script
compiledAt port = compiled . replaceStr "PORT" (show port)

-- | A socket bound to a free loopback port, closed when the action ends. It
-- refuses connections until the action listens on it.
loopbackSocket :: (N.Socket -> Int -> IO a) -> IO a
loopbackSocket act = bracket (N.socket N.AF_INET N.Stream N.defaultProtocol) N.close $ \sock -> do
    N.bind sock (N.SockAddrInet 0 (N.tupleToHostAddress (127, 0, 0, 1)))
    act sock . fromIntegral =<< N.socketPort sock

-- | A loopback port nothing listens on, so connecting is refused at once.
refusedPort :: IO Int
refusedPort = loopbackSocket (const pure)
