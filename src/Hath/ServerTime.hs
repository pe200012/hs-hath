-- | RPC server clock offset (official Settings.getServerTime), updated from @server_time@ replies.
module Hath.ServerTime ( serverNow, setServerTime ) where

import           Data.Time.Clock.System ( SystemTime(systemSeconds), getSystemTime )

import           Relude

import           System.IO.Unsafe       ( unsafePerformIO )

offset :: IORef Int64
offset = unsafePerformIO (newIORef 0)

{-# NOINLINE offset #-}

serverNow :: IO Int64
serverNow = (+) <$> readIORef offset <*> ourNow

setServerTime :: Int64 -> IO ()
setServerTime serverTime = ourNow >>= atomicWriteIORef offset . (serverTime -)

ourNow :: IO Int64
ourNow = systemSeconds <$> getSystemTime
