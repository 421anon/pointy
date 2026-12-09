{-# LANGUAGE TypeApplications #-}

module StoreReleaseSignal (
    awaitStoreReleaseRetryRequest,
    requestStoreReleaseRetry,
    takeStoreReleaseRetryRequest,
) where

import Control.Concurrent.STM (TVar, atomically, check, newTVarIO, readTVar, writeTVar)
import Control.Exception (IOException, try)
import Control.Monad (when)
import qualified Released
import System.IO.Unsafe (unsafePerformIO)

{-# NOINLINE retryRequested #-}
retryRequested :: TVar Bool
retryRequested = unsafePerformIO (newTVarIO False)

requestStoreReleaseRetry :: IO ()
requestStoreReleaseRetry = do
    pending <- try @IOException pendingStoreReleaseWork
    when (either (const True) id pending) (atomically (writeTVar retryRequested True))

takeStoreReleaseRetryRequest :: IO Bool
takeStoreReleaseRetryRequest = atomically $ do
    requested <- readTVar retryRequested
    when requested (writeTVar retryRequested False)
    pure requested

awaitStoreReleaseRetryRequest :: IO ()
awaitStoreReleaseRetryRequest = atomically $ do
    readTVar retryRequested >>= check
    writeTVar retryRequested False

pendingStoreReleaseWork :: IO Bool
pendingStoreReleaseWork = do
    releases <- Released.pendingReleases
    jobs <- Released.pendingSettleJobs
    uploads <- Released.pendingSettleUploads
    holds <- Released.pendingHolds
    pure (not (null releases) || not (null jobs) || not (null uploads) || not (null holds))
