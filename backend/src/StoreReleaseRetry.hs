{-# LANGUAGE TypeApplications #-}

module StoreReleaseRetry (
    retryStoreReleasePending,
    startStoreReleaseRetry,
) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Exception (SomeException, displayException, try)
import Control.Monad (forever, void)
import EffectRunner (runAppEffects)
import Effects (retryPendingReleases, retryPendingSettles)
import StoreReleaseSignal (awaitStoreReleaseRetryRequest)
import System.IO.Unsafe (unsafePerformIO)

{-# NOINLINE retryLock #-}
retryLock :: MVar ()
retryLock = unsafePerformIO (newMVar ())

retryStoreReleasePending :: IO ()
retryStoreReleasePending =
    withMVar retryLock $ \_ -> do
        outcome <- try @SomeException (runAppEffects (retryPendingReleases >> retryPendingSettles))
        either (\err -> putStrLn ("Shared-store retry failed: " ++ displayException err)) pure outcome

startStoreReleaseRetry :: IO ()
startStoreReleaseRetry = void $ forkIO $ forever $ do
    awaitStoreReleaseRetryRequest
    retryStoreReleasePending
