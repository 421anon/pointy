module ReclaimWake (
    awaitReclaimWake,
    wakeReclaimer,
) where

import Control.Concurrent.STM (TVar, atomically, check, newTVarIO, readTVar, writeTVar)
import System.IO.Unsafe (unsafePerformIO)

{-# NOINLINE wakeVar #-}
wakeVar :: TVar Bool
wakeVar = unsafePerformIO (newTVarIO True)

wakeReclaimer :: IO ()
wakeReclaimer = atomically (writeTVar wakeVar True)

awaitReclaimWake :: IO ()
awaitReclaimWake = atomically $ do
    readTVar wakeVar >>= check
    writeTVar wakeVar False
