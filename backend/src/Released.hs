{-# LANGUAGE OverloadedStrings #-}

module Released (
    clearReleased,
    forgetHolds,
    forgetPendingReleases,
    forgetSettleJobs,
    forgetSettleUpload,
    isPendingHold,
    isPendingRelease,
    isReleased,
    markReleased,
    pendingHolds,
    pendingReleases,
    pendingSettleJobs,
    pendingSettleUploads,
    releasedPaths,
    rememberHolds,
    rememberPendingReleases,
    rememberSettleJobs,
    rememberSettleUpload,
) where

import Control.Exception (IOException, try)
import Control.Monad (forM_, when)
import Data.List (isPrefixOf, sort, stripPrefix)
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getHomeDirectory, listDirectory, removeFile)
import System.FilePath (takeFileName, (</>))

stateDir :: IO FilePath
stateDir = (</> ".local" </> "state" </> "pointy") <$> getHomeDirectory

releasedDir :: IO FilePath
releasedDir = (</> "released") <$> stateDir

settleDir :: IO FilePath
settleDir = (</> "settles") <$> stateDir

releaseJournalDir :: IO FilePath
releaseJournalDir = (</> "releases") <$> stateDir

holdJournalDir :: IO FilePath
holdJournalDir = (</> "holds") <$> stateDir

storePathOfName :: String -> FilePath
storePathOfName name = "/nix/store/" ++ name

isReleased :: FilePath -> IO Bool
isReleased path = do
    directory <- releasedDir
    doesFileExist (directory </> takeFileName path)

markReleased :: [FilePath] -> IO ()
markReleased paths = do
    directory <- releasedDir
    createDirectoryIfMissing True directory
    forM_ paths $ \path -> do
        let entry = directory </> takeFileName path
        exists <- doesFileExist entry
        when (not exists) (writeFile entry "")

releasedPaths :: IO (Set FilePath)
releasedPaths = do
    directory <- releasedDir
    exists <- doesDirectoryExist directory
    if not exists
        then pure Set.empty
        else Set.fromList . map storePathOfName <$> listDirectory directory

clearReleased :: [FilePath] -> IO ()
clearReleased paths = do
    directory <- releasedDir
    forM_ paths $ \path -> ignoreMissing (removeFile (directory </> takeFileName path))

rememberPendingReleases :: [FilePath] -> IO ()
rememberPendingReleases paths = rememberEntries releaseJournalDir takeFileName paths

forgetPendingReleases :: [FilePath] -> IO ()
forgetPendingReleases paths = forgetEntries releaseJournalDir takeFileName paths

pendingReleases :: IO [FilePath]
pendingReleases = do
    directory <- releaseJournalDir
    exists <- doesDirectoryExist directory
    if not exists then pure [] else map storePathOfName . sort <$> listDirectory directory

isPendingRelease :: FilePath -> IO Bool
isPendingRelease path = do
    directory <- releaseJournalDir
    doesFileExist (directory </> takeFileName path)

rememberHolds :: [FilePath] -> IO ()
rememberHolds paths = rememberEntries holdJournalDir takeFileName paths

forgetHolds :: [FilePath] -> IO ()
forgetHolds paths = forgetEntries holdJournalDir takeFileName paths

pendingHolds :: IO [FilePath]
pendingHolds = do
    directory <- holdJournalDir
    exists <- doesDirectoryExist directory
    if not exists then pure [] else map storePathOfName . sort <$> listDirectory directory

isPendingHold :: FilePath -> IO Bool
isPendingHold path = do
    directory <- holdJournalDir
    doesFileExist (directory </> takeFileName path)

rememberSettleJobs :: [String] -> IO ()
rememberSettleJobs ids = rememberEntries settleDir ("job-" ++) ids

rememberSettleUpload :: FilePath -> IO ()
rememberSettleUpload path = rememberEntries settleDir ("upload-" ++) [takeFileName path]

rememberEntries :: IO FilePath -> (String -> String) -> [String] -> IO ()
rememberEntries directoryAction name ids = do
    directory <- directoryAction
    createDirectoryIfMissing True directory
    forM_ ids $ \ident -> do
        let entry = directory </> name ident
        exists <- doesFileExist entry
        when (not exists) (writeFile entry "")

pendingSettleJobs :: IO [String]
pendingSettleJobs = mapMaybe (stripPrefix "job-") <$> pendingEntries

pendingSettleUploads :: IO [FilePath]
pendingSettleUploads = map (storePathOfName . drop (length uploadPrefix)) . filter (uploadPrefix `isPrefixOf`) <$> pendingEntries
  where
    uploadPrefix = "upload-"

pendingEntries :: IO [String]
pendingEntries = do
    directory <- settleDir
    exists <- doesDirectoryExist directory
    if not exists then pure [] else sort <$> listDirectory directory

forgetSettleJobs :: [String] -> IO ()
forgetSettleJobs ids = forgetEntries settleDir ("job-" ++) ids

forgetSettleUpload :: FilePath -> IO ()
forgetSettleUpload path = forgetEntries settleDir ("upload-" ++) [takeFileName path]

forgetEntries :: IO FilePath -> (String -> String) -> [String] -> IO ()
forgetEntries directoryAction name ids = do
    directory <- directoryAction
    forM_ ids $ \ident -> ignoreMissing (removeFile (directory </> name ident))

ignoreMissing :: IO () -> IO ()
ignoreMissing action = do
    outcome <- try action :: IO (Either IOException ())
    case outcome of
        Left _ -> pure ()
        Right () -> pure ()
