{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Processes (cli, cliBytes, cliWithEnvironment) where

import Control.Concurrent.Async (concurrently)
import Control.Exception (IOException, try)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Exit (ExitCode (..))
import System.IO (Handle, hClose)
import System.Environment (getEnvironment)
import System.Process (CreateProcess (..), StdStream (..), proc, waitForProcess, withCreateProcess)

cli :: FilePath -> [String] -> IO (ExitCode, String, String)
cli = cliWithEnvironment []

cliWithEnvironment :: [(String, String)] -> FilePath -> [String] -> IO (ExitCode, String, String)
cliWithEnvironment extra command args = do
    (code, stdout, stderr) <- cliBytesWith extra command args
    return (code, T.unpack (TE.decodeUtf8Lenient stdout), T.unpack (TE.decodeUtf8Lenient stderr))

cliBytes :: FilePath -> [String] -> IO (ExitCode, BS.ByteString, BS.ByteString)
cliBytes = cliBytesWith []

cliBytesWith :: [(String, String)] -> FilePath -> [String] -> IO (ExitCode, BS.ByteString, BS.ByteString)
cliBytesWith extra command args = do
    environment <- if null extra then return Nothing else Just . (extra ++) . filter ((`notElem` map fst extra) . fst) <$> getEnvironment
    outcome <- try @IOException $ do
        withCreateProcess (proc command args){env = environment, std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe} $ \mIn mOut mErr processHandle -> do
            mapM_ hClose mIn
            (stdout, stderr) <- concurrently (drainHandle mOut) (drainHandle mErr)
            code <- waitForProcess processHandle
            return (code, stdout, stderr)
    return $ case outcome of
        Left err -> (ExitFailure 127, BS.empty, TE.encodeUtf8 (T.pack (show err)))
        Right result -> result

drainHandle :: Maybe Handle -> IO BS.ByteString
drainHandle Nothing = return BS.empty
drainHandle (Just handle_) = BS.hGetContents handle_
