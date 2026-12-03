{-# LANGUAGE OverloadedStrings #-}

module Handlers.StepOutput (resolveStepOutPath, resolveStepOutPathEither) where

import Certificates (friendlyEvalError)
import Control.Monad.Except (ExceptT (..), runExceptT)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import EvalOutput (evalOutputText)
import Effectful (Eff)
import Effects (App, AppM)
import Servant (ServerError (..), err500, throwError)
import UserRepo (ReadRepoContext (..), runNixEvalRawInRepo, userRepoPath, withReadRepoTransaction)

resolveStepOutPathEither :: App es => Int -> Maybe Text -> Eff es (Either String Text)
resolveStepOutPathEither stepId mCommit = runExceptT $ do
    repoPath <- liftIO userRepoPath
    commitHash <- case mCommit of
        Just c -> return (T.unpack c)
        Nothing -> ExceptT $ withReadRepoTransaction $ \(ReadRepoContext _ hash) -> return hash
    let ctx = ReadRepoContext repoPath commitHash
    result <- lift $ runExceptT $ runNixEvalRawInRepo ctx ("#pointy.steps." ++ show stepId ++ ".outPath")
    case result of
        Left err -> ExceptT $ pure $ Left (friendlyEvalError "Cannot evaluate step output at this revision" err)
        Right path -> return (evalOutputText path)

resolveStepOutPath :: Int -> Maybe Text -> AppM Text
resolveStepOutPath stepId mCommit = do
    result <- lift (resolveStepOutPathEither stepId mCommit)
    case result of
        Left err -> throwError err500{errBody = TLE.encodeUtf8 (TL.pack err)}
        Right path -> return path
