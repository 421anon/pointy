{-# LANGUAGE OverloadedStrings #-}

module ProjectFiles (
    jsonToNix,
    valueToNix,
    stepDefinitionNix,
    rewriteNixFile,
    projectFilePath,
    stepFilePath,
    nextProjectId,
    srcFilesPath,
    copyClonedSrcFiles,
    saveStep,
    writeTreePlan,
    RawProjectFile (..),
    loadRawProjectFilesAt,
    loadTreeState,
    applyTreeOpsIn,
    applyTreeOpsInWith,
) where

import Control.Exception (IOException, try)
import Control.Monad (forM, forM_, unless, when)
import Control.Monad.Except (ExceptT (..), liftEither, throwError)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Data.Aeson (FromJSON (..), Object, Value (..), eitherDecode, eitherDecodeStrict', encode, withObject, (.:))
import Data.ByteString (ByteString)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LB
import Data.Char (isDigit)
import Data.Fix (foldFix)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, mapMaybe)
import Data.Scientific (floatingOrInteger)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import qualified Data.Vector as V
import DependencyRefs (decodeStepDefinition, rewriteDependencyRefs, stepRelocations)
import Effectful (Eff, IOE, (:>))
import Effects (Eval, evalExpr)
import Nix.Expr.Shorthands (attrsE, mkBool, mkFloat, mkIndentedStr, mkInt, mkList, mkNull, mkStr)
import Nix.Expr.Types (Antiquoted (..), NExpr, NExprF (..), NString (..))
import Nix.Pretty (exprFNixDoc, getDoc, simpleExpr)
import Prettyprinter (defaultLayoutOptions, hardline, layoutPretty, pretty)
import Prettyprinter.Render.Text (renderStrict)
import ProjectTree (ProjectSource (..), TreeOp, TreePlan (..), TreeState (..), applyTreeOps, renderTreeOpError)
import System.Directory (copyFile, createDirectoryIfMissing, doesDirectoryExist, listDirectory)
import System.FilePath (makeRelative, takeBaseName, takeExtension, (</>))
import Text.Read (readMaybe)
import UserRepo (ReadRepoContext (..), WriteRepoContext (..), runNixEvalJsonApplyInRepo, snapshotWriteRepo)

jsonToNix :: LB.ByteString -> Either String T.Text
jsonToNix bs = valueToNix <$> eitherDecode bs

valueToNix :: Value -> T.Text
valueToNix = renderMultilineNix . jsonValueToNixExpr

stepDefinitionNix :: Value -> Either String T.Text
stepDefinitionNix definition = jsonToNix (encode (withoutEvaluatorId definition))
  where
    withoutEvaluatorId (Object fields) = Object (KeyMap.delete "id" fields)
    withoutEvaluatorId value = value

rewriteNixFile :: (Eval :> es, IOE :> es) => WriteRepoContext -> FilePath -> T.Text -> ExceptT String (Eff es) ()
rewriteNixFile ctx path transformation = do
    snapshot <- ExceptT $ snapshotWriteRepo ctx
    output <- ExceptT $ evalExpr $ "let orig = import " <> snapshotPathExpression snapshot ctx path <> "; in " <> T.unpack transformation
    nixResult <- liftEither $ jsonToNix (LB.fromStrict output)
    liftIO $ TIO.writeFile path (nixResult <> "\n")

snapshotRootExpression :: ReadRepoContext -> String
snapshotRootExpression snapshot =
    "(builtins.fetchGit { url = "
        ++ nixString ("file://" ++ readRepoPath snapshot)
        ++ "; rev = "
        ++ nixString (readCommitHash snapshot)
        ++ "; allRefs = true; })"

snapshotPathExpression :: ReadRepoContext -> WriteRepoContext -> FilePath -> String
snapshotPathExpression snapshot (WriteRepoContext worktreePath) path =
    "(" ++ snapshotRootExpression snapshot ++ " + " ++ nixString ("/" ++ makeRelative worktreePath path) ++ ")"

nixString :: String -> String
nixString value = "\"" ++ concatMap escape value ++ "\""
  where
    escape '"' = "\\\""
    escape '\\' = "\\\\"
    escape '$' = "\\$"
    escape '\n' = "\\n"
    escape character = [character]

projectFilePath :: FilePath -> Int -> FilePath
projectFilePath worktreePath projectId = worktreePath </> "projects" </> projectFileName projectId

projectFileName :: Int -> FilePath
projectFileName projectId = show projectId ++ ".nix"

projectFileIds :: FilePath -> IO [Int]
projectFileIds worktreePath = numberedFileIds (worktreePath </> "projects")

stepFilePath :: FilePath -> Int -> FilePath
stepFilePath worktreePath stepId = worktreePath </> "steps" </> stepFileName stepId

stepFileName :: Int -> FilePath
stepFileName stepId = show stepId ++ ".nix"

stepFileIds :: FilePath -> IO [Int]
stepFileIds worktreePath = numberedFileIds (worktreePath </> "steps")

numberedFileIds :: FilePath -> IO [Int]
numberedFileIds dir = do
    exists <- doesDirectoryExist dir
    if not exists
        then return []
        else mapMaybe numberedFileId <$> listDirectory dir
  where
    numberedFileId file
        | takeExtension file == ".nix" = readMaybe (takeBaseName file)
        | otherwise = Nothing

nextProjectId :: FilePath -> IO Int
nextProjectId worktreePath = nextId (worktreePath </> "projects")

nextStepId :: FilePath -> IO Int
nextStepId worktreePath = nextId (worktreePath </> "steps")

nextId :: FilePath -> IO Int
nextId dir = do
    ids <- numberedFileIds dir
    return $ if null ids then 1 else maximum ids + 1

saveStep :: (IOE :> es) => FilePath -> Maybe Int -> LB.ByteString -> ExceptT String (Eff es) Int
saveStep worktreePath maybeId jsonBody = do
    nixText <- liftEither $ jsonToNix jsonBody
    stepId <- liftIO $ maybe (nextStepId worktreePath) return maybeId
    liftIO $ TIO.writeFile (stepFilePath worktreePath stepId) (nixText <> "\n")
    return stepId

writeTreePlan :: FilePath -> TreePlan -> IO ()
writeTreePlan worktreePath plan =
    forM_ (Map.toList (planWrites plan)) $ \(projectId, fields) ->
        TIO.writeFile (projectFilePath worktreePath projectId) (valueToNix (Object fields) <> "\n")

srcFilesPath :: FilePath -> Int -> FilePath
srcFilesPath worktreePath stepId = worktreePath </> "srcFiles" </> show stepId

copyClonedSrcFiles :: FilePath -> Maybe Int -> Int -> IO ()
copyClonedSrcFiles _ Nothing _ = return ()
copyClonedSrcFiles worktreePath (Just sourceId) newStepId = do
    let sourceDir = srcFilesPath worktreePath sourceId
        destDir = srcFilesPath worktreePath newStepId
    sourceExists <- doesDirectoryExist sourceDir
    when sourceExists $ copyDirectoryRecursive sourceDir destDir

copyDirectoryRecursive :: FilePath -> FilePath -> IO ()
copyDirectoryRecursive sourceDir destDir = do
    createDirectoryIfMissing True destDir
    entries <- listDirectory sourceDir
    forM_ entries $ \entry -> do
        let sourcePath = sourceDir </> entry
            destPath = destDir </> entry
        isDir <- doesDirectoryExist sourcePath
        if isDir
            then copyDirectoryRecursive sourcePath destPath
            else copyFile sourcePath destPath

data RawProjectFile = RawProjectFile
    { rawFileId :: Int
    , rawFilePayload :: Maybe T.Text
    }

instance FromJSON RawProjectFile where
    parseJSON = withObject "RawProjectFile" $ \fields ->
        RawProjectFile <$> fields .: "id" <*> fields .: "payload"

loadTreeState :: (Eval :> es, IOE :> es) => WriteRepoContext -> ExceptT String (Eff es) TreeState
loadTreeState ctx@(WriteRepoContext worktreePath) = do
    projectIds <- liftIO $ projectFileIds worktreePath
    entries <- loadRawProjectEntries ctx projectIds
    stepIds <- liftIO $ Set.fromList <$> stepFileIds worktreePath
    return
        TreeState
            { treeProjects = Map.fromList [(rawFileId entry, source entry) | entry <- entries]
            , treeSteps = stepIds
            }
  where
    source entry = case rawFilePayload entry of
        Just payload -> either ProjectUnreadable ProjectReadable (eitherDecodeStrict' (TE.encodeUtf8 payload))
        Nothing -> ProjectUnreadable "the file could not be evaluated"

loadRawProjectEntries :: (Eval :> es, IOE :> es) => WriteRepoContext -> [Int] -> ExceptT String (Eff es) [RawProjectFile]
loadRawProjectEntries ctx projectIds = do
    snapshot <- ExceptT $ snapshotWriteRepo ctx
    batched <- lift $ evalExpr (rawProjectsExpression snapshot ctx projectIds)
    case batched >>= decodeRawProjectFiles of
        Right entries -> pure entries
        Left _ -> mapM (loadRawProjectEntry ctx) projectIds

loadRawProjectEntry :: (Eval :> es, IOE :> es) => WriteRepoContext -> Int -> ExceptT String (Eff es) RawProjectFile
loadRawProjectEntry ctx projectId = do
    snapshot <- ExceptT $ snapshotWriteRepo ctx
    result <- lift $ evalExpr (rawProjectExpression snapshot ctx projectId)
    pure $ case result >>= decodeRawProjectFile of
        Right entry -> entry
        Left _ -> RawProjectFile projectId Nothing

decodeRawProjectFiles :: ByteString -> Either String [RawProjectFile]
decodeRawProjectFiles = eitherDecodeStrict'

decodeRawProjectFile :: ByteString -> Either String RawProjectFile
decodeRawProjectFile = eitherDecodeStrict'

loadRawProjectFilesAt :: (Eval :> es, IOE :> es) => ReadRepoContext -> ExceptT String (Eff es) [RawProjectFile]
loadRawProjectFilesAt ctx = do
    output <- runNixEvalJsonApplyInRepo ctx rawProjectsAtExpression ""
    either (throwError . ("Failed to read the project files: " ++)) pure (decodeRawProjectFiles output)

rawProjectsAtExpression :: String
rawProjectsAtExpression =
    "flake: let "
        ++ "dir = flake.outPath + \"/projects\"; "
        ++ "names = if builtins.pathExists dir then builtins.attrNames (builtins.readDir dir) else [ ]; "
        ++ "isProject = name: builtins.match \"[0-9]+\\\\.nix\" name != null; "
        ++ "load = name: let attempt = builtins.tryEval (builtins.toJSON (import (dir + (\"/\" + name)))); "
        ++ "in { id = builtins.fromJSON (builtins.substring 0 (builtins.stringLength name - 4) name); "
        ++ "payload = if attempt.success then attempt.value else null; }; "
        ++ "in map load (builtins.filter isProject names)"

applyTreeOpsIn :: (Eval :> es, IOE :> es) => WriteRepoContext -> [TreeOp] -> ExceptT String (Eff es) (TreeState, TreePlan)
applyTreeOpsIn ctx = applyTreeOpsInWith ctx (\_ _ -> return ())

applyTreeOpsInWith :: (Eval :> es, IOE :> es) => WriteRepoContext -> (TreeState -> TreePlan -> ExceptT String (Eff es) ()) -> [TreeOp] -> ExceptT String (Eff es) (TreeState, TreePlan)
applyTreeOpsInWith ctx@(WriteRepoContext worktreePath) validate ops = do
    state <- loadTreeState ctx
    plan <- either (throwError . renderTreeOpError) pure (applyTreeOps state ops)
    validate state plan
    liftIO $ writeTreePlan worktreePath plan
    rewriteRelocatedDependencies ctx state plan
    pure (state, plan)

rewriteRelocatedDependencies :: (Eval :> es, IOE :> es) => WriteRepoContext -> TreeState -> TreePlan -> ExceptT String (Eff es) ()
rewriteRelocatedDependencies ctx@(WriteRepoContext worktreePath) state plan =
    unless (Map.null relocations) $ do
        dependentIds <- liftIO (stepIdsMentioning worktreePath (Map.keysSet relocations))
        forM_ dependentIds $ \stepId ->
            when (stepId `notElem` planDeletedSteps plan) $ do
                snapshot <- ExceptT $ snapshotWriteRepo ctx
                imported <- lift $ evalExpr ("import " ++ snapshotPathExpression snapshot ctx (stepFilePath worktreePath stepId))
                case imported >>= decodeStepDefinition of
                    Right (Just definition)
                        | (True, rewritten) <- rewriteDependencyRefs relocations definition ->
                            writeStepDefinition worktreePath stepId rewritten
                    _ -> pure ()
  where
    relocations = stepRelocations (treeStateProjects state) (treePlanProjects state plan)

stepIdsMentioning :: FilePath -> Set.Set Int -> IO [Int]
stepIdsMentioning worktreePath stepIds = do
    present <- stepFileIds worktreePath
    fmap catMaybes $ forM present $ \stepId -> do
        contents <- try (TIO.readFile (stepFilePath worktreePath stepId)) :: IO (Either IOException T.Text)
        pure $ case contents of
            Right text | mentionsAny stepIds text -> Just stepId
            _ -> Nothing

mentionsAny :: Set.Set Int -> T.Text -> Bool
mentionsAny stepIds text =
    not (Set.null (Set.intersection stepIds (Set.fromList (digitRuns text))))

digitRuns :: T.Text -> [Int]
digitRuns text =
    mapMaybe (readMaybe . T.unpack) (filter (T.all isDigit) (T.groupBy (\first second -> isDigit first == isDigit second) text))

treeStateProjects :: TreeState -> Value
treeStateProjects state = Object (projectsObject (Map.mapMaybe readableProject (treeProjects state)))

treePlanProjects :: TreeState -> TreePlan -> Value
treePlanProjects state plan = Object (projectsObject after)
  where
    before = Map.mapMaybe readableProject (treeProjects state)
    after = foldr Map.delete (Map.union (planWrites plan) before) (planDeletedProjects plan)

readableProject :: ProjectSource -> Maybe Object
readableProject (ProjectReadable fields) = Just fields
readableProject (ProjectUnreadable _) = Nothing

projectsObject :: Map.Map Int Object -> Object
projectsObject projects =
    KeyMap.fromList [(Key.fromString (show projectId), Object fields) | (projectId, fields) <- Map.toList projects]

writeStepDefinition :: (IOE :> es) => FilePath -> Int -> Value -> ExceptT String (Eff es) ()
writeStepDefinition worktreePath stepId definition = do
    nixText <- liftEither (stepDefinitionNix definition)
    liftIO $ TIO.writeFile (stepFilePath worktreePath stepId) (nixText <> "\n")

rawProjectsExpression :: ReadRepoContext -> WriteRepoContext -> [Int] -> String
rawProjectsExpression snapshot ctx projectIds =
    "let dir = "
        ++ snapshotPathExpression snapshot ctx (writeWorktreePath ctx </> "projects")
        ++ "; load = id: let attempt = builtins.tryEval (builtins.toJSON (import (dir + (\"/\" + toString id + \".nix\")))); "
        ++ "in { id = id; payload = if attempt.success then attempt.value else null; }; "
        ++ "in map load [ "
        ++ unwords (map show projectIds)
        ++ " ]"

rawProjectExpression :: ReadRepoContext -> WriteRepoContext -> Int -> String
rawProjectExpression snapshot ctx projectId =
    "let dir = "
        ++ snapshotPathExpression snapshot ctx (writeWorktreePath ctx </> "projects")
        ++ "; id = "
        ++ show projectId
        ++ "; attempt = builtins.tryEval (builtins.toJSON (import (dir + (\"/\" + toString id + \".nix\")))); "
        ++ "in { id = id; payload = if attempt.success then attempt.value else null; }"

jsonValueToNixExpr :: Value -> NExpr
jsonValueToNixExpr (Object obj) =
    attrsE [(Key.toText key, jsonValueToNixExpr value) | (key, value) <- KeyMap.toAscList obj]
jsonValueToNixExpr (Array arr) = mkList (map jsonValueToNixExpr $ V.toList arr)
jsonValueToNixExpr (String text)
    | T.any (== '\n') text = mkIndentedStr 0 text
    | otherwise = mkStr text
jsonValueToNixExpr (Number number) = either mkFloat mkInt $ floatingOrInteger number
jsonValueToNixExpr (Bool boolean) = mkBool boolean
jsonValueToNixExpr Null = mkNull

renderMultilineNix :: NExpr -> T.Text
renderMultilineNix = renderStrict . layoutPretty defaultLayoutOptions . getDoc . foldFix renderNode
  where
    renderNode (NStr (Indented _ [Plain text])) =
        simpleExpr $ "''" <> hardline <> pretty (T.replace "${" "''${" $ T.replace "'" "''\\'" text) <> "''"
    renderNode node = exprFNixDoc node
