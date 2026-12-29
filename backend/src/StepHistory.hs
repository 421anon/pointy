{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

module StepHistory (
    Revision (..),
    historyAt,
    stepFiles,
) where

import Control.Monad (unless)
import Control.Monad.Except (ExceptT, liftEither, runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Fix (Fix (..))
import Data.List.NonEmpty (last)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Nix.Atoms (NAtom (NInt))
import Nix.Expr.Types (Antiquoted (..), Binding (..), NExpr, NExprF (..), NKeyName (..), NString (..), VarName (..))
import Nix.Parser (parseNixText)
import Prelude hiding (last)
import Processes (cliBytesWithInput)
import StepEvaluations (CachedStep (..), StepEvaluations, evaluatedCommit, stepAtCommit)
import System.Exit (ExitCode (..))
import Text.Read (readMaybe)

data Revision = Revision
    { revCommit :: !Text
    , revAuthor :: !Text
    , revTime :: !UTCTime
    , revSubject :: !Text
    , revChanges :: ![Text]
    , revCurrent :: !Bool
    , revViewing :: !Bool
    }
    deriving (Eq, Show)

data CommitInfo = CommitInfo
    { ciCommit :: !Text
    , ciAuthor :: !Text
    , ciTime :: !UTCTime
    , ciParent :: !(Maybe Text)
    , ciSubject :: !Text
    }

data State = State
    { definition :: !(Maybe Text)
    , output :: !(Maybe Text)
    , latest :: !(Maybe Text)
    }

data Transition = Transition !Text !Text !Text

type Changes = Map Text [(Text, Text)]

{- | The step's history up to @base@. When @viewed@ names a commit, its history
is included too, and the latest change at that commit is marked as viewing.
-}
historyAt :: FilePath -> Text -> Maybe Text -> Int -> StepEvaluations -> IO (Either Text ([Revision], Bool))
historyAt repo base viewed stepId evaluations = runExceptT $ do
    let tips = T.unpack base : maybe [] (pure . T.unpack) viewed
        paths = [T.unpack file, T.unpack sources]
    raw <- git repo (["log", "--date-order", "--no-show-signature", "--no-notes", "--format=%H%x00%an%x00%ct%x00%P%x00%s", "-z"] ++ tips ++ ["--"]) BS.empty
    commits <- liftEither $ parseLog (BS.split 0 raw)
    touched <- git repo (["log", "--full-history", "--no-show-signature", "--format=%H"] ++ tips ++ ["--"] ++ paths) BS.empty
    changes <- diffTrees repo (map TE.decodeUtf8Lenient (BC.lines touched)) paths
    let (states, rows, candidates, scanning) = foldl' (visit changes) (Map.empty, [], [], False) commits
        latestAt commit = Map.lookup commit states >>= latest
        current = latestAt base
        viewing = viewed >>= latestAt
    upstream <- upstreamChanges repo file evaluations candidates
    let mark row =
            row
                { revCurrent = Just (revCommit row) == current
                , revViewing = Just (revCommit row) == viewing
                , revChanges = if Set.member (revCommit row) upstream then "upstream" : revChanges row else revChanges row
                }
    pure (map mark rows, scanning)
  where
    (file, sources) = let (f, s) = stepFiles stepId in (T.pack f, T.pack s)
    visit changes (!states, !rows, !candidates, !scanning) commit =
        let sha = ciCommit commit
            parent = maybe (State Nothing Nothing Nothing) (states Map.!) (ciParent commit)
            edits = Map.findWithDefault [] sha changes
            status = lookup file edits
            version = case status of
                Just "D" -> Nothing
                Just _ -> Just sha
                Nothing -> definition parent
            sourceChanged = any ((/= file) . fst) edits && (isJust version || isJust (definition parent))
            cached = stepAtCommit sha stepId evaluations
            path = if isJust version then cached >>= cachedStepPath else Nothing
            changed = fromMaybe False ((/=) <$> output parent <*> path)
            labels =
                ["created" | status == Just "A"]
                    ++ ["definition" | Just s <- [status], s /= "A" && s /= "D"]
                    ++ ["source" | sourceChanged]
                    ++ ["output" | changed]
                    ++ ["deleted" | status == Just "D"]
            state = State version path (if null labels then latest parent else Just sha)
            row = Revision sha (ciAuthor commit) (ciTime commit) (ciSubject commit) labels False False
            indirect = case (labels, version, ciParent commit) of
                (["output"], Just def, Just prev) -> Transition sha prev def : candidates
                _ -> candidates
            incomplete = scanning || not (evaluatedCommit sha evaluations) || isJust version /= isJust cached
         in (Map.insert sha state states, if null labels then rows else row : rows, indirect, incomplete)

upstreamChanges :: FilePath -> Text -> StepEvaluations -> [Transition] -> ExceptT Text IO (Set Text)
upstreamChanges _ _ _ [] = pure Set.empty
upstreamChanges repo file evaluations candidates = do
    edits <- diffTrees repo [sha | Transition sha _ _ <- candidates] []
    let versions = Set.toList $ Set.fromList [def | Transition _ _ def <- candidates]
    blobs <- git repo ["cat-file", "--batch"] (TE.encodeUtf8 (T.unlines [v <> ":" <> file | v <- versions]))
    deps <- liftEither (parseDefinitions versions blobs)
    let evidence (Transition sha prev def) =
            let paths = map fst $ Map.findWithDefault [] sha edits
                modified = Set.fromList (mapMaybe stepOf paths)
                stepOnly = all (\p -> "steps/" `T.isPrefixOf` p || "srcFiles/" `T.isPrefixOf` p) paths
                producer id_ =
                    let at c = stepAtCommit c id_ evaluations >>= cachedStepPath
                     in Set.member id_ modified || (stepOnly && fromMaybe False ((/=) <$> at prev <*> at sha))
             in not (Set.null modified) && any producer (deps Map.! def)
    pure $ Set.fromList [sha | t@(Transition sha _ _) <- candidates, evidence t]
  where
    stepOf path = case T.splitOn "/" path of
        ["steps", name] -> T.stripSuffix ".nix" name >>= readMaybe . T.unpack
        "srcFiles" : sid : _ -> readMaybe (T.unpack sid)
        _ -> Nothing

-- | The step's definition file and source directory, relative to the repository root.
stepFiles :: Int -> (FilePath, FilePath)
stepFiles sid = ("steps/" ++ show sid ++ ".nix", "srcFiles/" ++ show sid)

parseDefinitions :: [Text] -> ByteString -> Either Text (Map Text (Set Int))
parseDefinitions = go Map.empty
  where
    go acc [] _ = Right acc
    go acc (commit : more) bytes = case BC.break (== '\n') bytes of
        (header, rest)
            | [_, "blob", token] <- BC.words header
            , Just (size, "") <- BC.readInt token
            , size >= 0, BS.length rest >= size + 2 ->
                let blob = TE.decodeUtf8Lenient (BS.take size (BS.drop 1 rest))
                    refs = either (const Set.empty) stepRefs (parseNixText blob)
                 in go (Map.insert commit refs acc) more (BS.drop (size + 2) rest)
        _ -> Left "Cannot read historical step definitions."

stepRefs :: NExpr -> Set Int
stepRefs (Fix expr) = case expr of
    NSet _ bindings -> foldMap binding bindings
    NList values -> foldMap stepRefs values
    _ -> Set.empty
  where
    binding (NamedVar path value _)
        | isStep (last path), Fix (NConstant (NInt n)) <- value, n >= 0, n <= toInteger (maxBound :: Int) = Set.singleton (fromInteger n)
        | otherwise = stepRefs value
    binding Inherit{} = Set.empty
    isStep (StaticKey (VarName "step")) = True
    isStep (DynamicKey (Plain (DoubleQuoted [Plain "step"]))) = True
    isStep _ = False

git :: FilePath -> [String] -> ByteString -> ExceptT Text IO ByteString
git repo args input = do
    (code, out, err) <- liftIO $ cliBytesWithInput input "git" ("-C" : repo : args)
    unless (code == ExitSuccess) $ throwError (T.strip (TE.decodeUtf8Lenient err))
    pure out

diffTrees :: FilePath -> [Text] -> [String] -> ExceptT Text IO Changes
diffTrees repo commits paths = do
    let args = ["diff-tree", "--stdin", "--root", "--diff-merges=first-parent", "--no-renames", "--no-ext-diff", "-r", "--name-status", "-z", "--"]
    out <- git repo (args ++ paths) (TE.encodeUtf8 (T.unlines commits))
    liftEither $ parse Map.empty (BS.split 0 out)
  where
    parse acc [] = Right acc
    parse acc [""] = Right acc
    parse acc (sha : rest)
        | BS.length sha == 40 =
            let (entries, more) = files rest
             in parse (Map.insert (TE.decodeUtf8Lenient sha) entries acc) more
        | otherwise = Left "Cannot read the changed files in Git history."
    files (status : path : rest)
        | BS.length status == 1 =
            let (older, more) = files rest
             in ((TE.decodeUtf8Lenient path, TE.decodeUtf8Lenient status) : older, more)
    files rest = ([], rest)

parseLog :: [ByteString] -> Either Text [CommitInfo]
parseLog = go []
  where
    go acc [""] = Right acc
    go acc (sha : author : seconds : parents : subject : rest)
        | Just (timestamp, "") <- BC.readInteger seconds =
            let commit = CommitInfo (decode sha) (decode author) (posixSecondsToUTCTime (fromInteger timestamp)) (decode <$> listToMaybe (BC.words parents)) (decode subject)
             in go (commit : acc) rest
    go _ _ = Left "Cannot read Git history."
    decode = TE.decodeUtf8Lenient
