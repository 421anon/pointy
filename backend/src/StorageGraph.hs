module StorageGraph (
    PathInfo (..),
    RevisionAccount (..),
    RevisionKind (..),
    StoreAccounting (..),
    accountStore,
) where

import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Data.IntSet (IntSet)
import qualified Data.IntSet as IntSet
import Data.List (foldl')
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import Ingest (storeRefName)

data PathInfo = PathInfo
    { pathInfoSize :: Integer
    , pathInfoReferences :: [Text]
    , pathInfoFixed :: Bool
    }
    deriving (Eq, Show)

data RevisionKind = Upload | Download | Derived
    deriving (Eq, Show)

data RevisionAccount = RevisionAccount
    { accountOwnBytes :: Integer
    , accountFreedBytes :: Integer
    , accountRooted :: [Text]
    , accountKind :: RevisionKind
    }
    deriving (Eq, Show)

data StoreAccounting = StoreAccounting
    { accountingKeptBytes :: Integer
    , accountingRevisions :: Map Text RevisionAccount
    }
    deriving (Eq, Show)

data Owner = OwnedBy !Int | Shared
    deriving (Eq)

data Graph = Graph
    { graphIndex :: Map Text Int
    , graphPaths :: V.Vector Text
    , graphSizes :: V.Vector Integer
    , graphFixed :: V.Vector Bool
    , graphReferences :: V.Vector IntSet
    }

accountStore :: Map Text PathInfo -> Set Text -> Set Text -> StoreAccounting
accountStore infos rootPaths outputPaths =
    StoreAccounting
        { accountingKeptBytes = bytesOf graph kept
        , accountingRevisions =
            Map.fromList
                [ (graphPaths graph V.! output, account output)
                | output <- IntSet.toList keptOutputs
                ]
        }
  where
    graph = buildGraph infos
    idsOf = IntSet.fromList . mapMaybe (`Map.lookup` graphIndex graph) . Set.toList
    roots = idsOf rootPaths
    kept = closureOf graph roots
    keptOutputs = IntSet.intersection (idsOf outputPaths) kept
    subordinate = IntSet.difference (IntSet.intersection roots (closureOf graph keptOutputs)) keptOutputs
    sources = IntSet.difference roots subordinate
    owners = foldl' (claimFrom graph sources keptOutputs) IntMap.empty (IntSet.toList sources)
    ownedBy output path = IntMap.lookup path owners == Just (OwnedBy output)
    account output =
        let reached = closureOf graph (IntSet.singleton output)
            dependencies = IntSet.delete output (IntSet.intersection reached keptOutputs)
            own = IntSet.difference reached (closureOf graph dependencies)
            exclusive = IntSet.filter (ownedBy output) reached
            rooted = output : IntSet.toList (IntSet.intersection exclusive (IntSet.delete output subordinate))
         in RevisionAccount
                { accountOwnBytes = bytesOf graph own
                , accountFreedBytes = bytesOf graph (IntSet.intersection exclusive own)
                , accountRooted = map (graphPaths graph V.!) rooted
                , accountKind = kindOf graph own
                }

kindOf :: Graph -> IntSet -> RevisionKind
kindOf graph own
    | any isUploadPath paths = Upload
    | any (graphFixed graph V.!) (IntSet.toList own) = Download
    | otherwise = Derived
  where
    paths = map (graphPaths graph V.!) (IntSet.toList own)

isUploadPath :: Text -> Bool
isUploadPath path = T.drop 44 path == T.pack storeRefName

buildGraph :: Map Text PathInfo -> Graph
buildGraph infos =
    Graph
        { graphIndex = index
        , graphPaths = V.fromList (Map.keys infos)
        , graphSizes = V.fromList (map pathInfoSize (Map.elems infos))
        , graphFixed = V.fromList (map pathInfoFixed (Map.elems infos))
        , graphReferences = V.fromList (zipWith referencesOf [0 ..] (Map.elems infos))
        }
  where
    index = Map.fromList (zip (Map.keys infos) [0 ..])
    referencesOf self info = IntSet.delete self (IntSet.fromList (mapMaybe (`Map.lookup` index) (pathInfoReferences info)))

closureOf :: Graph -> IntSet -> IntSet
closureOf graph = go IntSet.empty . IntSet.toList
  where
    go seen [] = seen
    go seen (path : rest)
        | IntSet.member path seen = go seen rest
        | otherwise = go (IntSet.insert path seen) (IntSet.toList (graphReferences graph V.! path) ++ rest)

claimFrom :: Graph -> IntSet -> IntSet -> IntMap Owner -> Int -> IntMap Owner
claimFrom graph sources outputs start source = go start [source]
  where
    go owners [] = owners
    go owners (path : rest) = case IntMap.lookup path owners of
        Nothing -> go (IntMap.insert path (OwnedBy source) owners) (children path ++ rest)
        Just (OwnedBy owner)
            | owner == source -> go owners rest
            | otherwise -> go (IntMap.insert path Shared owners) (children path ++ rest)
        Just Shared -> go owners rest
    children path = IntSet.toList (IntSet.filter enter (graphReferences graph V.! path))
    enter path
        | IntSet.notMember path sources = True
        | IntSet.member source outputs && IntSet.member path outputs = True
        | otherwise = False

bytesOf :: Graph -> IntSet -> Integer
bytesOf graph = IntSet.foldl' (\total path -> total + graphSizes graph V.! path) 0
