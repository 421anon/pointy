{-# LANGUAGE OverloadedStrings #-}

-- | Compatibility adapters for evaluating and normalizing historical user
-- repository revisions whose Nix/JSON schemas predate current backend and
-- frontend expectations.
module Compat (
    -- * Pre-#pointy / #trotter and split-root flake outputs
    renderLegacyFlakeInstallableLookupNix,

    -- * Legacy Slurm step requirements & RAM defaults
    LegacyStepRequirements (..),
    defaultStepRequirementsForLegacyKind,
    legacyStepKindNixExpr,
    clampZeroSlurmRamToMinimum,

    -- * Legacy step dependency graphs & reviews
    legacyInputGraphStepClosureNixExpr,
    legacyStepReviewDefNixExpr,

    -- * Legacy steps-format projects (missing children / preset / templates)
    legacyStepsEntries,
    normalizeLegacyStepsProjects,
    normalizeLegacyStepsProject,
) where

import Data.Aeson (Object, Value (..), object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.List (sortOn)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import Text.Read (readMaybe)

-- | Render Nix bindings that resolve @#pointy@ flake installables with two
-- backwards-compatibility rules:
--
--   1. Root @#pointy@ merges @packages.<system>.pointy@ and top-level @pointy@
--      so split-root flakes (where steps live in one output and projects in the
--      other) expose both together.
--   2. Missing @#pointy@ root or @#pointy.*@ sub-attributes fall back to
--      @#trotter@ / @#trotter.*@ for pre-rename repositories.
renderLegacyFlakeInstallableLookupNix :: ([String] -> String) -> [String] -> String
renderLegacyFlakeInstallableLookupNix renderNixStringList segments =
    mergeRootDef ++ lookupBinding
  where
    mergeRootDef =
        "mergeRoot = rootKey: let top = resolvePath [ rootKey ] flake; pkgs = resolvePath [ rootKey ] pkgSet; mergedTop = if top ? value && pkgs ? value && builtins.isAttrs top.value && builtins.isAttrs pkgs.value then { value = pkgs.value // top.value; } else if top ? value then top else pkgs; in if mergedTop ? value then mergedTop else resolvePath [ rootKey ] legacySet; "
    lookupBinding = case segments of
        ["pointy"] ->
            "found = let primary = mergeRoot \"pointy\"; in if primary ? value then primary else mergeRoot \"trotter\"; "
        "pointy" : rest ->
            "found = let primary = firstMatch "
                ++ renderNixStringList segments
                ++ "; in if primary ? value then primary else firstMatch "
                ++ renderNixStringList ("trotter" : rest)
                ++ "; "
        _ ->
            "found = firstMatch "
                ++ renderNixStringList segments
                ++ "; "

-- | Fallback Slurm resource specification for legacy steps that do not define
-- @step.requirements@.
data LegacyStepRequirements = LegacyStepRequirements
    { legacyReqRam :: Text
    , legacyReqCpu :: Int
    , legacyReqIor :: Text
    , legacyReqIow :: Text
    }
    deriving (Eq, Show)

-- | Default Slurm resource allocation inferred from template kind when a
-- historical step omits @.requirements@.
defaultStepRequirementsForLegacyKind :: Text -> LegacyStepRequirements
defaultStepRequirementsForLegacyKind kind =
    case lookup kind defaultStepRequirementsByKind of
        Just requirements -> requirements
        Nothing -> LegacyStepRequirements{legacyReqRam = "8G", legacyReqCpu = 4, legacyReqIor = "0", legacyReqIow = "0"}

defaultStepRequirementsByKind :: [(Text, LegacyStepRequirements)]
defaultStepRequirementsByKind =
    [ ("alignment", LegacyStepRequirements{legacyReqRam = "32G", legacyReqCpu = 30, legacyReqIor = "0", legacyReqIow = "0"})
    , ("alignmentCustomIndex", LegacyStepRequirements{legacyReqRam = "32G", legacyReqCpu = 30, legacyReqIor = "0", legacyReqIow = "0"})
    , ("fastqc", LegacyStepRequirements{legacyReqRam = "4G", legacyReqCpu = 30, legacyReqIor = "0", legacyReqIow = "0"})
    , ("duckdb", LegacyStepRequirements{legacyReqRam = "48G", legacyReqCpu = 4, legacyReqIor = "0", legacyReqIow = "0"})
    ]

-- | Nix lambda extracting a legacy step's template kind from @s.def.type@ or
-- falling back to attribute names inside @s.config.pointy@ / @s.config.trotter@.
legacyStepKindNixExpr :: String
legacyStepKindNixExpr =
    "s: let cfg = s.config.pointy or s.config.trotter or { }; ks = builtins.attrNames cfg; in s.def.type or (if ks == [ ] then \"\" else builtins.head ks)"

-- | Clamp legacy @"0"@ RAM specifications (interpreted by Slurm as full node
-- memory allocation) to @"1G"@ so jobs remain submittable.
clampZeroSlurmRamToMinimum :: Text -> Text
clampZeroSlurmRamToMinimum rawRam
    | T.strip rawRam == "0" = "1G"
    | otherwise = rawRam

-- | Build the upstream dependency closure Nix expression for @#pointy@, falling
-- back through split-root @pointy.stepDefs@, top-level @pointy.dependencies@,
-- and direct step references when historical steps omit @step.dependencies@ or
-- @step.def@.
legacyInputGraphStepClosureNixExpr :: [String] -> Int -> String
legacyInputGraphStepClosureNixExpr stepInputsNixDefs root =
    unlines $
        [ "pointy:"
        , "let"
        , "  steps = pointy.steps;"
        , "  stepDefs = pointy.stepDefs or { };"
        , "  stepDeps = pointy.dependencies or { };"
        ]
            ++ stepInputsNixDefs
            ++ [ "  inputsOf = id:"
               , "    let"
               , "      def = steps.${id}.def or stepDefs.${id} or { };"
               , "      refs = stepRefsOf (def.args or { });"
               , "      upstream ="
               , "        if steps.${id} ? dependencies then steps.${id}.dependencies"
               , "        else if stepDeps ? ${id} then map toString stepDeps.${id}"
               , "        else builtins.filter (ref: steps ? ${ref}) refs;"
               , "    in builtins.filter (ref: builtins.elem ref upstream) refs;"
               , "  closure = builtins.genericClosure {"
               , "    startSet = [ { key = \"" ++ show root ++ "\"; } ];"
               , "    operator = entry: map (id: { key = id; }) (inputsOf entry.key);"
               , "  };"
               , "in map (entry: [ (builtins.fromJSON entry.key) (map builtins.fromJSON (inputsOf entry.key)) ]) closure"
               ]

-- | Nix expression extracting step review metadata while tolerating legacy
-- steps whose Nix representation omits @.def@.
legacyStepReviewDefNixExpr :: String
legacyStepReviewDefNixExpr =
    "if builtins.hasAttr name steps then [ (let step = steps.${name}.def or {}; in if (step.reviewedRevision or null) != null then { inherit (step) reviewedRevision; reviewedBy = step.reviewedBy or \"\"; reviewComments = step.reviewComments or \"\"; } else null) ] else []"

-- | Detect a pre-@children@ project attribute set that still stores its step
-- entries in @steps@.
legacyStepsEntries :: Value -> Maybe (Object, V.Vector Value)
legacyStepsEntries (Object fields)
    | not (KeyMap.member "children" fields)
    , Just (Array steps) <- KeyMap.lookup "steps" fields =
        Just (fields, steps)
legacyStepsEntries _ = Nothing

-- | Normalize a whole @#pointy.projects@ attribute set if any project uses the
-- legacy @steps@ schema, synthesizing root project @"0"@ when absent.
normalizeLegacyStepsProjects :: Value -> Value
normalizeLegacyStepsProjects (Object projects)
    | any (isJust . legacyStepsEntries) projects = Object (withRoot (KeyMap.map normalizeLegacyStepsProject projects))
  where
    withRoot normalized
        | KeyMap.member "0" projects = normalized
        | otherwise = KeyMap.insert "0" (synthesizeLegacyRootProject projects) normalized
normalizeLegacyStepsProjects projects = projects

-- | Normalize one legacy @steps@-format project into the current @children@
-- schema, ensuring at least one of @preset@ or @templates@ is non-null by
-- defaulting @templates@ to @[]@ when neither field was defined.
normalizeLegacyStepsProject :: Value -> Value
normalizeLegacyStepsProject project = case legacyStepsEntries project of
    Just (fields, steps) ->
        Object $
            ensureProjectTemplateSource $
                KeyMap.insert "children" (Array (V.map convertLegacyStepEntry steps)) (foldr KeyMap.delete fields ["steps", "hidden", "sortKey"])
    Nothing -> project
  where
    ensureProjectTemplateSource obj
        | not hasPreset && not hasTemplates =
            KeyMap.insert "preset" Null (KeyMap.insert "templates" (Array V.empty) obj)
        | otherwise =
            insertDefault "preset" Null (insertDefault "templates" Null obj)
      where
        hasValue key = case KeyMap.lookup key obj of
            Just value -> value /= Null
            Nothing -> False
        hasPreset = hasValue "preset"
        hasTemplates = hasValue "templates"
    insertDefault key value obj =
        if KeyMap.member key obj then obj else KeyMap.insert key value obj

convertLegacyStepEntry :: Value -> Value
convertLegacyStepEntry step = object ["step" .= withStepId step]
  where
    withStepId (Object entry)
        | Just (Object def) <- KeyMap.lookup "def" entry
        , Just stepId <- KeyMap.lookup "id" def =
            Object (KeyMap.insert "id" stepId entry)
    withStepId entry = entry

synthesizeLegacyRootProject :: Object -> Value
synthesizeLegacyRootProject projects =
    object
        [ "id" .= (0 :: Int)
        , "name" .= ("Home" :: Text)
        , "preset" .= Null
        , "templates" .= ([] :: [Text])
        , "validationErrors" .= ([] :: [Text])
        , "children" .= map rootEntry (sortOn fst [(projectId, project) | (key, project) <- KeyMap.toList projects, Just projectId <- [readMaybe (Key.toString key)]])
        ]
  where
    rootEntry (projectId, project) =
        object ["project" .= object ["id" .= (projectId :: Int), "hidden" .= former "hidden" (Bool False) project, "sortKey" .= former "sortKey" Null project]]
    former key fallback (Object fields) = fromMaybe fallback (KeyMap.lookup key fields)
    former _ fallback _ = fallback
