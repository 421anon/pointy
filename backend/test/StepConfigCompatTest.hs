{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import BuildRunner (StepRequirements (..), defaultStepRequirements, effectiveRam, requirementSlurmArgs)
import Certificates (friendlyEvalError)
import Compat (
    LegacyStepRequirements (..),
    clampZeroSlurmRamToMinimum,
    defaultStepRequirementsForLegacyKind,
    legacyInputGraphStepClosureNixExpr,
    legacyStepKindNixExpr,
    legacyStepReviewDefNixExpr,
    normalizeLegacyStepsProject,
    normalizeLegacyStepsProjects,
 )
import Config (SlurmConfig (..))
import Control.Monad (unless)
import Data.Aeson (Value (..), eitherDecodeStrict', encode, object, (.=))
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as LBS
import Data.List (isInfixOf)
import Data.Maybe (fromMaybe)
import qualified Data.Vector as V
import Data.Text (Text)
import NixEvaluator.NixRepl (renderFlakeInstallableExpression)
import StepConfigCompat (discoverTemplatesObject, normalizeStepConfigBytes, normalizeStepConfigValue)

main :: IO ()
main = do
    testLegacyNormalization
    testV4Passthrough
    testFriendlyEvalError
    testDefaultStepRequirements
    testZeroRamDefaultsTo1G
    testTrotterInstallableFallback
    testLegacyCompatExpressions
    testLegacyProjectTemplateDefaults

testLegacyNormalization :: IO ()
testLegacyNormalization = do
    let legacy =
            object
                [ "script"
                    .= object
                        [ "displayName" .= ("Script" :: String)
                        , "description" .= ("Run a script" :: String)
                        , "sortKey" .= (6 :: Int)
                        , "type"
                            .= object
                                [ "derivation"
                                    .= object
                                        [ "withSrcFiles" .= True
                                        , "args"
                                            .= object
                                                [ "body"
                                                    .= object
                                                        [ "description" .= ("Body" :: String)
                                                        , "displayName" .= ("Script body" :: String)
                                                        , "type" .= object ["string" .= object ["display" .= object ["code" .= object ["language" .= ("shell" :: String)]]]]
                                                        ]
                                                , "nixDeps"
                                                    .= object
                                                        [ "description" .= ("Deps" :: String)
                                                        , "type" .= object ["list" .= object ["string" .= object ["autocomplete" .= ("nixDeps" :: String), "display" .= object []]]]
                                                        ]
                                                , "stepDeps"
                                                    .= object
                                                        [ "description" .= ("Upstream" :: String)
                                                        , "type" .= object ["list" .= object ["step" .= object []]]
                                                        ]
                                                , "mode"
                                                    .= object
                                                        [ "description" .= ("Mode" :: String)
                                                        , "type" .= object ["enum" .= (["fast", "accurate"] :: [String]), "enumDisplayNames" .= object ["fast" .= ("Fast" :: String)]]
                                                        ]
                                                ]
                                        ]
                                ]
                        ]
                , "dataSource"
                    .= object
                        [ "displayName" .= ("Data source" :: String)
                        , "description" .= ("Upload reads" :: String)
                        , "sortKey" .= (2 :: Int)
                        , "type" .= object ["fileUpload" .= object ["allowedExtensions" .= ([".fastq.gz"] :: [String])]]
                        ]
                , "download"
                    .= object
                        [ "displayName" .= ("Download" :: String)
                        , "description" .= ("Fetch URL" :: String)
                        , "sortKey" .= (0 :: Int)
                        , "type" .= object ["download" .= object []]
                        ]
                ]
    normalizedBytes <- either fail pure (normalizeStepConfigBytes (LBS.toStrict (encode legacy)))
    decoded <- either fail pure (eitherDecodeStrict' (LBS.toStrict normalizedBytes))
    assertField "version" (Number 4) decoded
    templates <- either fail pure (discoverTemplatesObject decoded)
    assertKeyKind "script" "derivation" templates
    assertKeyKind "dataSource" "upload" templates
    assertKeyKind "download" "download" templates
    case KM.lookup "script" templates of
        Just (Object scriptObj) -> case KM.lookup "fields" scriptObj of
            Just (Array fields) -> assertBool "script has 4 fields" (V.length fields == 4)
            _ -> fail "script missing fields array"
        _ -> fail "missing script template"

testV4Passthrough :: IO ()
testV4Passthrough = do
    let v4 =
            object
                [ "version" .= (4 :: Int)
                , "templates"
                    .= object
                        [ "download" .= object ["kind" .= ("download" :: String), "fields" .= Array V.empty]
                        ]
                ]
    assertBool "v4 stepConfig passes through unchanged" (normalizeStepConfigValue v4 == v4)

testFriendlyEvalError :: IO ()
testFriendlyEvalError = do
    let raw = "stderr: error: opening file \"/root/src/pointy-lang\": Permission denied"
        msg = friendlyEvalError "Cannot evaluate step configuration at this revision" raw
    assertBool "permission denied path is summarized cleanly" (msg == "Cannot evaluate step configuration at this revision: This revision references an inaccessible local path (/root/src/pointy-lang) and cannot be evaluated on the server.")

testDefaultStepRequirements :: IO ()
testDefaultStepRequirements = do
    assertBool
        "alignment default gives 30 CPUs and 32G RAM"
        (defaultStepRequirements "alignment" == StepRequirements{ram = "32G", cpu = 30, ior = "0", iow = "0"})
    assertBool
        "duckdb default gives 4 CPUs and 48G RAM"
        (defaultStepRequirements "duckdb" == StepRequirements{ram = "48G", cpu = 4, ior = "0", iow = "0"})
    assertBool
        "fastqc default gives 30 CPUs and 4G RAM"
        (defaultStepRequirements "fastqc" == StepRequirements{ram = "4G", cpu = 30, ior = "0", iow = "0"})
    assertBool
        "fallback default gives 4 CPUs and 8G RAM"
        (defaultStepRequirements "script" == StepRequirements{ram = "8G", cpu = 4, ior = "0", iow = "0"})

testZeroRamDefaultsTo1G :: IO ()
testZeroRamDefaultsTo1G = do
    let req = StepRequirements{ram = "0", cpu = 1, ior = "0", iow = "0"}
        slurm = SlurmConfig{slurmPartition = "pointy", slurmAccount = Nothing, slurmTimeLimit = Nothing, slurmExtra = [], slurmEnforcement = "full", slurmMaxRunningBuilds = 64}
        args = requirementSlurmArgs slurm req
    assertBool "effectiveRam maps 0 to 1G" (effectiveRam req == "1G")
    assertBool "slurm args pass --mem=1G instead of --mem=0" ("--mem=1G" `elem` args && not ("--mem=0" `elem` args))
    assertBool "export passes POINTY_REQ_RAM=1G" ("--export=POINTY_REQ_CPU=1,POINTY_REQ_RAM=1G,POINTY_REQ_IOR=0,POINTY_REQ_IOW=0" `elem` args)

testTrotterInstallableFallback :: IO ()
testTrotterInstallableFallback = do
    let rootExpr = renderFlakeInstallableExpression "flake1" "#pointy"
        subExpr = renderFlakeInstallableExpression "flake1" "#pointy.steps.517.outPath"
        otherExpr = renderFlakeInstallableExpression "flake1" "#checks.foo"
    assertBool "root #pointy merges packages and falls back to trotter" ("mergeRoot \"pointy\"" `isInfixOf` rootExpr && "mergeRoot \"trotter\"" `isInfixOf` rootExpr)
    assertBool "subpath falls back from pointy to trotter" ("\"trotter\"" `isInfixOf` subExpr && "\"517\"" `isInfixOf` subExpr)
    assertBool "non-pointy attr preserves original missing error" ("flake output attribute #checks.foo not found" `isInfixOf` otherExpr && not ("\"trotter\"" `isInfixOf` otherExpr))

testLegacyCompatExpressions :: IO ()
testLegacyCompatExpressions = do
    let closureExpr = legacyInputGraphStepClosureNixExpr ["  stepRefsOf = _: [];"] 503
    assertBool
        "Compat kind helper matches BuildRunner defaults"
        (defaultStepRequirementsForLegacyKind "duckdb" == LegacyStepRequirements{legacyReqRam = "48G", legacyReqCpu = 4, legacyReqIor = "0", legacyReqIow = "0"})
    assertBool "clampZeroSlurmRamToMinimum clamps 0 to 1G" (clampZeroSlurmRamToMinimum " 0 " == "1G")
    assertBool "legacyStepKindNixExpr checks pointy and trotter config" ("s.config.trotter" `isInfixOf` legacyStepKindNixExpr)
    assertBool "legacyInputGraphStepClosureNixExpr supports split-root stepDefs and dependencies" ("pointy.stepDefs" `isInfixOf` closureExpr && "pointy.dependencies" `isInfixOf` closureExpr)
    assertBool "legacyStepReviewDefNixExpr tolerates missing .def" (".def or {}" `isInfixOf` legacyStepReviewDefNixExpr)

testLegacyProjectTemplateDefaults :: IO ()
testLegacyProjectTemplateDefaults = do
    let bareLegacy = object ["name" .= ("2025" :: Text), "steps" .= Array V.empty]
        nullLegacy = object ["name" .= ("2025" :: Text), "preset" .= Null, "templates" .= Null, "steps" .= Array V.empty]
        normalizedBare = normalizeLegacyStepsProject bareLegacy
        normalizedNull = normalizeLegacyStepsProject nullLegacy
        normalizedMap = normalizeLegacyStepsProjects (object ["2" .= bareLegacy])
    assertField "preset" Null normalizedBare
    assertField "templates" (Array V.empty) normalizedBare
    assertField "preset" Null normalizedNull
    assertField "templates" (Array V.empty) normalizedNull
    assertField "templates" (Array V.empty) (case normalizedMap of Object obj -> fromMaybe Null (KM.lookup "2" obj); other -> other)

assertField :: AK.Key -> Value -> Value -> IO ()
assertField key expected (Object obj) =
    unless (KM.lookup key obj == Just expected) $
        fail ("Expected field " ++ AK.toString key ++ " = " ++ show expected ++ ", got " ++ show (KM.lookup key obj))
assertField key _ _ = fail ("Expected JSON object for key " ++ AK.toString key)

assertKeyKind :: AK.Key -> Text -> KM.KeyMap Value -> IO ()
assertKeyKind key expected templates = case KM.lookup key templates of
    Just (Object tpl) -> assertField "kind" (String expected) (Object tpl)
    _ -> fail ("Missing template " ++ AK.toString key)

assertBool :: String -> Bool -> IO ()
assertBool label cond = unless cond (fail label)
