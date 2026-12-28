{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

module Main (main) where

import Control.Monad (unless)
import Data.Aeson (Value (..), eitherDecode, object, (.=))
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import Effectful (Eff, IOE, runEff)
import Effectful.Dispatch.Dynamic (interpret)
import Effects (ColdStorage (..), Nix (..))
import Fixture.Document (FixtureDocument (..))
import Interpreters.Fixture (newFixtureState, runFixture)
import OutputAvailability (outputAvailability)
import qualified Released
import System.Environment (setEnv)
import System.Exit (ExitCode (..))
import System.IO.Temp (withSystemTempDirectory)

main :: IO ()
main = withSystemTempDirectory "history-availability" $ \home -> do
    setEnv "HOME" home
    document <- either fail pure (eitherDecode "{}" :: Either String FixtureDocument)
    let local = "/nix/store/local"
        missing = "/nix/store/missing"
        released = "/nix/store/released"
        paths = Set.fromList [local, missing, released]
        visible = document{documentValidPaths = map T.unpack [local, released]}
        expect label expected actual = unless (actual == expected) $ fail (label ++ ": got " ++ show actual)
    standalone <- newFixtureState visible
    expect "standalone can read a retained output" (Map.fromList [(local, "available"), (missing, "unavailable"), (released, "available")])
        =<< runFixture standalone (outputAvailability paths)
    Released.markReleased [T.unpack released]
    expect "another notebook retaining a path does not undo a release" (Map.fromList [(local, "available"), (missing, "unavailable"), (released, "unavailable")])
        =<< runFixture standalone (outputAvailability paths)
    expect "a failed validity query cannot prove absence" (Map.fromList [(local, "unknown"), (missing, "unknown"), (released, "unavailable")])
        =<< runEff (noProvider (unreachable (outputAvailability paths)))
    let file state = object ["files" .= [object ["path" .= String "reads", "size" .= (42 :: Int), "state" .= String state]]]
        cold = Map.fromList [(T.unpack local, file "offloaded"), (T.unpack released, file "offloaded")]
    frozen <- newFixtureState visible{documentColdStorage = Just cold}
    expect "a frozen path remains hidden after release" (Map.fromList [(local, "cold"), (missing, "unavailable"), (released, "unavailable")])
        =<< runFixture frozen (outputAvailability paths)
    broken <- newFixtureState visible{documentColdStorage = Just (Map.singleton (T.unpack local) Null)}
    expect "an unreadable provider status does not mean local" (Map.singleton local "unknown")
        =<< runFixture broken (outputAvailability (Set.singleton local))
    expect "history lookup never reclaims a released output" True =<< Released.isReleased (T.unpack released)

unreachable :: Eff (Nix : es) a -> Eff es a
unreachable = interpret $ \_ -> \case
    RunNixCli _ -> pure (ExitFailure 1, "", "store unavailable")
    _ -> error "unexpected store operation"

noProvider :: Eff '[ColdStorage, IOE] a -> Eff '[IOE] a
noProvider = interpret $ \_ -> \case
    ColdStorageConfigured -> pure False
    _ -> error "unexpected cold storage operation"
