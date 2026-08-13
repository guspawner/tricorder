module Tricorder.SourceLookup.GhcPkg
    ( GhcPkg
    , findModule
    , runGhcPkgIO
    , runGhcPkgScripted
    , GhcPkgScript (..)
    ) where

import Atelier.Effects.Process (Process, readProcessSafe)
import Effectful (Effect)
import Effectful.Dispatch.Dynamic (interpret, reinterpret)
import Effectful.State.Static.Shared (evalState, get, put)
import Effectful.TH (makeEffect)

import Data.Text qualified as T

import Tricorder.Module (ModuleName (..), PackageId (..))


data GhcPkg :: Effect where
    FindModule :: ModuleName -> GhcPkg m (Maybe PackageId)


makeEffect ''GhcPkg


runGhcPkgIO :: (Process :> es) => Eff (GhcPkg : es) a -> Eff es a
runGhcPkgIO = interpret \_ -> \case
    FindModule modName -> do
        dbArgs <- storePackageDbArgs
        out <- readProcessSafe "ghc-pkg" (dbArgs <> ["find-module", "--simple-output", toString (unModuleName modName)])
        -- `--simple-output` lists every matching package space-separated on
        -- one line when a module is ambiguous (e.g. registered under two
        -- different unit-id hashes in the store); take the first match.
        pure $ out >>= fmap PackageId . listToMaybe . T.words


-- | Extra @ghc-pkg@ flags so lookups also see packages resolved into the
-- current project's cabal store — regular Hackage dependencies built by
-- @cabal build@\/@cabal repl@ (e.g. @reflex-vty@) — not just the
-- global\/user package DBs @ghc-pkg@ searches by default. GHC boot packages
-- (@containers@, @text@, ...) live in the global DB and are found either way.
--
-- Supplying any explicit @--package-db@ to @ghc-pkg@ drops the implicit
-- @--global --user@ default, so both must be restated alongside it.
--
-- Resolved via @cabal path@, which respects the calling process's working
-- directory (the daemon always runs from the project root) and any
-- project-specific @store-dir@ override. Falls back to the default
-- global\/user search (no extra flags) if @cabal path@ fails or the running
-- cabal is too old to support it.
storePackageDbArgs :: (Process :> es) => Eff es [String]
storePackageDbArgs = do
    out <- readProcessSafe "cabal" ["path", "--output-format=key-value", "--compiler-info"]
    pure $ case out >>= findStorePath of
        Nothing -> []
        Just storePath -> ["--global", "--user", "--package-db=" <> toString storePath <> "/package.db"]
  where
    findStorePath txt =
        listToMaybe
            [ T.strip value
            | line <- T.lines txt
            , let (key, rest) = T.breakOn ":" line
            , not (T.null rest)
            , T.strip key == "compiler-store-path"
            , let value = T.drop 1 rest
            ]


-- | Script element for the test interpreter.
newtype GhcPkgScript
    = -- | Return this value for the next 'findModule' call.
      NextFindModule (Maybe PackageId)


-- | Scripted interpreter for testing. Does not require 'IOE'.
runGhcPkgScripted :: [GhcPkgScript] -> Eff (GhcPkg : es) a -> Eff es a
runGhcPkgScripted script = reinterpret (evalState script) \_ -> \case
    FindModule _ ->
        get >>= \case
            NextFindModule result : rest -> put rest >> pure result
            _ -> error "GhcPkgScripted: expected NextFindModule but queue was empty or mismatched"
