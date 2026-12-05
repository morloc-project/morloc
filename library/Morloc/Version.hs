{- |
Module      : Morloc.Version
Description : The morloc version and the cross-repo contract schema versions
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

The schema versions the compiler emits across a process boundary to the
environment manager (mim) are defined HERE, once, and referenced everywhere else,
so a version can never drift between its definition and its use. The manager holds
the matching values in @morloc-deps@ (its @version@ module); the conformance test
guards the two sides against drift.
-}
module Morloc.Version
  ( versionStr
  , envspecVersion
  , langSupportSchemaVersion
  , envVersion
  ) where

import Data.Version (showVersion)
import qualified Paths_morloc (version)
import qualified Morloc.Data.Text as MT

versionStr :: String
versionStr = showVersion Paths_morloc.version

-- | @envspec.json@ @envspec_version@ (integer): the schema version the
-- compiler emits; the manager accepts it and the older versions it can still
-- read. v2 adds the @local@ package source
-- (local filesystem-path dependencies) and makes @source@ a discriminated tag.
-- v3 adds @tools@, the conda packages whose executables a program runs.
envspecVersion :: Int
envspecVersion = 3

-- | @morloc lang-support@ @schema_version@ (semver "MAJOR.MINOR"). A new language
-- or field is a MINOR bump; a breaking change is a MAJOR bump.
langSupportSchemaVersion :: MT.Text
langSupportSchemaVersion = MT.pack "1.1"

-- | The environment-variable contract (model/runtime/env.md) shared with the
-- manager, "MAJOR.MINOR": a new user or ambient variable is a MINOR bump; a
-- rename, removal or change of kind is a MAJOR bump.
envVersion :: MT.Text
envVersion = MT.pack "1.1"
