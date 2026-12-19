{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | The version string @hh200 --version@ prints: the package version plus the
-- git commit the binary was built from, so a bug report names the exact build.
--
-- The commit is read at compile time (gitrev runs @git@ in a Template Haskell
-- splice and recompiles this module when HEAD moves). A build outside a git
-- checkout, such as one from a source tarball, prints the package version alone.
module Hh200.Version
    ( versionString
    , packageVersion
    , renderVersion
    , BuildCommit (..)
    , buildCommit
    , shortHashLength
    ) where

import           Data.Version (Version, showVersion)
import           Development.GitRev (gitDirty, gitHash)
import qualified Paths_hh200 (version)

-- | The commit a binary was built from.
data BuildCommit = BuildCommit
    { commitHash  :: String   -- ^ full hash
    , commitDirty :: Bool     -- ^ built with uncommitted changes
    } deriving (Eq, Show)

-- | Abbreviated hash length. Release tooling uses the same length
-- (@git rev-parse --short=12@), so @hh200 --version@ and the nightly package
-- version show the same string.
shortHashLength :: Int
shortHashLength = 12

buildCommit :: Maybe BuildCommit
buildCommit = fromGitRev $(gitHash) $(gitDirty)

-- | gitrev yields @"UNKNOWN"@ when there's no git checkout to read. (A function
-- rather than a @case@ on the splice, whose literal makes one branch dead code.)
fromGitRev :: String -> Bool -> Maybe BuildCommit
fromGitRev "UNKNOWN" _ = Nothing
fromGitRev h dirty     = Just (BuildCommit h dirty)

-- | @0.0.1 (caf194b18f3a)@, @0.0.1 (caf194b18f3a, dirty)@, or @0.0.1@ without a commit.
renderVersion :: Version -> Maybe BuildCommit -> String
renderVersion v Nothing = showVersion v
renderVersion v (Just (BuildCommit h dirty)) =
    showVersion v ++ " (" ++ take shortHashLength h ++ (if dirty then ", dirty" else "") ++ ")"

packageVersion :: Version
packageVersion = Paths_hh200.version

versionString :: String
versionString = renderVersion packageVersion buildCommit
