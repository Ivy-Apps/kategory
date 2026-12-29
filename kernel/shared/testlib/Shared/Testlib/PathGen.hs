-- | Generators of where a thing lies: artifacts, paths, lines and commits.
module Shared.Testlib.PathGen (
    genArtifact,
    genFileArtifact,
    genAbsPath,
    genUri,
    genPath,
    genLineCounts,
    genLines,
    genCommit,
) where

import Data.List (intercalate)
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Artifact (sha256Of)
import Shared.Stored.Artifact (
    AbsPath,
    Artifact (File),
    FileArtifact (..),
    FileRef (..),
    Size (..),
    Uri,
    absPath,
    parseUri,
 )
import Shared.Stored.Artifact qualified as Registry (Artifact (Url))
import Shared.Stored.LineCounts (LineCounts (..), Lines (..))
import Shared.Stored.StepArtifact (Commit (..))
import Shared.Testlib.ArtifactGen (genSha)
import Shared.Testlib.JsonGen (genIJsonNatural)
import Shared.Testlib.TextGen (genSet)

-- | A file artifact of any kind, or a URL's: its location's kinds only.
genArtifact :: Gen Artifact
genArtifact =
    Gen.choice
        [ File <$> genFileArtifact
        , Registry.Url <$> Gen.enumBounded <*> genUri
        ]

-- | A file as registered: any kind, path, digest and I-JSON size.
genFileArtifact :: Gen FileArtifact
genFileArtifact =
    FileArtifact
        <$> Gen.enumBounded
        <*> ( FileRef
                <$> genAbsPath
                <*> (sha256Of <$> Gen.bytes (Range.linear 0 32))
                <*> (Size <$> genIJsonNatural)
            )

-- | An absolute, normalised path: segments of any character but @/@, none @.@.
genAbsPath :: Gen AbsPath
genAbsPath =
    Gen.mapMaybe
        (absPath . ('/' :) . intercalate "/")
        ( Gen.list
            (Range.linear 0 4)
            ( Gen.filter
                (/= ".")
                (Gen.string (Range.linear 1 10) (Gen.filter (/= '/') Gen.unicode))
            )
        )

-- | An RFC 3986 absolute URI: a scheme, then unreserved and sub-delimiter characters.
genUri :: Gen Uri
genUri =
    Gen.mapMaybe
        parseUri
        ( (\scheme rest -> scheme <> ":" <> rest)
            <$> Gen.element ["https", "http", "ftp", "urn", "mailto"]
            <*> Gen.text (Range.linear 0 20) (Gen.element ("aZ09-._~/?:@!$&'()*+,;=" :: String))
        )

genPath :: Gen FilePath
genPath = Gen.string (Range.linear 1 30) Gen.unicode

genLineCounts :: Gen LineCounts
genLineCounts = LineCounts <$> Gen.integral (Range.linear 0 50) <*> genLines

genLines :: Gen Lines
genLines = Lines <$> count <*> count
  where
    count = Gen.integral (Range.linear 0 5000)

genCommit :: Gen Commit
genCommit = Commit <$> genSha <*> genSet Gen.enumBounded
