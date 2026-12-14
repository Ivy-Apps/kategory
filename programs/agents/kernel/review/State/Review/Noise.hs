{- | Which 'Filter' marks a file of the diff: the base tree's attributes for
it, else the default rules below.

The defaults are Linguist's path-only generated.rb and vendor.yml rules, plus
lockfiles and snapshots it misses, and Go's generated-file header. Lockfiles
and vendored code are filtered, though they pin or hold what builds run: a
repo that reviews one opts it back in with @-linguist-generated@ or
@-linguist-vendored@ in its .gitattributes, as this repo does for flake.lock.
Never a script or allowlist that runs or vets what runs (gradlew, mvnw,
gradle\/wrapper, .yarn\/releases, .pnp.*, .secrets.baseline): no repo would
think to opt one back in. The rules apply to added files too, but the header
rule reads only an added file's header: a PR that prepends a generated-code
line to an existing file must not hide its edits.

Paths match case-sensitively, as git matches them.
-}
module State.Review.Noise (
    AttrState (..),
    Attrs,
    attrs,
    attrState,
    attributeName,
    valueState,
    parseAttributes,
    Header (..),
    classify,
) where

import Data.Char (isDigit)
import Data.List (find, isInfixOf)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import State.Review.Finding (Path, parsePath, pathText)
import State.Review.Skip (Filter (..))

-- | An attribute's state for a path, as gitattributes(5) names them.
data AttrState = Set | Unset | Unspecified
    deriving stock (Eq, Show, Enum, Bounded)

{- | Each 'Filter' attribute's state for one path. Total: a filter it does not
hold is 'Unspecified'.
-}
newtype Attrs = Attrs (Map Filter AttrState)
    deriving stock (Eq, Show)

-- | The attributes these states give, a later state for a filter winning.
attrs :: [(Filter, AttrState)] -> Attrs
attrs = foldl' (\acc (f, state) -> with f state acc) (Attrs Map.empty)

-- | Unspecified is never stored, so two equal sets of states compare equal.
with :: Filter -> AttrState -> Attrs -> Attrs
with f state (Attrs states) = Attrs $ case state of
    Unspecified -> Map.delete f states
    Set -> Map.insert f Set states
    Unset -> Map.insert f Unset states

attrState :: Filter -> Attrs -> AttrState
attrState f (Attrs states) = Map.findWithDefault Unspecified f states

-- | The gitattributes(5) attribute that marks a file with the filter.
attributeName :: Filter -> Text
attributeName = \case
    Generated -> "linguist-generated"
    Vendored -> "linguist-vendored"
    Noise -> "review-noise"

{- | An attribute's state from the value @git check-attr@ prints, as
Linguist's @boolean_attribute@ reads it: any value but these sets it.
-}
valueState :: Text -> AttrState
valueState = \case
    "unset" -> Unset
    "false" -> Unset
    "unspecified" -> Unspecified
    _ -> Set

{- | The attributes of each path from @git check-attr -a -z@: NUL-terminated
path, attribute and value fields. A path it does not name has every attribute
'Unspecified'. An attribute no 'Filter' uses, such as @text@, is ignored, as is
a path 'parsePath' refuses: its file is left out of the review anyway. git
prints @attr=unset@ and @-attr@ alike, so both read as 'Unset'.
-}
parseAttributes :: Text -> Either String (Map Path Attrs)
parseAttributes raw = foldl' add Map.empty <$> triples fields
  where
    -- The NUL that ends the last field leaves an empty field behind it, and
    -- no output splits into that one empty field.
    fields = init (Text.splitOn "\0" raw)
    triples = \case
        [] -> Right []
        path : name : value : rest -> ((path, name, value) :) <$> triples rest
        odd' -> Left ("git check-attr output ends mid-entry: " <> show odd')
    add acc (path, name, value) = case (parsePath path, filterNamed name) of
        (Just p, Just f) -> Map.alter (Just . with f (valueState value) . fromMaybe (attrs [])) p acc
        _ -> acc

filterNamed :: Text -> Maybe Filter
filterNamed name = find ((== name) . attributeName) [minBound .. maxBound]

{- | An added file's leading lines, at most 40. Empty means no header is known,
as for a modified, renamed or copied file, and not only an empty file.
-}
newtype Header = Header [Text]
    deriving stock (Eq, Show)

{- | The first 'Filter', in its order, that the attributes set, or leave
unspecified while its default rule matches. An unset attribute blocks its
default.
-}
classify :: Attrs -> Path -> Header -> Maybe Filter
classify given path header = find marks [minBound .. maxBound]
  where
    marks f = case attrState f given of
        Set -> True
        Unset -> False
        Unspecified -> defaultRule f path header

defaultRule :: Filter -> Path -> Header -> Bool
defaultRule = \case
    Generated -> \path header -> generatedPath (segments path) || goGenerated path header
    Vendored -> \path _ -> vendoredPath (segments path)
    Noise -> \_ _ -> False

-- | A path's directories and its file name, the last segment.
data Segments = Segments [Text] Text

segments :: Path -> Segments
segments path = case Text.breakOnEnd "/" (pathText path) of
    ("", name) -> Segments [] name
    (dirs, name) -> Segments (Text.splitOn "/" (Text.dropEnd 1 dirs)) name

generatedPath :: Segments -> Bool
generatedPath (Segments dirs name) =
    name `elem` lockfiles
        || any (`Text.isSuffixOf` name) [".js.map", ".css.map"]
        || any (`elem` dirs) ["__snapshots__", ".idea", "Pods"]
        || ["Carthage", "Build"] `isInfixOf` dirs
        || (lastDir == Just ".sqlx" && sqlxQuery name)
  where
    lastDir = case reverse dirs of
        dir : _ -> Just dir
        [] -> Nothing

lockfiles :: [Text]
lockfiles =
    [ "package-lock.json"
    , "npm-shrinkwrap.json"
    , "pnpm-lock.yaml"
    , "yarn.lock"
    , "bun.lock"
    , "bun.lockb"
    , "deno.lock"
    , "composer.lock"
    , "Gemfile.lock"
    , "Cargo.lock"
    , "Cargo.toml.orig"
    , "go.sum"
    , "Gopkg.lock"
    , "glide.lock"
    , "poetry.lock"
    , "pdm.lock"
    , "uv.lock"
    , "pixi.lock"
    , "Pipfile.lock"
    , "flake.lock"
    , "MODULE.bazel.lock"
    , "Package.resolved"
    , ".terraform.lock.hcl"
    , "Manifest.toml"
    , "JuliaManifest.toml"
    ]

-- | SQLx's offline query file, @query-<64 lowercase hex>.json@ (Linguist's generated.rb).
sqlxQuery :: Text -> Bool
sqlxQuery name = case Text.stripPrefix "query-" name >>= Text.stripSuffix ".json" of
    Just hash -> Text.length hash == 64 && Text.all lowerHex hash
    Nothing -> False
  where
    lowerHex c = isDigit c || c `elem` ['a' .. 'f']

vendoredPath :: Segments -> Bool
vendoredPath (Segments dirs name) =
    any
        (`elem` dirs)
        [ "node_modules"
        , "bower_components"
        , "vendor"
        , "vendors"
        , "third_party"
        , "third-party"
        ]
        || any (`Text.isSuffixOf` name) [".min.js", ".min.css", "-min.js", "-min.css"]

{- | A Go file that says it is generated, as @go help generate@ states it: a
line @^// Code generated .* DO NOT EDIT\.$@ before the first text that is not
a blank line or a comment. Only @//@ comments are read here.
-}
goGenerated :: Path -> Header -> Bool
goGenerated path (Header headerLines) =
    ".go" `Text.isSuffixOf` pathText path
        && any marker (takeWhile leading (map stripCr headerLines))
  where
    stripCr line = fromMaybe line (Text.stripSuffix "\r" line)
    leading line = Text.null (Text.strip line) || "//" `Text.isPrefixOf` line
    marker line =
        isJust
            (Text.stripPrefix "// Code generated " line >>= Text.stripSuffix " DO NOT EDIT.")
