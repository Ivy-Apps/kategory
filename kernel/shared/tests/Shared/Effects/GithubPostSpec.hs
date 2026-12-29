{- | What GitHub's double answers to the POSTs that make a commit, a branch, a
PR and a merge, and what its repository holds after each.
-}
module Shared.Effects.GithubPostSpec (spec) where

import Data.Aeson (Value, decodeStrict, object, withObject, (.:), (.=))
import Data.Aeson.Types (Pair, parseMaybe)
import Data.Foldable (for_)
import Data.List (mapAccumL)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Tuple (swap)
import Effectful (runPureEff)
import Effectful.State.Static.Local (runState)
import Hedgehog (cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Shared.Effects.Github (restPost)
import Shared.Github.PrView (PrView (..))
import Shared.Github.PullRequest (PrState (..))
import Shared.Github.Rest (
    ApiPath (..),
    RestResponse (..),
    RestResult (..),
 )
import Shared.Stored.HttpStatus (HttpStatus (statusCode))
import Shared.Stored.MergedTree (TreeId (..))
import Shared.Stored.StepArtifact (Branch (..), Repo (..), Sha (..), shaText)
import Shared.Testlib.Doubles.Github (
    Commit (..),
    Entry (..),
    Fault (..),
    Pull (..),
    Tip (..),
    Tracker (..),
    noTracker,
    openIssue,
    pullsOf,
    runGhScripted,
    tipOf,
 )
import Shared.Testlib.Spelled (responded, text)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Shared.Testlib.Doubles.Github's POSTs" $ do
    describe "git/commits" $ do
        it "makes a commit that is on no branch" $ do
            let (result, after) = post emptyCommit widget

            (statusOf result, (`lookup` after.commits) =<< shaIn result, after.refs)
                `shouldBe` ( Just 201
                           , Just (Commit rootTree [root] "Start the item")
                           , widget.refs
                           )

        it "makes another commit of the same content each time" $ do
            let (first, once) = post emptyCommit widget
                (second, _) = post emptyCommit once

            (shaIn first == shaIn second) `shouldBe` False

        for_
            [ ("a tree", "tree" .= text "0000", "parents" .= [shaText root])
            , ("a parent", "tree" .= treeText rootTree, "parents" .= [text "0000"])
            ]
            $ \(what, tree, parents) ->
                it ("refuses " <> what <> " GitHub does not have") $
                    refuses 422 ("git/commits", [tree, parents, "message" .= text "x"]) widget

    describe "git/refs" $ do
        it "cuts a branch at a commit" $ do
            let (result, after) = post (cut "item" root) widget

            (statusOf result, (.sha) <$> tipOf (Branch "item") after)
                `shouldBe` (Just 201, Just root)

        it "refuses a branch that exists" $
            refuses 422 (cut "lower" root) widget

        it "refuses a commit GitHub does not have" $
            refuses 422 (cut "item" (Sha "0000")) widget

    describe "pulls" $ do
        it "opens a draft PR, numbered after the issues" $ do
            let (result, after) = post (opening "lower" "main") widget

            (statusOf result, pullsOf (Branch "lower") after)
                `shouldBe` (Just 201, [(13, lowerPull)])

        it "opens a new PR of a branch whose last one is closed, shown newest first" $ do
            let closed = lowerPull {state = ClosedPr}

            let (_, after) = post (opening "lower" "main") (withPull closed)

            pullsOf (Branch "lower") after `shouldBe` [(21, lowerPull), (20, closed)]

        it "refuses a second open PR of a branch to the same base" $
            refuses 422 (opening "lower" "main") (withPull lowerPull)

        it "refuses a head with no commit of its own" $
            refuses 422 (opening "main" "lower") widget

        for_ [("head", "none", "main"), ("base", "lower", "none")] $ \(what, from, to) ->
            it ("refuses a " <> what <> " that does not exist") $
                refuses 422 (opening from to) widget

    describe "merges" $ do
        for_
            [ ("a branch", "lower", lower)
            , ("a commit", shaText lower, lower)
            , ("a commit on no branch", shaText loose, loose)
            ]
            $ \(what, name, merged) -> it ("merges " <> what <> " into the tip of its base") $ do
                let (result, after) = post (merging "main" name) widget

                let tip = tipOf (Branch "main") after
                (statusOf result, (.sha) <$> tip, (.commit.parents) <$> tip)
                    `shouldBe` ( Just 201
                               , shaIn result
                               , Just [root, merged]
                               )

        it "answers 204 with no body for a head that is in" $
            post (merging "lower" (shaText root)) widget
                `shouldBe` (responded 204 [] "", widget)

        it "refuses the pair scripted to conflict" $
            refuses 409 (merging "main" "lower") torn

        it "merges another head into the base of that pair" $
            statusOf (fst (post (merging "main" (shaText loose)) torn)) `shouldBe` Just 201

        for_ [("base", "none", "lower"), ("head", "main", "none")] $ \(what, into, from) ->
            it ("finds no " <> what <> " that does not exist") $
                refuses 404 (merging into from) widget

        it
            "has every merged head in: merging them all again is all 204 and changes nothing"
            . hedgehog
            $ do
                merges <-
                    forAll . Gen.list (Range.constant 0 6) $
                        merging
                            <$> Gen.element ["main", "lower"]
                            <*> Gen.element (map shaText [root, lower, loose])
                let mergeAll = mapAccumL (\now merge -> swap (post merge now))

                let (once, _) = mergeAll widget merges
                    (twice, answers) = mergeAll once merges

                cover 50 "a head that was not in" (once /= widget)
                twice === once
                map statusOf answers === (Just 204 <$ merges)

    describe "a scripted fault"
        $ for_
            [ ("a commit", emptyCommit)
            , ("a branch", cut "item" root)
            , ("a PR", opening "lower" "main")
            , ("a merge", merging "main" "lower")
            ]
        $ \(what, request) -> do
            it ("answers in GitHub's place and lands nothing, then is over: " <> what) $ do
                let (result, after) = post request widget {faults = [Just (AnswersWith badGateway)]}

                (result, after) `shouldBe` (badGateway, widget)

            it ("loses the response of what lands: " <> what) $ do
                let (result, after) = post request widget {faults = [Just LandsUnheard]}

                (result, after) `shouldBe` (RestTimeout, snd (post request widget))

            it ("waits for its own request: " <> what) $
                post request widget {faults = [Nothing, Just LandsUnheard]}
                    `shouldBe` ((\t -> t {faults = [Just LandsUnheard]}) <$> post request widget)

-- | GitHub's answer to this POST to the repository, and the repository after.
post :: (Text, [Pair]) -> Tracker -> (RestResult, Tracker)
post (endpoint, payload) tracker =
    runPureEff
        . runState tracker
        . runGhScripted Nothing (PrViewFailed "") (\_ _ -> Nothing)
        $ restPost (ApiPath ("repos/acme/widget/" <> endpoint)) (object payload)

-- | GitHub refuses this POST with this status, and the repository stays as it was.
refuses :: Natural -> (Text, [Pair]) -> Tracker -> IO ()
refuses status request before =
    (statusOf result, after) `shouldBe` (Just status, before)
  where
    (result, after) = post request before

{- | acme/widget with issue 12: @main@ at its root commit, @lower@ one commit
ahead, and a commit whose branch is deleted.
-}
widget :: Tracker
widget =
    noTracker
        { repo = Repo "acme" "widget"
        , entries = Map.singleton 12 (openIssue (Repo "acme" "widget"))
        , refs = [(Branch "main", root), (Branch "lower", lower)]
        , commits =
            [ (root, Commit rootTree [] "Root")
            , (lower, Commit (TreeId "a2") [root] "Lower")
            , (loose, Commit (TreeId "a3") [root] "Loose")
            ]
        }

-- | The repository where @lower@ conflicts with @main@.
torn :: Tracker
torn = widget {conflicts = [(Branch "main", lower)]}

root, lower, loose :: Sha
root = Sha "b1"
lower = Sha "b2"
loose = Sha "b3"

rootTree :: TreeId
rootTree = TreeId "a1"

treeText :: TreeId -> Text
treeText (TreeId tree) = tree

-- | The repository with this PR, number 20.
withPull :: Pull -> Tracker
withPull pull = widget {entries = Map.insert 20 (APullRequest pull) widget.entries}

-- | The PR 'opening' asks for, from @lower@ to @main@.
lowerPull :: Pull
lowerPull =
    Pull
        { state = OpenPr
        , title = "The item"
        , body = Just "Its issues"
        , head = Branch "lower"
        , base = Branch "main"
        , draft = True
        }

emptyCommit :: (Text, [Pair])
emptyCommit =
    ( "git/commits"
    ,
        [ "tree" .= treeText rootTree
        , "parents" .= [shaText root]
        , "message" .= text "Start the item"
        ]
    )

cut :: Text -> Sha -> (Text, [Pair])
cut branch sha = ("git/refs", ["ref" .= ("refs/heads/" <> branch), "sha" .= shaText sha])

opening :: Text -> Text -> (Text, [Pair])
opening from to =
    ( "pulls"
    ,
        [ "title" .= text "The item"
        , "body" .= text "Its issues"
        , "head" .= from
        , "base" .= to
        , "draft" .= True
        ]
    )

merging :: Text -> Text -> (Text, [Pair])
merging into from = ("merges", ["base" .= into, "head" .= from])

badGateway :: RestResult
badGateway = responded 502 [] "{}"

statusOf :: RestResult -> Maybe Natural
statusOf = \case
    Responded response -> Just response.status.statusCode
    RestTimeout -> Nothing
    RestFailed _ -> Nothing

shaIn :: RestResult -> Maybe Sha
shaIn = \case
    Responded response -> Sha <$> (parseMaybe (withObject "commit" (.: "sha")) =<< json response)
    RestTimeout -> Nothing
    RestFailed _ -> Nothing
  where
    json response = decodeStrict response.body :: Maybe Value
