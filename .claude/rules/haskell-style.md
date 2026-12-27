---
paths:
  - "**/*.hs"
---

## Haskell style

Write few symbols that read left to right. The next reader is an
agent that has to change this code. Build from existing operations with known
laws: small parts that compose can be regrouped, reused and tested alone.

`.hlint.yaml` and the GHC warnings hold the rules a tool checks:
`nix run .#kernel-lint` (`olog-lint` for olog) prints each lint hit with a fix.
This file holds what they cannot check. Runners: `haskell.md`, beside it.

### Before you write a function

1. Name its shape: map, fold, choice, first failure, merge.
2. Look for that shape in the table below, then in this repo with `rg`. Does a
   neighbour already do the step in its `where`? Lift it to the top level and
   call it from both. Never write it a second time.
3. Not there: search base and our dependencies by type, with
   `nix run .#hoogle -- "(a -> Maybe b) -> [a] -> [b]"`. It finds one function,
   not a composition, so search one step at a time. Use only this command,
   never hoogle.haskell.org: the site bars bots.
4. Still nothing: write it by hand, small and named.

### Composition

- Chain functions with dots, the value at the end: `f . g . h $ x`, not
  `f (g (h x))`. One pair of brackets, `f (g x)`, is fine.
- As an operand, as in `a <> b`, a chain of three or more gets a name in a
  `where`.
- When the value is the function's own last argument, drop it on both sides:
  `run = f . g . h`. hlint asks for this.
- Chain functions that return an effect with `>=>`, `=<<` or `traverse`.
- Name the argument when it is used twice, or when dropping it needs
  `(f .) . g`, `flip`, `uncurry`, `ap` or `liftA2` over functions. That is a
  puzzle, not composition.
- Name a middle step when the name tells something the types do not.
- One function does one job. Lift a long `case` arm into a named function that
  takes only the values it reads. A flat table of one-line arms stays whole.

### Type classes

- Use the weakest class that does the job: `fmap` when only the value changes,
  `<$>` and `<*>` when no step needs an earlier result, `do` when one does.
  The reader then knows what cannot happen.
- Two values of your type merge into one: write `Semigroup`, and `Monoid` when
  there is an empty one. `foldMap` then works for free.
- All fields already have the instance: derive it `via Generically` (pair 3).
- Test the laws of a hand-written instance as properties: `(a <> b) <> c` is
  `a <> (b <> c)`, and `mempty` changes nothing.
- `<>` on a `Map` keeps the left value of a shared key. To merge the values
  write `Map.unionWith (<>)`.
- Write a new class only when it has two real uses, and laws or one clear
  meaning. Until then write a function.

### Hand-written shape -> existing operation

| You are about to write | Write | From |
|---|---|---|
| `case m of Nothing -> pure (); Just x -> f x` | `traverse_ f m` | Data.Foldable |
| `case m of Nothing -> Nothing; Just x -> f x` | `f =<< m` | Prelude |
| `case m of Nothing -> Nothing; Just x -> Just (f x)` | `f <$> m` | Prelude |
| `case e of Left w -> Left w; Right x -> Right (f x)` | `f <$> e` | Prelude |
| `case bad of [] -> pure (); x : _ -> Left (C x)` | `traverse_ (Left . C) bad`, stops at the first bad one | Data.Foldable |
| `case f x of Just y -> Just y; Nothing -> g x` | `f x <\|> g x` | Control.Applicative |
| recursion to the first `Just` | `asum (map f xs)` | Data.Foldable |
| recursion that stops at the first `Left` | `traverse f xs` | Prelude |
| a loop with a state, where a step can fail | `foldM step start xs` | Control.Monad |
| a loop with a state that also builds a list | `mapAccumL step start xs` | Data.List |
| a list grown from a seed | `unfoldr step seed` | Data.List |
| two passes, one for `Left`, one for `Right` | `partitionEithers (map f xs)` | Data.Either |
| `if null xs then .. else .. last xs` | `unsnoc xs`, or `nonEmpty xs` | Data.List, Data.List.NonEmpty |
| `groupBy` after `sortBy` on one key | `NonEmpty.groupAllWith key xs` | Data.List.NonEmpty |
| `nub xs`, on a type with `Ord` | `nubOrd xs` | Data.Containers.ListUtils |
| a loop of `Map.insertWith` | `Map.fromListWith (flip (<>)) [(key x, [x]) \| x <- xs]`, keeps the order | Data.Map.Strict |
| `Map.fromList [(k, f k) \| k <- Set.toList ks]` | `Map.fromSet f ks` | Data.Map.Strict |
| `Map.filterWithKey (\k _ -> Set.member k ks) m` | `Map.restrictKeys m ks` | Data.Map.Strict |
| `Map.lookup`, then insert or delete that key | `Map.alter change k m` | Data.Map.Strict |
| `Text.pack (show x)` | `tshow x` | State.Show, in a library that depends on `kategory:category` |
| `if c then f x else x` | `applyWhen c f x` | Data.Function |
| `(f x, g x)` for a sort key or a map | `f &&& g`, as in `sortOn (f &&& g)` | Control.Arrow |
| `\a b -> f a == f b` | ``(==) `on` f`` | Data.Function |

`maybe (Left e) Right` and `either (const Nothing) Just` are the house forms.
Add no helper for them. Take `first` and `bimap` from `Data.Bifunctor`.

### Errors

Return `Either` by default: the type says what can fail, and each caller sees
it. Then pick the form that composes best:

| Where you are | Write |
|---|---|
| pure steps, each can fail | `do` in `Either`, or `traverse` and `foldM` |
| effects that return `Either`, two or more in a row | `runExceptT $ do` inside the function; the signature keeps `Either` (pair 2) |
| the failure ends a big part of the program, or `Either` needs a check on every line | the `Error` effect, `throwError` |

- `Error` jumps far up, like an exception: the reader must look for where it
  lands. That is why it comes last.
- In an `ExceptT` block, `ExceptT action` runs an action that returns `Either`,
  `except e` takes a pure `Either` and `lift action` runs one that cannot fail.
  Change an error's type with `first`: `except (first f e)`,
  `ExceptT (first f <$> action)`.
- `ExceptT` comes from `Control.Monad.Trans.Except`. Its library needs
  `transformers` in `build-depends`.
- Keep `bracket`, `finally` and `onException` out of an `ExceptT` block. Its
  `Left` is a plain return, so `onException` never runs for it.
- Never swap `ExceptT` for `Error`, or back, in passing. A transaction or a
  handler around it can tell the two apart.

### Before and after, from the kernel

1. Dots over nested brackets:

```haskell
-- before
endedSessions logs = Map.keysSet (Map.filter snd (Map.unionsWith max (map newest logs)))
tierChoices = Text.intercalate "|" (map tierText (tiers SweepClean))
-- after
endedSessions = Map.keysSet . Map.filter snd . Map.unionsWith max . map newest
tierChoices = Text.intercalate "|" . map tierText . tiers $ SweepClean
```

2. `ExceptT` over a `Left` passed on by hand:

```haskell
-- before
heldOnlyHere options listed safe unreached =
    git (options <> ["status", "--porcelain"] <> listed) >>= \case
        Left why -> pure (Left why)
        Right files
            | not (Text.null files) ->
                pure (Right (Just ("it holds files: " <> firstOf files)))
            | otherwise ->
                git (options <> ["rev-list", "HEAD", "--not"] <> safe) <&> fmap commitsHeld
-- after
heldOnlyHere options listed safe unreached = runExceptT $ do
    files <- run $ ["status", "--porcelain"] <> listed
    if Text.null files
        then commitsHeld <$> run (["rev-list", "HEAD", "--not"] <> safe)
        else pure . Just $ "it holds files: " <> firstOf files
  where
    run = ExceptT . git . (options <>)
```

3. A derived instance over a field-by-field one:

```haskell
-- before
instance Semigroup VerifierNotes where
    VerifierNotes a b <> VerifierNotes c d = VerifierNotes (a <> c) (b <> d)
instance Monoid VerifierNotes where
    mempty = VerifierNotes Set.empty Map.empty
-- after, with {-# LANGUAGE DerivingVia #-}
data VerifierNotes = VerifierNotes {pastCap :: Set FindingId, rejected :: Map VerifierGroup NonBlank}
    deriving stock (Eq, Generic, Show)
    deriving (Semigroup, Monoid) via Generically VerifierNotes
```

4. Too far. Keep the names here:

```haskell
-- good
errorType e = do
    type' <- e .:? "type"
    code <- optionalIn "extensions" "code" e
    pure (ErrorType <$> (type' <|> code))
-- a puzzle, never write this
errorType = liftA2 (liftA2 ((fmap ErrorType .) . (<|>))) (.:? "type") (optionalIn "extensions" "code")
```

### When a plain `case` is right

- The arms do different things. A `case` shows each one.
- The value is our own sum type. Name every constructor, with no `_`, so a new
  one breaks the build here.
- An arm handles, logs or rewords the error instead of passing it on.
- `if c then Just x else Nothing` is clear as it is.
- The operation needs a second look to understand and the `case` does not.

### Before you finish

Read your diff again. Fix each yes, even when the code works:

- Does a neighbour do the same step, also inside its `where`? Lift it and call
  it from both. Editing the neighbour for that is part of your task.
- Did you add a small helper, such as one that gives a type's text? `rg` the
  module that defines the type: it often exports one.
- Did you do arithmetic or a loop by hand on a library's type? Run
  `nix run .#hoogle` with the type of that step, and use what it finds.
- Are there three calls in nested brackets? Use dots, or a name in a `where`.
