# LSets
[![Hackage](https://img.shields.io/hackage/v/fuzzySets.svg)](https://hackage.haskell.org/package/fuzzySets)

LSets is a Haskell library for working with fuzzy sets, L-sets, and L-relations.
The package is published on Hackage as `fuzzySets`.

## Quick start

From a checkout, open the library in GHCi:

```sh
cabal repl lib:fuzzySets
```

Paste these lines into GHCi to define a fuzzy set and keep the elements with
membership at least `0.5`:

```haskell
import FuzzySet (alphaCut)
import Fuzzy.Sets.LSet (LSet, fromList)
import Lattices.UnitIntervalStructures.Lukasiewicz (UILukasiewicz)

let warm = fromList [(18, 0.1), (22, 0.6), (26, 1.0)] :: LSet Int UILukasiewicz
alphaCut 0.5 warm
```

The result is `[22,26]`.

To use the library in your own Cabal project, add `fuzzySets` to the
`build-depends` of the component that imports it.

See the [Haddock tutorial](https://hackage.haskell.org/package/fuzzySets/docs/Fuzzy-Tutorial.html)
for examples of set operations, relation composition, and fuzzy control.

## Releasing

1. Update the version in `fuzzySets.cabal` and add a changelog entry in
   `CHANGELOG.md`. Merge those changes into `main`.
2. After CI tests the source tarball, it creates a draft GitHub release for the
   new version and attaches the tested archive.
3. Before publishing your first release, set the `HACKAGE_TOKEN` repository
   secret to a Hackage API token with permission to upload `fuzzySets`.
4. Review the draft and publish it on GitHub. The Hackage workflow uploads the
   attached tarball for regular releases. GitHub prereleases skip the upload.

### Testing with a Hackage candidate

Once the workflow is on the default branch and `HACKAGE_TOKEN` is set, open
**Actions → Publish to Hackage → Run workflow** and select the branch with the
next version in `fuzzySets.cabal`. The manual run tests the unpacked tarball and
uploads it as a Hackage candidate for review.
