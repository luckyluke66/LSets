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
