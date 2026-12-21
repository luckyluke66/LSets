# Revision history for fuzzySets

## Unreleased

* Include the README and BSD-3-Clause license in the source distribution.
* Give L-sets a duplicate-free universe in first-occurrence order. Membership outside the universe now returns the lattice bottom, including for function-backed sets and elements removed by `filterU`. To evaluate a membership curve outside the universe, call the original function directly.
* `fromFunction` and the constructor-style `LSet` pattern now require `Eq` for universe elements.
* Add `fromListChecked` to reject duplicate elements, plus `setTnormChecked` and `setResiduumChecked` to reject different universes.
* Add checked membership-degree constructors for the unit interval and all three built-in lattices. They reject NaN, infinities, and finite values outside `[0, 1]`.
* Re-export core set operations from `Fuzzy.Sets`.
* Add `meanOfMaxima` to average the universe values at peak membership.
* Add `BinaryRelation` for fuzzy relations between different types, with generic fuzzy-set operations and typed composition.
* Add `TernaryRelation` with three typed domains, generic fuzzy-set operations, and middle-axis projection to a binary relation.

## 1.1.1 -- 2026-12-08

* Added a README quick start and automated source distribution testing and release workflows.

## 1.0.0 -- 2025-04-17

* First version.

## 1.0.1 -- 2025-05-01
* Changed constrains for dependencies in .cabal file to allow for more flexibility in package versions.

## 1.0.2 -- 2025-03-28
* Added deffuzzification function to the library, allowing users to convert fuzzy sets (Lset Double l) back into numbers. 
* This update is prepared for the next major release, which will include fuzzy control systems, if than rules and more.

## 1.1.0 -- 2025-04-11
* Added new functions for computing cardinality of fuzzy sets.
* Fixed some minor bugs in the implementation of defuzzification functions. 
* Updated documentation.
* Added tutorial modules to get started with the library.
* Added toMatrix and fromMatrix functions to convert between fuzzy sets and matrices.
* Added fuzzification functions to convert crisp values into fuzzy sets.
* Added support for linguistic variables and terms, allowing users to define fuzzy sets based on natural language descriptions.
* Added inference engine for fuzzy control systems, enabling users to create fuzzy rules and evaluate them based on input data.
