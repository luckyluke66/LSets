-- | Core functionality for fuzzy sets.
--
-- This namespace groups together concrete set types, set operations, membership
-- functions, cardinality measures, and graded set properties.
module Fuzzy.Sets (
    module FuzzySet,
    module Fuzzy.Sets.LSet,
    module Fuzzy.Sets.MembershipFunctions,
    module Fuzzy.Sets.Cardinality,
    module Fuzzy.Sets.FuzzyCardinality,
    module Fuzzy.Sets.Properties
) where

import FuzzySet
import Fuzzy.Sets.LSet hiding (FuzzySet)
import Fuzzy.Sets.MembershipFunctions
import Fuzzy.Sets.Cardinality
import Fuzzy.Sets.FuzzyCardinality
import Fuzzy.Sets.Properties
