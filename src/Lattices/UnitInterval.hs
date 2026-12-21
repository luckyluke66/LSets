{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- | The closed real unit interval used as the base carrier for truth values.
module Lattices.UnitInterval(
    UnitInterval(..),
    UnitIntervalError(..),
    mkUnitInterval,
    mkUnitIntervalChecked
) where

import Lattices.ResiduatedLattice

-- | Truth degrees intended to lie in the closed interval @[0, 1]@.
-- The raw constructor and numeric instances permit unchecked values.
-- Use 'mkUnitIntervalChecked' to validate external inputs.
newtype UnitInterval = UnitInterval Double
    deriving (Eq, Ord, Num, Real, RealFrac, Fractional)

instance BoundedLattice UnitInterval where
    (/\) = min
    (\/) = max
    top = 1
    bot = 0
    mkLattice = mkUnitInterval

instance Show UnitInterval where
    show (UnitInterval x) = show x

-- | Smart constructor that clamps values into the interval @[0, 1]@.
mkUnitInterval :: Double -> UnitInterval
mkUnitInterval x = UnitInterval $ max 0 $ min x 1

-- | Why a value could not be converted into a unit-interval degree.
data UnitIntervalError
    = NonFiniteDegree -- ^ NaN or either infinity.
    | DegreeOutOfRange -- ^ A finite value outside @[0, 1]@.
    deriving (Eq, Show)

-- | Accept finite degrees in @[0, 1]@, including both endpoints.
mkUnitIntervalChecked :: Double -> Either UnitIntervalError UnitInterval
mkUnitIntervalChecked x
    | isNaN x || isInfinite x = Left NonFiniteDegree
    | x < 0 || x > 1 = Left DegreeOutOfRange
    | otherwise = Right (UnitInterval x)
