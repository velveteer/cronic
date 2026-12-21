-- | Type-level odds and ends with nothing cron-specific about them.
--
-- This is an internal module. Its API may change in any release, without
-- the major version bump the PVP would otherwise call for.
module Cronic.Internal.TypeLevel
  ( type KnownBool (..)
  , type InRange
  ) where

import Data.Kind (type Constraint)
import Data.Type.Bool (type (&&))
import GHC.TypeNats (type Natural, type (<=?))

-- | Whether @n@ lies in the closed interval @[lo, hi]@.
type InRange :: Natural -> Natural -> Natural -> Bool
type InRange lo hi n = (lo <=? n) && (n <=? hi)

-- | A type-level 'Bool' that can be brought down to a value.
type KnownBool :: Bool -> Constraint
class KnownBool b where
  boolVal :: Bool

instance KnownBool True where
  boolVal = True

instance KnownBool False where
  boolVal = False
