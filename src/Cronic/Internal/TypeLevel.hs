-- | Type-level odds and ends with nothing cron-specific about them.
--
-- This is an internal module. Its API may change in any release, without
-- the major version bump the PVP would otherwise call for.
module Cronic.Internal.TypeLevel
  ( type KnownBool (..)
  , type Con5
  , type InRange
  ) where

import Data.Kind (type Constraint)
import Data.Type.Bool (type (&&))
import DeFun.Core (type App, type Con3, type (~>))
import GHC.TypeNats (type Natural, type (<=?))

-- | defun-core's constructor symbols stop at 'Con3'.
type Con4 :: (a -> b -> c -> d -> e) -> a ~> b ~> c ~> d ~> e
data Con4 con arg

type instance App (Con4 f) arg = Con3 (f arg)

-- | A defunctionalised five-argument constructor, applied one argument at a
-- time.
type Con5 :: (a -> b -> c -> d -> e -> f) -> a ~> b ~> c ~> d ~> e ~> f
data Con5 con arg
type instance App (Con5 f) arg = Con4 (f arg)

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
