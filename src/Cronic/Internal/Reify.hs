-- | Building a 'C.CronSchedule' from the type-level AST.
--
-- Bounds belong to "Cronic.Internal.Validate" and no constraint here stands in
-- for them, so a hand-built 'Sched' fails at run time rather than in the types.
--
-- This is an internal module. Its API may change in any release, without
-- the major version bump the PVP would otherwise call for.
module Cronic.Internal.Reify
  ( type ReifySched (..)
  ) where

import Data.Bits (toIntegralSized)
import Data.Kind (type Constraint)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import GHC.TypeNats (natVal, type KnownNat)
import System.Cron.Types qualified as C

import Cronic.Schedule

orDie :: String -> Maybe a -> a
orDie why = fromMaybe (errorWithoutStackTrace ("cronic: " <> why))

invariant :: String -> Maybe a -> a
invariant what =
  orDie ("internal invariant violated (" <> what <> "). Please report")

-- | Bounded, so an index too wide for 'Int' cannot wrap into a valid schedule.
nat :: forall n. (KnownNat n) => Int
nat = orDie ("schedule index " <> show n <> " does not fit in Int") (toIntegralSized n)
  where
    n = natVal (Proxy @n)

-- | A type-level schedule brought down to @cron@'s value.
type ReifySched :: Sched -> Constraint
class ReifySched s where
  reifySched :: C.CronSchedule

instance
  (ReifyFld dom, ReifyFld dow, ReifyFld h, ReifyFld mi, ReifyFld mo)
  => ReifySched (MkSched mi h dom mo dow)
  where
  reifySched =
    C.CronSchedule
      (invariant "minute" (C.mkMinuteSpec (reifyFld @mi)))
      (invariant "hour" (C.mkHourSpec (reifyFld @h)))
      (invariant "day of month" (C.mkDayOfMonthSpec (reifyFld @dom)))
      (invariant "month" (C.mkMonthSpec (reifyFld @mo)))
      (invariant "day of week" (C.mkDayOfWeekSpec (reifyFld @dow)))

type ReifyFld :: Fld -> Constraint
class ReifyFld f where
  reifyFld :: C.CronField

instance (ReifyBase b) => ReifyFld (One b) where
  reifyFld = C.Field (reifyBase @b)

instance (ReifyBase b1, ReifyBase b2, ReifyBases bs) => ReifyFld (Many b1 b2 bs) where
  reifyFld = C.ListField (reifyBase @b1 :| (reifyBase @b2 : reifyBases @bs))

instance (KnownNat n, ReifyBase b) => ReifyFld (Step b n) where
  reifyFld =
    C.StepField'
      ( invariant
          "stepping"
          (C.mkStepField (reifyBase @b) (nat @n))
      )

type ReifyBase :: Base -> Constraint
class ReifyBase b where
  reifyBase :: C.BaseField

instance ReifyBase Star where
  reifyBase = C.Star

instance (KnownNat n) => ReifyBase (Exactly n) where
  reifyBase =
    C.SpecificField'
      (invariant "specific field" (C.mkSpecificField (nat @n)))

instance (KnownNat beg, KnownNat en) => ReifyBase (Range beg en) where
  reifyBase =
    C.RangeField'
      (invariant "range" (C.mkRangeField (nat @beg) (nat @en)))

type ReifyBases :: [Base] -> Constraint
class ReifyBases bs where
  reifyBases :: [C.BaseField]

instance ReifyBases '[] where
  reifyBases = []

instance (ReifyBase b, ReifyBases bs) => ReifyBases (b : bs) where
  reifyBases = reifyBase @b : reifyBases @bs
