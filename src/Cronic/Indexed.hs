{-# LANGUAGE RequiredTypeArguments #-}

-- | A schedule-indexed 'CronSchedule', so that downstream constraints can
-- inspect the schedule the value came from.
--
-- > everyFiveMin :: Cron (SchedOf "*/5 * * * *")
-- > everyFiveMin = cronI "*/5 * * * *"
module Cronic.Indexed
  ( type Cron (toCronSchedule)
  , cronI
  , unsafeCron

    -- * Re-exports
    -- $reexports
  , type SchedOf
  , type ValidCron
  ) where

import Data.Kind (type Type)
import GHC.TypeLits (type Symbol)
import System.Cron.Types (CronSchedule)

import Cronic (cronOf, type SchedOf, type ValidCron)
import Cronic.Schedule (type Sched (..))

-- $reexports
-- Writing a 'Cron' type takes 'SchedOf', and a combinator over one takes
-- 'ValidCron'. Constraints that inspect the schedule itself match on the AST
-- in "Cronic.Schedule".

-- | A 'CronSchedule' tagged with the schedule it came from.
type Cron :: Sched -> Type
newtype Cron sched = UnsafeCron {toCronSchedule :: CronSchedule}
  deriving (Eq)

-- | Shows the 'CronSchedule' alone, as the index is not a value.
instance Show (Cron sched) where
  showsPrec d = showsPrec d . toCronSchedule

-- Without this 'coerce' would retag any 'Cron' with any schedule. It binds
-- only while 'UnsafeCron' is out of scope, hence 'unsafeCron' instead.
type role Cron nominal

-- | 'Cronic.cron', keeping the parsed schedule in the type.
--
-- Give the binding a @'Cron' ('SchedOf' str)@ signature. Both the constraint and
-- the result mention the parse, and only an annotated binding lets GHC reduce it
-- once. Inferring the type costs around ten times as much to compile.
cronI :: forall (str :: Symbol) -> (ValidCron str) => Cron (SchedOf str)
cronI (type str) = UnsafeCron (cronOf @str)

-- | Tag a 'CronSchedule' with an index decided some other way. Nothing checks
-- the two against each other.
unsafeCron :: CronSchedule -> Cron sched
unsafeCron = UnsafeCron
