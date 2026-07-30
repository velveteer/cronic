{-# LANGUAGE RequiredTypeArguments #-}

-- | Compile-time validated cron schedules.
--
-- > nightly :: CronSchedule
-- > nightly = cron "0 3 * * *"
--
-- A malformed or out-of-range expression is a type error rather than a runtime
-- failure. The result is @cron@'s own 'CronSchedule', so @scheduleMatches@ and
-- @nextMatch@ work unchanged.
--
-- The check rides on 'ValidCron', which 'cron', 'cronOf' and
-- 'Cronic.Indexed.cronI' carry and 'SchedOf' does not.
module Cronic
  ( cron
  , cronOf
  , isValidCron
  , type KnownBool
  , type ValidCron
  , type IsValidCron
  , type SchedOf
  , parseCronAtRuntime

    -- * Re-exports
  , CronSchedule
  , type Sched (..)
  , type Fld (..)
  , type Base (..)
  ) where

import Data.Text (Text)
import GHC.TypeLits (type Symbol)
import System.Cron.Parser qualified as C
import System.Cron.Types (CronSchedule)

import Cronic.Internal.Compile
  ( reifyCron
  , type IsValidCron
  , type SchedOf
  , type ValidCron
  )
import Cronic.Internal.TypeLevel (boolVal, type KnownBool)
import Cronic.Schedule

-- | A cron expression, checked at compile time.
cron :: forall (str :: Symbol) -> (ValidCron str) => CronSchedule
cron (type str) = cronOf @str

-- | 'cron' for code that prefers visible type application.
cronOf :: forall (str :: Symbol). (ValidCron str) => CronSchedule
cronOf = reifyCron @str

-- | Whether a cron expression is valid, decided at compile time. Unlike
-- 'cron', an invalid expression is 'False' rather than a type error.
isValidCron :: forall (str :: Symbol) -> (KnownBool (IsValidCron str)) => Bool
isValidCron (type str) = boolVal @(IsValidCron str)

-- | For schedules that genuinely arrive at runtime.
parseCronAtRuntime :: Text -> Either String CronSchedule
parseCronAtRuntime = C.parseCronSchedule
