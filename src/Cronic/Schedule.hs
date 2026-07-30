-- | The type-level cron AST. 'Natural's here are unvalidated. Bounds are
-- checked by "Cronic.Internal.Validate".
module Cronic.Schedule
  ( type Base (..)
  , type Fld (..)
  , type Sched (..)
  ) where

import GHC.TypeNats (type Natural)

-- | A single term within a cron field.
type data Base
  = -- | @*@
    Star
  | -- | @5@
    Exactly Natural
  | -- | @1-5@
    Range Natural Natural

-- | One of the five fields of a cron expression.
type data Fld
  = -- | @5@, @*@, @1-5@
    One Base
  | -- | @1,2,3@, the two a list needs, then any rest
    Many Base Base [Base]
  | -- | @*\/5@, @10-40\/5@
    Step Base Natural

-- | Minute, hour, day of month, month, day of week.
type data Sched = MkSched Fld Fld Fld Fld Fld
