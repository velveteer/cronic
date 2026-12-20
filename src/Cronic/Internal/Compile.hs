-- | Parsing, validating and reifying a cron expression, and the constraints
-- that carry the outcome.
--
-- A failure holds the smallest thing that describes it, either symparsec's own
-- message or a 'CronErr', so deciding validity never builds an 'ErrorMessage'.
--
-- This is an internal module. Its API may change in any release, without
-- the major version bump the PVP would otherwise call for.
module Cronic.Internal.Compile
  ( type CronResult (..)
  , type CronFail (..)
  , type ParseCron
  , type SchedOf
  , type ReifyResult (..)
  , reifyCron
  , type ValidCron
  , type IsValidCron
  ) where

import Data.Kind (type Constraint)
import GHC.TypeError
  ( unsatisfiable
  , type ErrorMessage (..)
  , type TypeError
  , type Unsatisfiable
  )
import GHC.TypeLits (type Symbol)
import Symparsec.Run (type Run)
import System.Cron.Types (CronSchedule)

import Cronic.Internal.Error (type Header, type RenderErr)
import Cronic.Internal.Parser (type PSched)
import Cronic.Internal.Reify (type ReifySched (..))
import Cronic.Internal.Validate (type CheckSched, type CronErr)
import Cronic.Schedule

-- | Why a cron expression was rejected.
type data CronFail
  = -- | The grammar rejected it, with symparsec's message.
    FParse ErrorMessage
  | -- | It parsed, but a field is out of bounds.
    FFld CronErr

-- | What compiling a cron expression came to.
type data CronResult
  = -- | Parsed and within bounds.
    Ok Sched
  | Bad CronFail

-- | Parse and validate a cron expression at the type level.
type ParseCron :: Symbol -> CronResult
type ParseCron str = ParseCronEnd (Run PSched str)

type ParseCronEnd :: Either ErrorMessage (Sched, Symbol) -> CronResult
type family ParseCronEnd r where
  ParseCronEnd (Left e) = Bad (FParse e)
  -- 'Eof' guarantees the remainder is ""
  ParseCronEnd (Right '(sch, _rem)) = ParseCronValid sch (CheckSched sch)

type ParseCronValid :: Sched -> Maybe CronErr -> CronResult
type family ParseCronValid sch me where
  ParseCronValid sch Nothing = Ok sch
  ParseCronValid _ (Just e) = Bad (FFld e)

-- | The whole diagnostic for a rejected expression.
type ErrOf :: Symbol -> CronResult -> ErrorMessage
type family ErrOf str r where
  ErrOf str (Bad f) = Header str :$$: FailMsg f

type FailMsg :: CronFail -> ErrorMessage
type family FailMsg f where
  FailMsg (FParse e) = e
  FailMsg (FFld e) = RenderErr e

type SchedOf' :: Symbol -> CronResult -> Sched
type family SchedOf' str r where
  SchedOf' _ (Ok sch) = sch
  SchedOf' str r = TypeError (ErrOf str r)

-- | Reify a compiled expression, or fail to compile with its message.
type ReifyResult :: Symbol -> CronResult -> Constraint
class ReifyResult str r where
  reifyResult :: CronSchedule

instance (ReifySched sch) => ReifyResult str (Ok sch) where
  reifyResult = reifySched @sch

instance (Unsatisfiable (ErrOf str (Bad f))) => ReifyResult str (Bad f) where
  reifyResult = unsatisfiable

-- | The constraint discharged by 'Cronic.cron'.
type ValidCron :: Symbol -> Constraint
type ValidCron str = ReifyResult str (ParseCron str)

-- | Compile a cron expression down to its value.
reifyCron :: forall (str :: Symbol). (ValidCron str) => CronSchedule
reifyCron = reifyResult @str @(ParseCron str)

-- | The type-level AST of a valid cron expression.
--
-- GHC never reduces a type family in an index position, so
-- @Cron ('SchedOf' "0 25 * * *")@ compiles and the 25 goes unreported. Add
-- 'ValidCron' on the same expression to check it.
--
-- @SchedOf'@ is internal. It returns the schedule on success and raises the
-- expression's 'TypeError' otherwise.
type SchedOf :: Symbol -> Sched
type SchedOf str = SchedOf' str (ParseCron str)

-- | Whether a cron expression is valid, without rejecting the program if it
-- is not. Reaches no part of "Cronic.Internal.Error".
--
-- @IsOk@ is internal. It is 'True' for a successful parse.
type IsValidCron :: Symbol -> Bool
type IsValidCron str = IsOk (ParseCron str)

type IsOk :: CronResult -> Bool
type family IsOk r where
  IsOk (Ok _) = True
  IsOk (Bad _) = False
