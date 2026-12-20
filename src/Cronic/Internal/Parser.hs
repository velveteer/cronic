-- | Type-level cron parser, replicating @System.Cron.Parser.cronSchedule@.
--
-- Inverted ranges (@5-3@) and zero steppings (@*\/0@) are accepted here and
-- rejected in "Cronic.Internal.Validate".
--
-- This is an internal module. Its API may change in any release, without
-- the major version bump the PVP would otherwise call for.
module Cronic.Internal.Parser
  ( type PSched
  ) where

import Data.Type.Bool (type If)
import DeFun.Core (type Con1)
import DeFun.List (type Reverse)
import Symparsec.Parser.Applicative (type (<*), type (<*>))
import Symparsec.Parser.Common
import Symparsec.Parser.Eof (type Eof)
import Symparsec.Parser.Functor (type (<$>))
import Symparsec.Parser.Literal (type Literal)
import Symparsec.Parser.Monad (type (>>=))
import Symparsec.Parser.Natural (type NatBaseWhile)
import Symparsec.Parser.Natural.Digits (type ParseDigitDecSym)
import Symparsec.Parser.Take (type Take)
import Symparsec.Parser.TakeRest (type TakeRest)
import Symparsec.Parser.While.Predicates (type IsDecDigit)

import Cronic.Internal.Symbol (type ToLower)
import Cronic.Internal.TypeLevel (type Con5)
import Cronic.Schedule

-- | @cron@'s @parseInt@: a decimal 'Natural' terminated by the first non-digit,
-- and @supportParser NoString@, the number in the minute, hour and day-of-month
-- fields.
type PInt :: PParser Natural
type PInt = NatBaseWhile 10 ParseDigitDecSym

-- | @supportParser MonthString@.
type PNumMonth :: PParser Natural
type PNumMonth = PNamedNum MonthNumSym

-- | @supportParser DayString@.
type PNumDay :: PParser Natural
type PNumDay = PNamedNum DayNumSym

-- | A number, or the three-letter name of one, chosen on the first character.
-- @supportParser@ uses @\<|\>@, which would keep only 'PInt's error.
type PNamedNum :: (Symbol ~> PParser Natural) -> PParser Natural
data PNamedNum nameSym s

type instance App (PNamedNum nameSym) s = PNamedNum' nameSym s (UnconsState s)

type PNamedNum'
  :: (Symbol ~> PParser Natural) -> PState -> (Maybe Char, PState) -> PReply Natural
type family PNamedNum' nameSym sPrev ms where
  PNamedNum' nameSym sPrev '(Just ch, _s) = PickNum nameSym ch @@ sPrev
  PNamedNum' _nameSym sPrev '(Nothing, _s) = PInt @@ sPrev

type PickNum :: (Symbol ~> PParser Natural) -> Char -> PParser Natural
type PickNum nameSym ch = If (IsDecDigit ch) PInt (Take 3 >>= nameSym)

-- | Succeed with a table hit, or fail with @err@.
type PFromLookup :: Symbol -> Maybe a -> PParser a
data PFromLookup err mx s

type instance App (PFromLookup err mx) s = PFromLookup' err mx s

type PFromLookup' :: Symbol -> Maybe a -> PState -> PReply a
type family PFromLookup' err mx s where
  PFromLookup' _err (Just x) s = 'Reply (OK x) s
  PFromLookup' err Nothing s = 'Reply (Err (Error1 err)) s

type MonthNumSym :: Symbol ~> PParser Natural
data MonthNumSym str
type instance
  App MonthNumSym str =
    PFromLookup
      "expected a month name (jan-dec) or a number"
      (MonthNum (ToLower str))

type DayNumSym :: Symbol ~> PParser Natural
data DayNumSym str
type instance
  App DayNumSym str =
    PFromLookup
      "expected a day name (mon-sun) or a number"
      (DayNum (ToLower str))

type MonthNum :: Symbol -> Maybe Natural
type family MonthNum str where
  MonthNum "jan" = Just 1
  MonthNum "feb" = Just 2
  MonthNum "mar" = Just 3
  MonthNum "apr" = Just 4
  MonthNum "may" = Just 5
  MonthNum "jun" = Just 6
  MonthNum "jul" = Just 7
  MonthNum "aug" = Just 8
  MonthNum "sep" = Just 9
  MonthNum "oct" = Just 10
  MonthNum "nov" = Just 11
  MonthNum "dec" = Just 12
  MonthNum _ = Nothing

type DayNum :: Symbol -> Maybe Natural
type family DayNum str where
  DayNum "mon" = Just 1
  DayNum "tue" = Just 2
  DayNum "wed" = Just 3
  DayNum "thu" = Just 4
  DayNum "fri" = Just 5
  DayNum "sat" = Just 6
  DayNum "sun" = Just 7
  DayNum _ = Nothing

-- | @baseFieldP@: @starP \<|\> rangeP \<|\> specificP@, decided on the leading
-- @*@. A range and a specific field are told apart on the character after the
-- number, so a number is parsed once either way.
type PBase :: PParser Natural -> PParser Base
data PBase num s

type instance App (PBase num) s = PBase' num s (UnconsState s)

type PBase' :: PParser Natural -> PState -> (Maybe Char, PState) -> PReply Base
type family PBase' num sPrev ms where
  PBase' _num _sPrev '(Just '*', s) = 'Reply (OK Star) s
  PBase' num sPrev _ms = (num >>= PBaseTailSym num) @@ sPrev

type PBaseTailSym :: PParser Natural -> (Natural ~> PParser Base)
data PBaseTailSym num n
type instance App (PBaseTailSym num) n = PBaseTail num n

type PBaseTail :: PParser Natural -> Natural -> PParser Base
data PBaseTail num n s
type instance App (PBaseTail num n) s = PBaseTail' num n s (UnconsState s)

type PBaseTail'
  :: PParser Natural -> Natural -> PState -> (Maybe Char, PState) -> PReply Base
type family PBaseTail' num n sPrev ms where
  PBaseTail' num n _sPrev '(Just '-', s) = (Con1 (Range n) <$> num) @@ s
  -- Anything else ends the term, and is the next parser's to consume.
  PBaseTail' _num n sPrev _ms = 'Reply (OK (Exactly n)) sPrev

-- | @cronFieldP@: @stepP \<|\> listP \<|\> fieldP@, decided by the character
-- following the base field.
type PFld :: PParser Natural -> PParser Fld
type PFld num = PBase num >>= PFldTailSym num

type PFldTailSym :: PParser Natural -> (Base ~> PParser Fld)
data PFldTailSym num b
type instance App (PFldTailSym num) b = PFldTail num b

type PFldTail :: PParser Natural -> Base -> PParser Fld
data PFldTail num b s
type instance App (PFldTail num b) s = PFldTail' num b s (UnconsState s)

type PFldTail'
  :: PParser Natural -> Base -> PState -> (Maybe Char, PState) -> PReply Fld
type family PFldTail' num b sPrev ms where
  PFldTail' _num b _sPrev '(Just '/', s) = (Con1 (Step b) <$> PInt) @@ s
  PFldTail' num b _sPrev '(Just ',', s) = PListStart num '[b] s
  -- Anything else ends the field, and is the next parser's to consume.
  PFldTail' _num b sPrev _ms = 'Reply (OK (One b)) sPrev

-- | @neListP@: @acc@ holds bases most-recent-first.
type PListStart :: PParser Natural -> [Base] -> PState -> PReply Fld
type PListStart num acc s = PListGot num acc (PBase num @@ s)

type PListGot :: PParser Natural -> [Base] -> PReply Base -> PReply Fld
type family PListGot num acc rep where
  PListGot num acc ('Reply (OK b) s) = PListNext num (b : acc) s (UnconsState s)
  PListGot _ _ ('Reply (Err e) s) = 'Reply (Err e) s

type PListNext
  :: PParser Natural -> [Base] -> PState -> (Maybe Char, PState) -> PReply Fld
type family PListNext num acc sPrev ms where
  PListNext num acc _sPrev '(Just ',', s) = PListStart num acc s
  PListNext _ acc sPrev _ms = PListDone (Reverse acc) sPrev

-- | Reaching here means a comma was consumed and a base parsed on either side
-- of it, so the list in source order has the two elements 'Many' asks for.
type PListDone :: [Base] -> PState -> PReply Fld
type family PListDone bs s where
  PListDone (b1 : b2 : bs) s = 'Reply (OK (Many b1 b2 bs)) s

-- | @classicP@'s separator.
type Sp :: PParser ()
type Sp = Literal " "

-- | @classicP@.
type PClassic :: PParser Sched
type PClassic =
  Con5 MkSched
    <$> (PFld PInt <* Sp)
    <*> (PFld PInt <* Sp)
    <*> (PFld PInt <* Sp)
    <*> (PFld PNumMonth <* Sp)
    <*> PFld PNumDay

-- | @yearlyP \<|\> ... \<|\> hourlyP@, as one lookup on the keyword rather than
-- five literals tried in turn, with the leading @\@@ already consumed. That @\@@
-- is what tells an alias from a classic expression, so a classic one never
-- reaches 'TakeRest'.
type PAliasBody :: PParser Sched
type PAliasBody = TakeRest >>= AliasSchedSym

type AliasSchedSym :: Symbol ~> PParser Sched
data AliasSchedSym str
type instance
  App AliasSchedSym str =
    PFromLookup
      "expected an alias: @yearly, @monthly, @weekly, @daily or @hourly"
      (AliasSched (ToLower str))

type AliasSched :: Symbol -> Maybe Sched
type family AliasSched str where
  AliasSched "yearly" = Just AliasYearly
  AliasSched "monthly" = Just AliasMonthly
  AliasSched "weekly" = Just AliasWeekly
  AliasSched "daily" = Just AliasDaily
  AliasSched "hourly" = Just AliasHourly
  AliasSched _ = Nothing

-- | A field pinned to one value, and a field matching every value.
type At :: Natural -> Fld
type At n = One (Exactly n)

type Any :: Fld
type Any = One Star

type AliasYearly = MkSched (At 0) (At 0) (At 1) (At 1) Any
type AliasMonthly = MkSched (At 0) (At 0) (At 1) Any Any
type AliasWeekly = MkSched (At 0) (At 0) Any Any (At 0)
type AliasDaily = MkSched (At 0) (At 0) Any Any Any
type AliasHourly = MkSched (At 0) Any Any Any Any

-- | @cronScheduleLoose \<* endOfInput@.
type PSched :: PParser Sched
type PSched = PSchedBody <* Eof

-- | @cronScheduleLoose@, on the leading @\@@ rather than an @\<|\>@, which
-- would keep only @PClassic@'s error.
type PSchedBody :: PParser Sched
data PSchedBody s

type instance App PSchedBody s = PSchedBody' s (UnconsState s)

type PSchedBody' :: PState -> (Maybe Char, PState) -> PReply Sched
type family PSchedBody' sPrev ms where
  PSchedBody' _sPrev '(Just '@', s) = PAliasBody @@ s
  PSchedBody' sPrev _ms = PClassic @@ sPrev
