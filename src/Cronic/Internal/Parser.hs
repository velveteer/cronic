{-# LANGUAGE NoStarIsType #-}

-- | Type-level cron parser, replicating @System.Cron.Parser.cronSchedule@.
--
-- Inverted ranges (@5-3@) and zero steppings (@*\/0@) are accepted here and
-- rejected in "Cronic.Internal.Validate".
--
-- Every family here is first order. The input travels unconsed, as the
-- @'Maybe' ('Char', 'Symbol')@ that 'UnconsSymbol' returns, alongside the
-- 1-based column of its head.
--
-- This is an internal module. Its API may change in any release, without
-- the major version bump the PVP would otherwise call for.
module Cronic.Internal.Parser
  ( type PSched
  , type ParseErr (..)
  , type Want (..)
  ) where

import GHC.TypeLits
  ( type ConsSymbol
  , type Symbol
  , type UnconsSymbol
  )
import GHC.TypeNats (type Natural, type (*), type (+))

import Cronic.Internal.Symbol (type ToLower, type ToLowerChar)
import Cronic.Internal.Validate (type FldName (..))
import Cronic.Schedule

-- | What a field expected where it found something else.
type data Want
  = -- | Minute, hour, day of month, and every stepping.
    WNum
  | -- | Month, which also takes @jan@ to @dec@.
    WMonth
  | -- | Day of week, which also takes @mon@ to @sun@.
    WDay

-- | Why an expression failed to parse, carrying everything the message needs.
type data ParseErr
  = -- | A field wanted a term at this column.
    PExpect FldName Natural Want
  | -- | A term ended and this character cannot follow it.
    PUnexpected FldName Natural Char
  | -- | The input ended after this many fields.
    PTooFew Natural
  | -- | A space and more input followed the fifth field.
    PTooMany
  | -- | A lone space ended the input at this column.
    PTrailing Natural
  | -- | An @\@@ keyword that names no alias.
    PAlias Symbol

-- | The remaining input, unconsed.
type In = Maybe (Char, Symbol)

-- | A parsed value with the column and input that follow it, or a failure.
type data Res a = Ok a Natural In | Err ParseErr

-- | @cronScheduleLoose \<* endOfInput@. A leading @\@@ selects an alias.
type PSched :: Symbol -> Either ParseErr Sched
type PSched str = PTop str (UnconsSymbol str)

type PTop :: Symbol -> In -> Either ParseErr Sched
type family PTop str s where
  PTop _ ('Just '( '@', kw)) = PAlias' kw (AliasSched (ToLower kw))
  PTop _ s = C1 (PFld Minute WNum 1 s)

type PAlias' :: Symbol -> Maybe Sched -> Either ParseErr Sched
type family PAlias' kw msch where
  PAlias' _ ('Just sch) = 'Right sch
  PAlias' kw 'Nothing = 'Left (PAlias kw)

-- | @classicP@, one family per field so that each result is matched once.
type C1 :: Res Fld -> Either ParseErr Sched
type family C1 r where
  C1 (Ok mi col s) = C2 mi (PNext 1 Minute Hour WNum col s)
  C1 (Err e) = 'Left e

type C2 :: Fld -> Res Fld -> Either ParseErr Sched
type family C2 mi r where
  C2 mi (Ok h col s) = C3 mi h (PNext 2 Hour Dom WNum col s)
  C2 _ (Err e) = 'Left e

type C3 :: Fld -> Fld -> Res Fld -> Either ParseErr Sched
type family C3 mi h r where
  C3 mi h (Ok dom col s) = C4 mi h dom (PNext 3 Dom Month WMonth col s)
  C3 _ _ (Err e) = 'Left e

type C4 :: Fld -> Fld -> Fld -> Res Fld -> Either ParseErr Sched
type family C4 mi h dom r where
  C4 mi h dom (Ok mo col s) = C5 mi h dom mo (PNext 4 Month Dow WDay col s)
  C4 _ _ _ (Err e) = 'Left e

type C5 :: Fld -> Fld -> Fld -> Fld -> Res Fld -> Either ParseErr Sched
type family C5 mi h dom mo r where
  C5 mi h dom mo (Ok dow col s) = PEnd (MkSched mi h dom mo dow) col s
  C5 _ _ _ _ (Err e) = 'Left e

-- | The single space between fields, then the next field. @n@ fields are
-- already parsed and @prev@ is the last of them.
type PNext :: Natural -> FldName -> FldName -> Want -> Natural -> In -> Res Fld
type family PNext n prev nm want col s where
  PNext _ _ nm want col ('Just '( ' ', rest)) = PFld nm want (col + 1) (UnconsSymbol rest)
  PNext n _ _ _ _ 'Nothing = Err (PTooFew n)
  PNext _ prev _ _ col ('Just '(ch, _)) = Err (PUnexpected prev col ch)

-- | @endOfInput@ after the fifth field.
type PEnd :: Sched -> Natural -> In -> Either ParseErr Sched
type family PEnd sch col s where
  PEnd sch _ 'Nothing = 'Right sch
  PEnd _ col ('Just '( ' ', rest)) = 'Left (PEndSpace col (UnconsSymbol rest))
  PEnd _ col ('Just '(ch, _)) = 'Left (PUnexpected Dow col ch)

type PEndSpace :: Natural -> In -> ParseErr
type family PEndSpace col s where
  PEndSpace col 'Nothing = PTrailing col
  PEndSpace _ _ = PTooMany

-- | @cronFieldP@: @stepP \<|\> listP \<|\> fieldP@, decided by the character
-- after the first term.
type PFld :: FldName -> Want -> Natural -> In -> Res Fld
type PFld nm want col s = PFldTail nm want (PBase nm want col s)

type PFldTail :: FldName -> Want -> Res Base -> Res Fld
type family PFldTail nm want r where
  PFldTail nm _ (Ok b col ('Just '( '/', rest))) =
    PStepDone b (PNat nm WNum (col + 1) (UnconsSymbol rest))
  PFldTail nm want (Ok b col ('Just '( ',', rest))) =
    PList nm want '[b] (PBase nm want (col + 1) (UnconsSymbol rest))
  PFldTail _ _ (Ok b col s) = Ok (One b) col s
  PFldTail _ _ (Err e) = Err e

type PStepDone :: Base -> Res Natural -> Res Fld
type family PStepDone b r where
  PStepDone b (Ok n col s) = Ok (Step b n) col s
  PStepDone _ (Err e) = Err e

-- | @neListP@. @acc@ holds the terms most recent first, and always has at
-- least one, so a finished list has the two 'Many' asks for.
type PList :: FldName -> Want -> [Base] -> Res Base -> Res Fld
type family PList nm want acc r where
  PList nm want acc (Ok b col ('Just '( ',', rest))) =
    PList nm want (b : acc) (PBase nm want (col + 1) (UnconsSymbol rest))
  PList _ _ acc (Ok b col s) = Ok (PListDone (Rev (b : acc) '[])) col s
  PList _ _ _ (Err e) = Err e

type PListDone :: [Base] -> Fld
type family PListDone bs where
  PListDone (b1 : b2 : bs) = Many b1 b2 bs

type Rev :: [a] -> [a] -> [a]
type family Rev xs acc where
  Rev '[] acc = acc
  Rev (x : xs) acc = Rev xs (x : acc)

-- | @baseFieldP@: @starP \<|\> rangeP \<|\> specificP@, decided on the
-- leading @*@, then on the character after the number.
type PBase :: FldName -> Want -> Natural -> In -> Res Base
type family PBase nm want col s where
  PBase _ _ col ('Just '( '*', rest)) = Ok Star (col + 1) (UnconsSymbol rest)
  PBase nm want col s = PBaseTail nm want (PNum nm want col s)

type PBaseTail :: FldName -> Want -> Res Natural -> Res Base
type family PBaseTail nm want r where
  PBaseTail nm want (Ok n col ('Just '( '-', rest))) =
    PRangeDone n (PNum nm want (col + 1) (UnconsSymbol rest))
  PBaseTail _ _ (Ok n col s) = Ok (Exactly n) col s
  PBaseTail _ _ (Err e) = Err e

type PRangeDone :: Natural -> Res Natural -> Res Base
type family PRangeDone n r where
  PRangeDone n (Ok m col s) = Ok (Range n m) col s
  PRangeDone _ (Err e) = Err e

-- | @supportParser@: a number, or in the month and day-of-week fields the
-- three-letter name of one, chosen on the first character.
type PNum :: FldName -> Want -> Natural -> In -> Res Natural
type family PNum nm want col s where
  PNum nm WNum col s = PNat nm WNum col s
  PNum nm want col ('Just '(ch, rest)) = PNumOrName nm want col ch rest (DigitVal ch)
  PNum nm want col 'Nothing = Err (PExpect nm col want)

type PNumOrName
  :: FldName -> Want -> Natural -> Char -> Symbol -> Maybe Natural -> Res Natural
type family PNumOrName nm want col ch rest md where
  PNumOrName _ _ col _ rest ('Just d) = PDigits d (col + 1) (UnconsSymbol rest)
  PNumOrName nm want col c1 rest 'Nothing = PName2 nm want col c1 (UnconsSymbol rest)

type PName2 :: FldName -> Want -> Natural -> Char -> In -> Res Natural
type family PName2 nm want col c1 s where
  PName2 nm want col c1 ('Just '(c2, rest)) = PName3 nm want col c1 c2 (UnconsSymbol rest)
  PName2 nm want col _ 'Nothing = Err (PExpect nm col want)

type PName3 :: FldName -> Want -> Natural -> Char -> Char -> In -> Res Natural
type family PName3 nm want col c1 c2 s where
  PName3 nm want col c1 c2 ('Just '(c3, rest)) =
    PNameDone nm want col (NameNum want (Lower3 c1 c2 c3)) (UnconsSymbol rest)
  PName3 nm want col _ _ 'Nothing = Err (PExpect nm col want)

type PNameDone :: FldName -> Want -> Natural -> Maybe Natural -> In -> Res Natural
type family PNameDone nm want col mn s where
  PNameDone _ _ col ('Just n) s = Ok n (col + 3) s
  PNameDone nm want col 'Nothing _ = Err (PExpect nm col want)

-- | @cron@'s @parseInt@: at least one decimal digit, up to the first
-- non-digit.
type PNat :: FldName -> Want -> Natural -> In -> Res Natural
type family PNat nm want col s where
  PNat nm want col ('Just '(ch, rest)) = PNatFirst nm want col rest (DigitVal ch)
  PNat nm want col 'Nothing = Err (PExpect nm col want)

type PNatFirst :: FldName -> Want -> Natural -> Symbol -> Maybe Natural -> Res Natural
type family PNatFirst nm want col rest md where
  PNatFirst _ _ col rest ('Just d) = PDigits d (col + 1) (UnconsSymbol rest)
  PNatFirst nm want col _ 'Nothing = Err (PExpect nm col want)

type PDigits :: Natural -> Natural -> In -> Res Natural
type family PDigits acc col s where
  PDigits acc col ('Just '(ch, rest)) = PDigitsMore acc col ch rest (DigitVal ch)
  PDigits acc col 'Nothing = Ok acc col 'Nothing

type PDigitsMore :: Natural -> Natural -> Char -> Symbol -> Maybe Natural -> Res Natural
type family PDigitsMore acc col ch rest md where
  PDigitsMore acc col _ rest ('Just d) = PDigits (acc * 10 + d) (col + 1) (UnconsSymbol rest)
  PDigitsMore acc col ch rest 'Nothing = Ok acc col ('Just '(ch, rest))

type DigitVal :: Char -> Maybe Natural
type family DigitVal ch where
  DigitVal '0' = 'Just 0
  DigitVal '1' = 'Just 1
  DigitVal '2' = 'Just 2
  DigitVal '3' = 'Just 3
  DigitVal '4' = 'Just 4
  DigitVal '5' = 'Just 5
  DigitVal '6' = 'Just 6
  DigitVal '7' = 'Just 7
  DigitVal '8' = 'Just 8
  DigitVal '9' = 'Just 9
  DigitVal _ = 'Nothing

-- | Three characters folded to lower case, as @cron@ folds its whole input.
type Lower3 :: Char -> Char -> Char -> Symbol
type Lower3 c1 c2 c3 =
  ConsSymbol (ToLowerChar c1) (ConsSymbol (ToLowerChar c2) (ConsSymbol (ToLowerChar c3) ""))

type NameNum :: Want -> Symbol -> Maybe Natural
type family NameNum want str where
  NameNum WMonth str = MonthNum str
  NameNum WDay str = DayNum str

type MonthNum :: Symbol -> Maybe Natural
type family MonthNum str where
  MonthNum "jan" = 'Just 1
  MonthNum "feb" = 'Just 2
  MonthNum "mar" = 'Just 3
  MonthNum "apr" = 'Just 4
  MonthNum "may" = 'Just 5
  MonthNum "jun" = 'Just 6
  MonthNum "jul" = 'Just 7
  MonthNum "aug" = 'Just 8
  MonthNum "sep" = 'Just 9
  MonthNum "oct" = 'Just 10
  MonthNum "nov" = 'Just 11
  MonthNum "dec" = 'Just 12
  MonthNum _ = 'Nothing

type DayNum :: Symbol -> Maybe Natural
type family DayNum str where
  DayNum "mon" = 'Just 1
  DayNum "tue" = 'Just 2
  DayNum "wed" = 'Just 3
  DayNum "thu" = 'Just 4
  DayNum "fri" = 'Just 5
  DayNum "sat" = 'Just 6
  DayNum "sun" = 'Just 7
  DayNum _ = 'Nothing

-- | @yearlyP \<|\> ... \<|\> hourlyP@, as one lookup on the whole keyword.
type AliasSched :: Symbol -> Maybe Sched
type family AliasSched str where
  AliasSched "yearly" = 'Just AliasYearly
  AliasSched "monthly" = 'Just AliasMonthly
  AliasSched "weekly" = 'Just AliasWeekly
  AliasSched "daily" = 'Just AliasDaily
  AliasSched "hourly" = 'Just AliasHourly
  AliasSched _ = 'Nothing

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
