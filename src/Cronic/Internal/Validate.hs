-- | Bounds checking, replicating @cron@'s @validCF@ \/ @validBF@ \/
-- @mkRangeField@ \/ @mkStepField@.
--
-- This is an internal module. Its API may change in any release, without
-- the major version bump the PVP would otherwise call for.
module Cronic.Internal.Validate
  ( type FldName (..)
  , type CronErr (..)
  , type CheckSched
  ) where

import Data.Type.Bool (type If)
import GHC.TypeNats (type Natural, type (<=?))

import Cronic.Internal.TypeLevel (type InRange)
import Cronic.Schedule

-- | Names a field for bounds lookup and error text. Not part of 'Sched'.
type data FldName = Minute | Hour | Dom | Month | Dow

-- | A bounds violation, carrying everything the message needs.
type data CronErr
  = EOutOfRange FldName Natural Natural Natural
  | EBadRange FldName Natural Natural
  | EStepZero FldName
  | EStepRange FldName Natural Natural Natural

-- | @(min, max)@ for a field, as used by @mkMinuteSpec@ and friends.
type FldBounds :: FldName -> (Natural, Natural)
type family FldBounds nm where
  FldBounds Minute = '(0, 59)
  FldBounds Hour = '(0, 23)
  FldBounds Dom = '(1, 31)
  FldBounds Month = '(1, 12)
  FldBounds Dow = '(0, 7)

-- | The first bounds violation in a parsed schedule, if any.
type CheckSched :: Sched -> Maybe CronErr
type family CheckSched sch where
  CheckSched (MkSched mi h dom mo dow) =
    CheckFlds
      '[ '(Minute, mi), '(Hour, h), '(Dom, dom), '(Month, mo), '(Dow, dow)]

-- | The leftmost failing field wins, so a message names one field at a time.
--
-- Each step hands its result to a @*Then@ family rather than combining it with
-- the rest, because GHC normalises both arguments of a type family before
-- matching on either: an @OrElse a b@ would check every remaining field even once
-- @a@ has failed.
type CheckFlds :: [(FldName, Fld)] -> Maybe CronErr
type family CheckFlds fs where
  CheckFlds '[] = Nothing
  CheckFlds ('(nm, f) : fs) = FldsThen (CheckFld nm f) fs

type FldsThen :: Maybe CronErr -> [(FldName, Fld)] -> Maybe CronErr
type family FldsThen me fs where
  FldsThen (Just e) _ = Just e
  FldsThen Nothing fs = CheckFlds fs

type CheckFld :: FldName -> Fld -> Maybe CronErr
type family CheckFld nm f where
  CheckFld nm (One b) = CheckBase nm b
  CheckFld nm (Many b1 b2 bs) = CheckBases nm (b1 : b2 : bs)
  CheckFld nm (Step b n) = StepThen (CheckBase nm b) nm n

type StepThen :: Maybe CronErr -> FldName -> Natural -> Maybe CronErr
type family StepThen me nm n where
  StepThen (Just e) _ _ = Just e
  StepThen Nothing nm n = CheckStep nm n

type CheckBases :: FldName -> [Base] -> Maybe CronErr
type family CheckBases nm bs where
  CheckBases _ '[] = Nothing
  CheckBases nm (b : bs) = BasesThen (CheckBase nm b) nm bs

type BasesThen :: Maybe CronErr -> FldName -> [Base] -> Maybe CronErr
type family BasesThen me nm bs where
  BasesThen (Just e) _ _ = Just e
  BasesThen Nothing nm bs = CheckBases nm bs

type CheckBase :: FldName -> Base -> Maybe CronErr
type family CheckBase nm b where
  CheckBase _ Star = Nothing
  CheckBase nm (Exactly n) = CheckIn nm n
  CheckBase nm (Range beg en) = CheckRange nm beg en

-- | Both ends in bounds, then the two in order.
type CheckRange :: FldName -> Natural -> Natural -> Maybe CronErr
type CheckRange nm beg en = RangeThen (CheckIn nm beg) nm beg en

type RangeThen :: Maybe CronErr -> FldName -> Natural -> Natural -> Maybe CronErr
type family RangeThen me nm beg en where
  RangeThen (Just e) _ _ _ = Just e
  RangeThen Nothing nm beg en = OrderThen (CheckIn nm en) nm beg en

type OrderThen :: Maybe CronErr -> FldName -> Natural -> Natural -> Maybe CronErr
type family OrderThen me nm beg en where
  OrderThen (Just e) _ _ _ = Just e
  OrderThen Nothing nm beg en = IfErr (beg <=? en) (EBadRange nm beg en)

type CheckIn :: FldName -> Natural -> Maybe CronErr
type CheckIn nm n = CheckIn' nm (FldBounds nm) n

type CheckIn' :: FldName -> (Natural, Natural) -> Natural -> Maybe CronErr
type family CheckIn' nm bounds n where
  CheckIn' nm '(lo, hi) n = IfErr (InRange lo hi n) (EOutOfRange nm n lo hi)

-- | @mkStepField@ requires @> 0@. @validCF@ additionally requires the stepping
-- itself to lie within the field's bounds, one uniform rule upstream, so only
-- the field's upper bound varies here. Every field's own minimum is 0 or 1, both
-- of which the @> 0@ rule raises to 1.
type CheckStep :: FldName -> Natural -> Maybe CronErr
type family CheckStep nm n where
  CheckStep nm 0 = Just (EStepZero nm)
  CheckStep nm n = CheckStep' nm (FldBounds nm) n

type CheckStep' :: FldName -> (Natural, Natural) -> Natural -> Maybe CronErr
type family CheckStep' nm bounds n where
  CheckStep' nm '(_lo, hi) n = IfErr (InRange 1 hi n) (EStepRange nm n 1 hi)

type IfErr :: Bool -> CronErr -> Maybe CronErr
type IfErr ok e = If ok Nothing (Just e)
