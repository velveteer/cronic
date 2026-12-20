-- | The wording of cronic's diagnostics. Nothing here runs unless an
-- expression is actually going to be rejected, see "Cronic.Internal.Compile".
--
-- This is an internal module. Its API may change in any release, without
-- the major version bump the PVP would otherwise call for.
module Cronic.Internal.Error
  ( type Header
  , type RenderErr
  ) where

import GHC.TypeError (type ErrorMessage (..))
import GHC.TypeLits (type Symbol)
import GHC.TypeNats (type Natural)

import Cronic.Internal.Validate (type CronErr (..), type FldName (..))

-- | The first line of every rejection, naming the offending expression.
type Header :: Symbol -> ErrorMessage
type Header str = Text "cronic: invalid cron expression " :<>: ShowType str

-- | The line after the 'Header', describing a bounds violation.
type RenderErr :: CronErr -> ErrorMessage
type family RenderErr e where
  RenderErr (EOutOfRange nm n lo hi) = InFld nm (OutOfRange n lo hi)
  RenderErr (EBadRange nm beg en) =
    InFld
      nm
      ( Text "range "
          :<>: ShowType beg
          :<>: Text "-"
          :<>: ShowType en
          :<>: Text " starts after it ends"
      )
  RenderErr (EStepZero nm) =
    InFld nm (Text "the stepping must be greater than 0")
  RenderErr (EStepRange nm n lo hi) =
    InFld nm (Text "stepping " :<>: OutOfRange n lo hi)

-- | Every message names the field it is about, and only that field.
type InFld :: FldName -> ErrorMessage -> ErrorMessage
type InFld nm msg =
  Text "  in the " :<>: Text (FldLabel nm) :<>: Text " field: " :<>: msg

type OutOfRange :: Natural -> Natural -> Natural -> ErrorMessage
type OutOfRange n lo hi =
  ShowType n
    :<>: Text " is out of range ("
    :<>: ShowType lo
    :<>: Text "-"
    :<>: ShowType hi
    :<>: Text ")"

type FldLabel :: FldName -> Symbol
type family FldLabel nm where
  FldLabel Minute = "minute"
  FldLabel Hour = "hour"
  FldLabel Dom = "day of month"
  FldLabel Month = "month"
  FldLabel Dow = "day of week"
