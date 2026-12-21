-- | Case folding for 'Symbol's, as @cron@ applies it.
--
-- This is an internal module. Its API may change in any release, without
-- the major version bump the PVP would otherwise call for.
module Cronic.Internal.Symbol
  ( type ToLower
  , type ToLowerChar
  ) where

import Data.Type.Bool (type If)
import GHC.TypeLits
  ( type CharToNat
  , type ConsSymbol
  , type NatToChar
  , type Symbol
  , type UnconsSymbol
  )
import GHC.TypeNats (type Natural, type (+))

import Cronic.Internal.TypeLevel (type InRange)

-- | Fold a 'Symbol' to lower case, as @cron@'s @parseCronSchedule@ does to its
-- input.
type ToLower :: Symbol -> Symbol
type ToLower str = ToLowerGo (UnconsSymbol str)

type ToLowerGo :: Maybe (Char, Symbol) -> Symbol
type family ToLowerGo mstr where
  ToLowerGo Nothing = ""
  ToLowerGo (Just '(ch, str)) =
    ConsSymbol (ToLowerChar ch) (ToLowerGo (UnconsSymbol str))

-- | Fold one 'Char' to lower case.
type ToLowerChar :: Char -> Char
type family ToLowerChar ch where
  -- U+212A KELVIN SIGN, the only code point outside A-Z that
  -- 'Data.Text.toLower' folds into cron's alphabet.
  ToLowerChar '\8490' = 'k'
  ToLowerChar ch = ShiftIfUpper (CharToNat ch)

-- | @A-Z@ sit 32 below @a-z@, and nothing else is folded.
type ShiftIfUpper :: Natural -> Char
type ShiftIfUpper n =
  NatToChar (If (InRange (CharToNat 'A') (CharToNat 'Z') n) (n + 32) n)
