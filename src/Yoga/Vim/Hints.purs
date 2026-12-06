module Yoga.Vim.Hints
  ( Hint
  , labelsFor
  , HintStep(..)
  , choose
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), isJust)
import Data.String.CodeUnits (singleton, toCharArray)
import Data.String.Pattern (Pattern(..))
import Data.String as String
import Yoga.Vim.Tree (ItemId)

-- | A label typed to jump to an item, shown at the item's position.
type Hint = { label :: String, item :: ItemId, left :: Number, top :: Number }

-- | Home-row labels: single letters while they suffice, then pairs.
labelsFor :: Int -> Array String
labelsFor count
  | count <= Array.length homeRow = Array.take count homeRow
  | otherwise = Array.take count do
      first <- homeRow
      second <- homeRow
      pure (first <> second)

homeRow :: Array String
homeRow = toCharArray "asdfghjkl" <#> singleton

data HintStep = Chosen ItemId | Narrowed (Array Hint) | NoHint

-- | Narrows hints by what was typed; a full label chooses its item.
choose :: String -> Array Hint -> HintStep
choose typed hints = case Array.find (\hint -> hint.label == typed) hints of
  Just hint -> Chosen hint.item
  Nothing -> case Array.filter (\hint -> isJust (String.stripPrefix (Pattern typed) hint.label)) hints of
    [] -> NoHint
    remaining -> Narrowed remaining
