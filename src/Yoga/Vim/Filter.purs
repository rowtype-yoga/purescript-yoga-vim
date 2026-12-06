-- | `/` filters the list you are in: type, and only the items that contain what you typed stay.
module Yoga.Vim.Filter
  ( Filter
  , Edit(..)
  , matches
  , edit
  ) where

import Prelude

import Data.String (Pattern(..), contains, toLower)
import Data.String.CodeUnits as String
import Data.Set (Set)
import Yoga.Vim.Grammar (Key)
import Yoga.Vim.Tree (ContainerId, ItemId)

-- | A filter on one list, and the items it hides.
type Filter = { container :: ContainerId, query :: String, hidden :: Set ItemId }

-- | The text contains the query, like vim's `/` with smartcase: case is ignored until the query has a capital letter. An empty query matches everything.
matches :: String -> String -> Boolean
matches query text
  | hasCapital query = contains (Pattern query) text
  | otherwise = contains (Pattern (toLower query)) (toLower text)

hasCapital :: String -> Boolean
hasCapital written = toLower written /= written

-- | What a key does to the query while typing it.
data Edit = Typed String | Kept | Cleared | Ignored

derive instance Eq Edit

instance Show Edit where
  show = case _ of
    Typed query -> "(Typed " <> show query <> ")"
    Kept -> "Kept"
    Cleared -> "Cleared"
    Ignored -> "Ignored"

-- | `Enter` keeps the filter, `Escape` clears it, and so does `Backspace` on an empty query, as in vim's prompt.
edit :: Key -> String -> Edit
edit pressed query = case pressed of
  "Enter" -> Kept
  "Escape" -> Cleared
  "Backspace"
    | query == "" -> Cleared
    | otherwise -> Typed (String.take (String.length query - 1) query)
  _
    | String.length pressed == 1 -> Typed (query <> pressed)
    | otherwise -> Ignored
