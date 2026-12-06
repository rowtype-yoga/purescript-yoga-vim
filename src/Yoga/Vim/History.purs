-- | Time travel over snapshots: every change is a new state, and `u` walks back to an earlier one.
-- | Each state remembers where focus was, so undo puts the cursor back too.
module Yoga.Vim.History
  ( History
  , Entry
  , start
  , record
  , undo
  , redo
  , present
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Yoga.Vim.Grammar (Count(..))
import Yoga.Vim.Tree (ItemId)

type Entry state = { state :: state, focus :: Maybe ItemId }

newtype History state = History { past :: Array (Entry state), now :: Entry state, future :: Array (Entry state) }

start :: forall state. state -> History state
start state = History { past: [], now: { state, focus: Nothing }, future: [] }

present :: forall state. History state -> Entry state
present (History { now }) = now

-- | A new state after a change. `focus` is where the cursor was before the change, so undoing it returns there. A change after undoing forgets the undone future, as in vim.
record :: forall state. Maybe ItemId -> state -> History state -> History state
record focus state (History { past, now }) =
  History { past: Array.snoc past now { focus = focus }, now: { state, focus }, future: [] }

-- | Goes `count` changes back, remembering the current focus for redo.
undo :: forall state. Count -> Maybe ItemId -> History state -> History state
undo (Count count) focus history
  | count <= 0 = history
  | otherwise = case stepBack focus history of
      Nothing -> history
      Just earlier -> undo (Count (count - 1)) (present earlier).focus earlier

redo :: forall state. Count -> Maybe ItemId -> History state -> History state
redo (Count count) focus history
  | count <= 0 = history
  | otherwise = case stepForward focus history of
      Nothing -> history
      Just later -> redo (Count (count - 1)) (present later).focus later

stepBack :: forall state. Maybe ItemId -> History state -> Maybe (History state)
stepBack focus (History { past, now, future }) = Array.unsnoc past <#> \{ init, last } ->
  History { past: init, now: last, future: Array.cons now { focus = focus } future }

stepForward :: forall state. Maybe ItemId -> History state -> Maybe (History state)
stepForward focus (History { past, now, future }) = Array.uncons future <#> \{ head, tail } ->
  History { past: Array.snoc past now { focus = focus }, now: head, future: tail }
