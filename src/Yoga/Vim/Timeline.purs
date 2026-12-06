-- | The app's document with time travel. Changes go through a pure `update`, every change is a snapshot, and `u` / `Ctrl-r` walk between them.
-- | Keep UI state (open editors, registers, toggles) out of the document, so undo only ever undoes real changes.
module Yoga.Vim.Timeline
  ( Timeline
  , UseTimeline(..)
  , useTimeline
  , noTimeline
  ) where

import Prelude

import Data.Maybe (Maybe(..))
import Data.Newtype (class Newtype)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import React.Basic.Hooks (Hook, UseRef, UseState, coerceHook, readRef, useRef, useState', writeRef)
import React.Basic.Hooks as React
import Yoga.Vim.DOM (focusedItemId)
import Yoga.Vim.Grammar (Count)
import Yoga.Vim.History (History)
import Yoga.Vim.History as History
import Yoga.Vim.Tree (ItemId)

-- | What `vimRoot` needs for `u` and `Ctrl-r`. Each returns the item that had focus at the state it arrived at.
type Timeline = { undo :: Count -> Effect (Maybe ItemId), redo :: Count -> Effect (Maybe ItemId) }

-- | For apps without undo.
noTimeline :: Timeline
noTimeline = { undo: const (pure Nothing), redo: const (pure Nothing) }

newtype UseTimeline document hooks = UseTimeline (UseRef (History document) (UseState (History document) hooks))

derive instance Newtype (UseTimeline document hooks) _

-- | The current document, how to change it, and the timeline to hand to `vimRoot`.
useTimeline :: forall document change. document -> (change -> document -> document) -> Hook (UseTimeline document) (document /\ (change -> Effect Unit) /\ Timeline)
useTimeline initial update = coerceHook React.do
  history /\ setHistory <- useState' (History.start initial)
  latest <- useRef (History.start initial)
  let travel = travelTo latest setHistory
  pure $ (History.present history).state
    /\ (\change -> void (travel (changedBy change)))
    /\ { undo: travel <<< History.undo, redo: travel <<< History.redo }
  where
  changedBy change focus current = History.record focus (update change (History.present current).state) current

-- | Moves to the history `to` computes from the focus right now, and answers where focus was at the arrival state.
travelTo :: forall document. React.Ref (History document) -> (History document -> Effect Unit) -> (Maybe ItemId -> History document -> History document) -> Effect (Maybe ItemId)
travelTo latest setHistory to = do
  focus <- focusedItemId
  next <- readRef latest <#> to focus
  writeRef latest next
  setHistory next
  pure (History.present next).focus
