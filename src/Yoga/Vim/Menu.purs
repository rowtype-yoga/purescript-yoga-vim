module Yoga.Vim.Menu
  ( Menu
  , Entry
  , Lookup(..)
  , menu
  , action
  , group
  , actionWithLabel
  , groupWithLabel
  , lookup
  , entries
  , isEmpty
  , EntryView(..)
  , view
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldMap, foldl)
import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect)
import React.Basic (JSX)
import Yoga.React.DOM (text)
import Yoga.Vim.Grammar (Key)

-- | A `SPC` menu. Menus merge by key and the right side wins, so `defaults <> custom` overrides.
newtype Menu = Menu (Array Entry)

data Entry
  = Action { key :: Key, label :: JSX, run :: Effect Unit }
  | Group { key :: Key, label :: JSX, menu :: Menu }

instance Semigroup Menu where
  append (Menu left) (Menu right) = Menu (foldl insert left right)
    where
    insert existing entry = case Array.findIndex (sameKey entry) existing of
      Nothing -> Array.snoc existing entry
      Just index -> fromMaybe existing (Array.modifyAt index (merge entry) existing)
    merge newer older = case older, newer of
      Group old, Group new -> Group new { menu = old.menu <> new.menu }
      _, _ -> newer
    sameKey a b = keyOf a == keyOf b

instance Monoid Menu where
  mempty = Menu []

menu :: Array Entry -> Menu
menu = foldMap \entry -> Menu [ entry ]

action :: Key -> String -> Effect Unit -> Entry
action key label = actionWithLabel key (text label)

group :: Key -> String -> Array Entry -> Entry
group key label = groupWithLabel key (text label)

-- | Labels are JSX so apps can bring their own i18n.
actionWithLabel :: Key -> JSX -> Effect Unit -> Entry
actionWithLabel key label run = Action { key, label, run }

groupWithLabel :: Key -> JSX -> Array Entry -> Entry
groupWithLabel key label children = Group { key, label, menu: menu children }

data Lookup = Opens Menu | Runs (Effect Unit) | Missing

lookup :: Key -> Menu -> Lookup
lookup key (Menu es) = case Array.find (\entry -> keyOf entry == key) es of
  Just (Action { run }) -> Runs run
  Just (Group { menu: submenu }) -> Opens submenu
  Nothing -> Missing

entries :: Menu -> Array Entry
entries (Menu es) = es

isEmpty :: Menu -> Boolean
isEmpty (Menu es) = Array.null es

-- | What the help and which-key overlays show for an entry.
data EntryView = ActionView Key JSX | GroupView Key JSX Menu

view :: Entry -> EntryView
view = case _ of
  Action { key, label } -> ActionView key label
  Group { key, label, menu: submenu } -> GroupView key label submenu

keyOf :: Entry -> Key
keyOf = case _ of
  Action { key } -> key
  Group { key } -> key
