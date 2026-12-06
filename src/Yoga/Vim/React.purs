-- | Vim keys for React apps. Wrap the app in `vimRoot`, lay out items in `vimList`s and `vimRow`s, and handle the `VimAction`s their `dispatch` receives.
module Yoga.Vim.React
  ( vimRoot
  , vimList
  , vimRow
  , vimItem
  , module Exports
  ) where

import Prelude hiding (div)

import Data.Maybe (Maybe(..))
import Data.Nullable (Nullable, null)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Unsafe (unsafePerformEffect)
import React.Basic (JSX, ReactContext, createContext, provider)
import React.Basic.Hooks (Component, component, readRef, readRefMaybe, useContext, useEffect, useEffectAlways, useEffectOnce, useRef, useState', writeRef)
import React.Basic.Hooks as React
import Web.DOM (Node) as DOM
import Web.DOM.Element as Element
import Yoga.React.DOM (reactRef)
import Yoga.React.DOM.HTML (div)
import Yoga.Vim.Engine (Mode(..), handleKey)
import Yoga.Vim.Overlay (overlays)
import Yoga.Vim.Menu (Menu)
import Yoga.Vim.Registry (Dispatch, Node(ItemNode, ContainerNode), Registry, register)
import Yoga.Vim.Registry (VimAction, VimActionR, Dispatch) as Exports
import Yoga.Vim.Registry as Registry
import Yoga.Vim.Tree (ContainerId, ItemId, Layout(..))

-- | Owns the keyboard: reads vim commands from every key press outside text fields. `menu` is the global `SPC` menu.
vimRoot :: { menu :: Menu } -> Array JSX -> JSX
vimRoot { menu } children = rootComponent { menu, children }

-- | Items stacked vertically: `j`, `k`, `gg`, `G` move between them. Operators on its items go to `dispatch`.
vimList :: { id :: ContainerId, dispatch :: Dispatch } -> Array JSX -> JSX
vimList { id, dispatch } children = containerComponent { id, layout: Vertical, dispatch: Just dispatch, children }

-- | Children side by side: `h` and `l` move between them.
vimRow :: { id :: ContainerId } -> Array JSX -> JSX
vimRow { id } children = containerComponent { id, layout: Horizontal, dispatch: Nothing, children }

-- | Something that can be focused. Its `menu` appears under `SPC m` while it has focus.
vimItem :: { id :: ItemId, menu :: Menu } -> Array JSX -> JSX
vimItem { id, menu } children = itemComponent { id, menu, children }

type Scope = { registry :: Registry, parent :: Maybe ContainerId }

scopeContext :: ReactContext (Maybe Scope)
scopeContext = unsafePerformEffect (createContext Nothing)

rootComponent :: { menu :: Menu, children :: Array JSX } -> JSX
rootComponent = unsafePerformEffect mkRoot
  where
  mkRoot :: Component { menu :: Menu, children :: Array JSX }
  mkRoot = do
    registry <- Registry.new
    component "VimRoot" \{ menu, children } -> React.do
      mode /\ setModeState <- useState' (Normal [])
      modeRef <- useRef (Normal [])
      menuRef <- useRef menu
      useEffectAlways (writeRef menuRef menu $> mempty)
      useEffectOnce do
        handleKey
          { registry
          , readMode: readRef modeRef
          , setMode: \next -> writeRef modeRef next *> setModeState next
          , globalMenu: readRef menuRef
          }
      pure $ provider scopeContext (Just { registry, parent: Nothing }) (children <> [ overlays mode ])

containerComponent :: { id :: ContainerId, layout :: Layout, dispatch :: Maybe Dispatch, children :: Array JSX } -> JSX
containerComponent = unsafePerformEffect do
  component "VimContainer" \{ id, layout, dispatch, children } -> React.do
    scope <- useContext scopeContext
    elementRef <- useRef null
    dispatchRef <- useRef dispatch
    useEffectAlways (writeRef dispatchRef dispatch $> mempty)
    useEffect id do
      registerElement scope elementRef \element ->
        { id, parent: scope >>= _.parent, element, node: ContainerNode { layout, dispatch: readRef dispatchRef } }
    pure $ provider scopeContext (scope <#> _ { parent = Just id })
      [ div { ref: reactRef elementRef, className: classFor layout, "data-vim-container": id } children ]
  where
  classFor = case _ of
    Vertical -> "vim-list"
    Horizontal -> "vim-row"

itemComponent :: { id :: ItemId, menu :: Menu, children :: Array JSX } -> JSX
itemComponent = unsafePerformEffect do
  component "VimItem" \{ id, menu, children } -> React.do
    scope <- useContext scopeContext
    elementRef <- useRef null
    menuRef <- useRef menu
    useEffectAlways (writeRef menuRef menu $> mempty)
    useEffect id do
      registerElement scope elementRef \element ->
        { id, parent: scope >>= _.parent, element, node: ItemNode { menu: readRef menuRef } }
    pure $ div { ref: reactRef elementRef, className: "vim-item", tabIndex: 0, "data-vim-item": id } children

registerElement :: Maybe Scope -> React.Ref (Nullable DOM.Node) -> (Element.Element -> Registry.Entry) -> Effect (Effect Unit)
registerElement scope elementRef entryFor = do
  node <- readRefMaybe elementRef
  case scope, node >>= Element.fromNode of
    Just { registry }, Just element -> register (entryFor element) registry
    _, _ -> mempty
