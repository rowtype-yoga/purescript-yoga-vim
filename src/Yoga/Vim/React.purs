-- | Vim keys for React apps. Wrap the app in `vimRoot`, lay out items in `vimList`s and `vimRow`s, and handle the `VimAction`s their `dispatch` receives.
module Yoga.Vim.React
  ( vimRoot
  , vimList
  , vimRow
  , vimItem
  , vimListWith
  , vimRowWith
  , vimItemWith
  , vimConfirm
  , ItemAttributes
  , ContainerAttributes
  , module Exports
  ) where

import Prelude hiding (div)

import Data.Maybe (Maybe(..), maybe)
import Data.Set as Set
import Data.Newtype (un)
import Data.Nullable (Nullable, null)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Unsafe (unsafePerformEffect)
import React.Basic (JSX, keyed, provider)
import React.Basic.Hooks (component, readRef, readRefMaybe, useContext, useEffect, useEffectAlways, useEffectOnce, useRef, useState', writeRef)
import React.Basic.Hooks as React
import Web.DOM (Node) as DOM
import Web.DOM.Element as Element
import Yoga.React.DOM (ReactRef, reactRef)
import Yoga.React.DOM.HTML (div)
import Data.Foldable (for_, traverse_)
import Yoga.Vim.Engine (Mode(..), handleKey, run)
import Yoga.Vim.Scope (Scope, scopeContext)
import Yoga.Vim.FocusTrail (focusTrail)
import Yoga.Vim.Overlay (modeLabel, overlays)
import Yoga.Vim.Juice (pop)
import Yoga.Vim.DOM (statusModeElement)
import Yoga.Vim.Menu (Menu)
import Yoga.Vim.Registry (Dispatch, Node(ItemNode, ContainerNode), register, useRegistry)
import Yoga.Vim.Registry (VimAction, VimActionR, Dispatch) as Exports
import Yoga.Vim.TextField (vimTextField) as Exports
import Yoga.Vim.Timeline (Timeline)
import Yoga.Vim.Timeline (Timeline, useTimeline, noTimeline) as Exports
import Yoga.Vim.Tree (ItemId(..), ContainerId(..)) as Exports
import Yoga.Vim.Registry as Registry
import Yoga.Vim.Tree (ContainerId(..), ItemId(..), Layout(..))

-- | Owns the keyboard: reads vim commands from every key press outside text fields. `menu` is the global `SPC` menu, `timeline` is what `u` and `Ctrl-r` travel through (from `useTimeline`, or `noTimeline`).
vimRoot :: { menu :: Menu, timeline :: Timeline } -> Array JSX -> JSX
vimRoot { menu, timeline } children = rootComponent { menu, timeline, children }

-- | Items stacked vertically: `j`, `k`, `gg`, `G` move between them. Operators on its items go to `dispatch`.
vimList :: { id :: ContainerId, dispatch :: Dispatch } -> Array JSX -> JSX
vimList props children = vimListWith props \attributes -> div attributes children

-- | Children side by side: `h` and `l` move between them.
vimRow :: { id :: ContainerId } -> Array JSX -> JSX
vimRow props children = vimRowWith props \attributes -> div attributes children

-- | Something that can be focused. Its `menu` appears under `SPC m` while it has focus. Keyed by its id, so its DOM node and focus follow the item when lists change.
-- | A `vimList` drawn inside an item holds its parts, one level down: `i` and `Enter` go in, `Escape` comes back out, and motions and operators stay on the level they start on.
vimItem :: { id :: ItemId, menu :: Menu } -> Array JSX -> JSX
vimItem props children = vimItemWith props \attributes -> div attributes children

-- | A `vimList` drawn by any element: put the `attributes` on it, like `tableBody attributes rows`.
vimListWith :: { id :: ContainerId, dispatch :: Dispatch } -> (ContainerAttributes -> JSX) -> JSX
vimListWith { id, dispatch } render = containerComponent { id, layout: Vertical, dispatch: Just dispatch, render }

-- | A `vimRow` drawn by any element, like a tab list.
vimRowWith :: { id :: ContainerId } -> (ContainerAttributes -> JSX) -> JSX
vimRowWith { id } render = containerComponent { id, layout: Horizontal, dispatch: Nothing, render }

-- | A `vimItem` drawn by any element, like a table row or a tab trigger.
vimItemWith :: { id :: ItemId, menu :: Menu } -> (ItemAttributes -> JSX) -> JSX
vimItemWith { id, menu } render = keyed (un ItemId id) (itemComponent { id, menu, render })

-- | What makes an element a vim item: focusable, findable, and known to the focus tree through its ref. `hidden` is set while `/` filters it out.
type ItemAttributes = { ref :: ReactRef, className :: String, tabIndex :: Int, "data-vim-item" :: String, hidden :: Boolean }

type ContainerAttributes = { ref :: ReactRef, className :: String, "data-vim-container" :: String }

-- | Asks in the status line while it is rendered: `y` or `Enter` runs `yes`, `n` or `Esc` runs `no`. Render it when an action wants confirming, like a `delete`, and stop rendering it in both answers.
vimConfirm :: { question :: String, yes :: Effect Unit, no :: Effect Unit } -> JSX
vimConfirm = unsafePerformEffect do
  component "VimConfirm" \props -> React.do
    scope <- useContext scopeContext
    latest <- useRef props
    useEffectAlways (writeRef latest props $> mempty)
    useEffect props.question do
      for_ scope \{ ask } -> ask
        { question: props.question
        , yes: readRef latest >>= _.yes
        , no: readRef latest >>= _.no
        }
      pure (for_ scope _.dismiss)
    pure mempty

rootComponent :: { menu :: Menu, timeline :: Timeline, children :: Array JSX } -> JSX
rootComponent = unsafePerformEffect do
  component "VimRoot" \{ menu, timeline, children } -> React.do
    registry <- useRegistry
    mode /\ setModeState <- useState' (Normal [])
    textMode /\ setTextMode <- useState' Nothing
    modeRef <- useRef (Normal [])
    filter /\ setFilterState <- useState' Nothing
    filterRef <- useRef Nothing
    lastChangeRef <- useRef Nothing
    latestProps <- useRef { menu, timeline }
    useEffectAlways (writeRef latestProps { menu, timeline } $> mempty)
    let env = envFor { registry, modeRef, setModeState, filterRef, setFilterState, lastChangeRef, latestProps }
    useEffectOnce (handleKey env)
    popOnModeChange (modeLabel mode textMode)
    let hidden = maybe Set.empty _.hidden filter
    let ask question = env.setMode (Confirming question)
    let dismiss = env.readMode >>= case _ of
          Confirming _ -> env.setMode (Normal [])
          _ -> pure unit
    pure $ provider scopeContext (Just { registry, parent: Nothing, owner: Nothing, perform: run env, reportTextMode: setTextMode, hidden, ask, dismiss })
      ([ focusTrail ] <> children <> [ overlays mode textMode filter ])
  where
  envFor { registry, modeRef, setModeState, filterRef, setFilterState, lastChangeRef, latestProps } =
    { registry
    , readMode: readRef modeRef
    , setMode: \next -> writeRef modeRef next *> setModeState next
    , readFilter: readRef filterRef
    , setFilter: \next -> writeRef filterRef next *> setFilterState next
    , globalMenu: readRef latestProps <#> _.menu
    , timeline:
        { undo: \count -> readRef latestProps >>= \props -> props.timeline.undo count
        , redo: \count -> readRef latestProps >>= \props -> props.timeline.redo count
        }
    , lastChange: readRef lastChangeRef
    , rememberChange: writeRef lastChangeRef <<< Just
    }

-- | The mode label pops when the mode changes, but not when the page first shows it.
popOnModeChange :: forall hooks. String -> React.Render hooks (React.UseEffect String (React.UseRef Boolean hooks)) Unit
popOnModeChange label = React.do
  shownBefore <- useRef false
  useEffect label do
    seen <- readRef shownBefore
    when seen (statusModeElement >>= traverse_ pop)
    writeRef shownBefore true
    mempty

containerComponent :: { id :: ContainerId, layout :: Layout, dispatch :: Maybe Dispatch, render :: ContainerAttributes -> JSX } -> JSX
containerComponent = unsafePerformEffect do
  component "VimContainer" \{ id, layout, dispatch, render } -> React.do
    scope <- useContext scopeContext
    elementRef <- useRef null
    dispatchRef <- useRef dispatch
    useEffectAlways (writeRef dispatchRef dispatch $> mempty)
    useEffect id do
      registerElement scope elementRef \element ->
        { parent: scope >>= _.parent, owner: scope >>= _.owner, element, node: ContainerNode { id, layout, dispatch: readRef dispatchRef } }
    pure $ provider scopeContext (scope <#> _ { parent = Just id, owner = Nothing })
      [ render { ref: reactRef elementRef, className: classFor layout, "data-vim-container": un ContainerId id } ]
  where
  classFor = case _ of
    Vertical -> "vim-list"
    Horizontal -> "vim-row"

itemComponent :: { id :: ItemId, menu :: Menu, render :: ItemAttributes -> JSX } -> JSX
itemComponent = unsafePerformEffect do
  component "VimItem" \{ id, menu, render } -> React.do
    scope <- useContext scopeContext
    elementRef <- useRef null
    menuRef <- useRef menu
    useEffectAlways (writeRef menuRef menu $> mempty)
    useEffect id do
      registerElement scope elementRef \element ->
        { parent: scope >>= _.parent, owner: scope >>= _.owner, element, node: ItemNode { id, menu: readRef menuRef } }
    let hidden = maybe false (_.hidden >>> Set.member id) scope
    -- Lists drawn inside this item are its parts, one level down.
    pure $ provider scopeContext (scope <#> _ { owner = Just id })
      [ render { ref: reactRef elementRef, className: "vim-item", tabIndex: 0, "data-vim-item": un ItemId id, hidden } ]

registerElement :: Maybe Scope -> React.Ref (Nullable DOM.Node) -> (Element.Element -> Registry.Entry) -> Effect (Effect Unit)
registerElement scope elementRef entryFor = do
  node <- readRefMaybe elementRef
  case scope, node >>= Element.fromNode of
    Just { registry }, Just element -> register (entryFor element) registry
    _, _ -> mempty
