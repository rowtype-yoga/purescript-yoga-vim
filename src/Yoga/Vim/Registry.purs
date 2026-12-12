-- | Every mounted list, row and item of one `vimRoot`, so a key press can see the current focus tree.
module Yoga.Vim.Registry
  ( Registry
  , VimAction
  , VimActionR
  , Dispatch
  , Node(..)
  , Entry
  , Key
  , Snapshot
  , useRegistry
  , register
  , snapshot
  , elementOf
  , containerElementOf
  , itemsIn
  , menuOf
  , dispatchFor
  ) where

import Prelude

import Data.Array as Array
import Data.Filterable (filterMap)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.Traversable (traverse)
import Data.Tuple.Nested ((/\))
import Data.Variant (Variant)
import Effect (Effect)
import React.Basic.Hooks (Hook, Ref, UseRef, readRef, useRef, writeRef)
import Web.DOM (Element)
import Yoga.Vim.DOM (VimElement(..), vimElementsInDocumentOrder)
import Yoga.Vim.Menu (Menu)
import Yoga.Vim.Tree (ContainerId(..), ItemId, Layout(..), Tree(..))

-- | What the library asks the app to do. Apps handle these in their reducer and may `expand` them into their own actions.
type VimAction = VimActionR ()

-- | Open version of `VimAction`, so apps can add their own actions: `VimActionR (archive :: ItemId)`.
type VimActionR r =
  ( delete :: Array ItemId
  , yank :: Array ItemId
  , change :: ItemId
  , paste :: ItemId
  , pasteBefore :: ItemId
  , activate :: ItemId
  | r
  )

type Dispatch = Variant VimAction -> Effect Unit

data Node
  = ItemNode { id :: ItemId, menu :: Effect Menu }
  | ContainerNode { id :: ContainerId, layout :: Layout, dispatch :: Effect (Maybe Dispatch) }

-- | `owner` is the item a list is drawn inside of, for lists that are the parts of one item.
type Entry = { parent :: Maybe ContainerId, owner :: Maybe ItemId, element :: Element, node :: Node }

newtype Registry = Registry (Ref (Map Key Entry))

-- | The registry as it is right now, with the tree in document order.
type Snapshot = { tree :: Tree, entries :: Map Key Entry }

-- | One registry per `vimRoot`, living as long as the root does.
useRegistry :: Hook (UseRef (Map Key Entry)) Registry
useRegistry = useRef Map.empty <#> Registry

-- | Adds an entry and returns how to remove it again.
register :: Entry -> Registry -> Effect (Effect Unit)
register entry (Registry ref) = do
  modify (Map.insert key entry)
  pure (modify (Map.delete key))
  where
  key = keyOf entry.node
  modify f = readRef ref >>= f >>> writeRef ref

snapshot :: Registry -> Effect Snapshot
snapshot (Registry ref) = do
  entries <- readRef ref
  onPage <- vimElementsInDocumentOrder
  let ordered = Array.mapMaybe (\element -> Map.lookup (keyOfElement element) entries <#> \entry -> { entry, selected: isSelected element }) onPage
  pure { tree: treeOf ordered, entries }
  where
  isSelected = case _ of
    ItemElement { selected } -> selected
    ContainerElement _ -> false

-- | The items directly inside a list, hidden ones included, with their elements.
itemsIn :: ContainerId -> Snapshot -> Array { id :: ItemId, element :: Element }
itemsIn container { entries } = Array.mapMaybe itemOf (Array.fromFoldable (Map.values entries))
  where
  itemOf entry = case entry.node of
    ItemNode { id } | entry.parent == Just container -> Just { id, element: entry.element }
    _ -> Nothing

-- | The list an item sits in, as an element.
containerElementOf :: ItemId -> Snapshot -> Maybe Element
containerElementOf id { entries } = do
  item <- Map.lookup (ItemKey id) entries
  parent <- item.parent
  Map.lookup (ContainerKey parent) entries <#> _.element

elementOf :: ItemId -> Snapshot -> Maybe Element
elementOf id { entries } = Map.lookup (ItemKey id) entries <#> _.element

menuOf :: ItemId -> Snapshot -> Effect (Maybe Menu)
menuOf id { entries } = case Map.lookup (ItemKey id) entries of
  Just { node: ItemNode { menu } } -> Just <$> menu
  _ -> pure Nothing

-- | The dispatch of the closest container around an item that has one.
dispatchFor :: ItemId -> Snapshot -> Effect (Maybe Dispatch)
dispatchFor id { entries } = do
  dispatches <- traverse dispatchOf (ancestors (Map.lookup (ItemKey id) entries >>= _.parent))
  pure (Array.head (filterMap identity dispatches))
  where
  ancestors = case _ of
    Nothing -> []
    Just parent -> case Map.lookup (ContainerKey parent) entries of
      Nothing -> []
      Just container -> Array.cons container (ancestors container.parent)
  dispatchOf container = case container.node of
    ContainerNode { dispatch } -> dispatch
    ItemNode _ -> pure Nothing

data Key = ItemKey ItemId | ContainerKey ContainerId

derive instance Eq Key
derive instance Ord Key

keyOf :: Node -> Key
keyOf = case _ of
  ItemNode { id } -> ItemKey id
  ContainerNode { id } -> ContainerKey id

keyOfElement :: VimElement -> Key
keyOfElement = case _ of
  ItemElement { id } -> ItemKey id
  ContainerElement id -> ContainerKey id

-- | Builds the tree from entries already in document order, so siblings keep their on-page order.
treeOf :: Array { entry :: Entry, selected :: Boolean } -> Tree
treeOf ordered = Container { id: ContainerId "vim-root", layout: Vertical } (childrenOf Nothing)
  where
  childrenByParent = Map.fromFoldableWith (flip (<>)) (ordered <#> \placed -> placed.entry.parent /\ [ placed ])
  childrenOf parent = Array.filter (_.entry.owner >>> isNothing) (fromMaybe [] (Map.lookup parent childrenByParent)) <#> toTree
  innerOf item = Array.filter (\placed -> placed.entry.owner == Just item) ordered <#> toTree
  toTree { entry, selected } = case entry.node of
    ItemNode { id } -> Item { id, selected, inner: innerOf id }
    ContainerNode { id, layout } -> Container { id, layout } (childrenOf (Just id))
