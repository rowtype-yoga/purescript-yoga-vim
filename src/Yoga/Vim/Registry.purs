-- | Every mounted list, row and item, so a key press can see the current focus tree.
module Yoga.Vim.Registry
  ( Registry
  , VimAction
  , VimActionR
  , Dispatch
  , Node(..)
  , Entry
  , Snapshot
  , new
  , register
  , snapshot
  , elementOf
  , menuOf
  , dispatchFor
  ) where

import Prelude

import Data.Array as Array
import Data.Filterable (filterMap)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Traversable (traverse)
import Data.Variant (Variant)
import Effect (Effect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Web.DOM (Element)
import Yoga.Vim.DOM (isConnected, sortInDocumentOrder)
import Yoga.Vim.Menu (Menu)
import Yoga.Vim.Tree (ContainerId, ItemId, Layout(..), Tree(..))

-- | What the library asks the app to do. Apps handle these in their reducer and may `expand` them into their own actions.
type VimAction = VimActionR ()

-- | Open version of `VimAction`, so apps can add their own actions: `VimActionR (archive :: ItemId)`.
type VimActionR r =
  ( delete :: Array ItemId
  , yank :: Array ItemId
  , change :: ItemId
  , paste :: ItemId
  , activate :: ItemId
  | r
  )

type Dispatch = Variant VimAction -> Effect Unit

data Node
  = ItemNode { menu :: Effect Menu }
  | ContainerNode { layout :: Layout, dispatch :: Effect (Maybe Dispatch) }

type Entry = { id :: String, parent :: Maybe ContainerId, element :: Element, node :: Node }

newtype Registry = Registry (Ref (Map String Entry))

-- | The registry as it is right now, with the tree in document order.
type Snapshot = { tree :: Tree, entries :: Array Entry }

new :: Effect Registry
new = Registry <$> Ref.new Map.empty

-- | Adds an entry and returns how to remove it again.
register :: Entry -> Registry -> Effect (Effect Unit)
register entry (Registry ref) = do
  Ref.modify_ (Map.insert key entry) ref
  pure (Ref.modify_ (Map.delete key) ref)
  where
  key = keyOf entry

snapshot :: Registry -> Effect Snapshot
snapshot (Registry ref) = do
  registered <- Ref.read ref <#> Map.values >>> Array.fromFoldable
  connected <- Array.filterA (_.element >>> isConnected) registered
  entries <- sortInDocumentOrder _.element connected
  pure { tree: treeOf entries, entries }

elementOf :: ItemId -> Snapshot -> Maybe Element
elementOf id { entries } = itemEntry id entries <#> _.element

menuOf :: ItemId -> Snapshot -> Effect (Maybe Menu)
menuOf id { entries } = case itemEntry id entries of
  Just { node: ItemNode { menu } } -> Just <$> menu
  _ -> pure Nothing

-- | The dispatch of the closest container around an item that has one.
dispatchFor :: ItemId -> Snapshot -> Effect (Maybe Dispatch)
dispatchFor id { entries } = do
  dispatches <- traverse dispatchOf (ancestors (itemEntry id entries >>= _.parent))
  pure (Array.head (filterMap identity dispatches))
  where
  ancestors = case _ of
    Nothing -> []
    Just parent -> case containerEntry parent entries of
      Nothing -> []
      Just container -> Array.cons container (ancestors container.parent)
  dispatchOf container = case container.node of
    ContainerNode { dispatch } -> dispatch
    ItemNode _ -> pure Nothing

treeOf :: Array Entry -> Tree
treeOf entries = Container { id: "vim-root", layout: Vertical } (childrenOf Nothing)
  where
  childrenOf parent = Array.filter (\entry -> entry.parent == parent) entries <#> toTree
  toTree entry = case entry.node of
    ItemNode _ -> Item entry.id
    ContainerNode { layout } -> Container { id: entry.id, layout } (childrenOf (Just entry.id))

itemEntry :: ItemId -> Array Entry -> Maybe Entry
itemEntry id = Array.find \entry -> entry.id == id && isItem entry.node

containerEntry :: ContainerId -> Array Entry -> Maybe Entry
containerEntry id = Array.find \entry -> entry.id == id && not isItem entry.node

isItem :: Node -> Boolean
isItem = case _ of
  ItemNode _ -> true
  ContainerNode _ -> false

keyOf :: Entry -> String
keyOf entry = (if isItem entry.node then "item:" else "container:") <> entry.id
