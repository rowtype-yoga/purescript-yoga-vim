module Yoga.Vim.Tree
  ( ItemId(..)
  , ContainerId(..)
  , Layout(..)
  , Tree(..)
  , Place
  , navigate
  , covered
  , placeOf
  , itemNear
  , items
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (findMap)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Newtype (class Newtype)
import Data.Ord (abs)
import Yoga.Vim.Grammar (Count(..), Motion(..), Target(..))

newtype ItemId = ItemId String

derive instance Newtype ItemId _
derive newtype instance Eq ItemId
derive newtype instance Ord ItemId
derive newtype instance Show ItemId

newtype ContainerId = ContainerId String

derive instance Newtype ContainerId _
derive newtype instance Eq ContainerId
derive newtype instance Ord ContainerId
derive newtype instance Show ContainerId

data Layout = Vertical | Horizontal

derive instance Eq Layout

-- | Everything that can be focused, in document order. Containers decide which motions move between their children. A `selected` item, like the open tab, is where `j` and `k` enter its container.
data Tree = Item { id :: ItemId, selected :: Boolean } | Container { id :: ContainerId, layout :: Layout } (Array Tree)

-- | Where an item sits, so focus can find its way back after the item is gone.
type Place = { container :: ContainerId, index :: Int }

-- | The item a motion lands on, starting from the focused item. At the edge of a list it carries on in the list around it, like from a table's first row up to its tabs.
navigate :: Count -> Motion -> ItemId -> Tree -> Maybe ItemId
navigate count motion focused tree = do
  crumbs <- crumbsTo focused tree
  let position = innermostIndex crumbs
  let landingIn crumb = findMap (enter (preferenceFor motion position)) (candidates crumb)
  findMap landingIn (innermostFirstAlong (axisOf motion) crumbs)
  where
  candidates crumb = do
    let size = Array.length crumb.children
    let target = clamp 0 (size - 1) (destination count motion crumb)
    Array.mapMaybe (Array.index crumb.children) (outward { from: crumb.index, target, size })

-- | The items an operator acts on, in document order.
covered :: Target -> ItemId -> Tree -> Array ItemId
covered target focused tree = fromMaybe [ focused ] do
  crumbs <- crumbsTo focused tree
  crumb <- innermostAlong (axisOf motion) crumbs
  let destinationIndex = clamp 0 (Array.length crumb.children - 1) (destination count motion crumb)
  let range = Array.slice (min crumb.index destinationIndex) (max crumb.index destinationIndex + 1) crumb.children
  pure (range >>= items)
  where
  { count, motion } = case target of
    Lines (Count lines) -> { count: Count (lines - 1), motion: Down }
    Along alongCount alongMotion -> { count: alongCount, motion: alongMotion }

placeOf :: ItemId -> Tree -> Maybe Place
placeOf focused tree = crumbsTo focused tree >>= Array.last <#> \crumb -> { container: crumb.container, index: crumb.index }

-- | The item now closest to a place, for restoring focus after its item disappeared.
itemNear :: Place -> Tree -> Maybe ItemId
itemNear place tree = case containerWithId place.container tree of
  Just children | not (Array.null (children >>= items)) ->
    findMap (Array.index children >=> enter FirstItem) (nearestFirst place.index (Array.length children))
  _ -> Array.head (items tree)

containerWithId :: ContainerId -> Tree -> Maybe (Array Tree)
containerWithId wanted = case _ of
  Item _ -> Nothing
  Container { id } children
    | id == wanted -> Just children
    | otherwise -> findMap (containerWithId wanted) children

items :: Tree -> Array ItemId
items = case _ of
  Item { id } -> [ id ]
  Container _ children -> children >>= items

type Crumb = { container :: ContainerId, layout :: Layout, children :: Array Tree, index :: Int }

crumbsTo :: ItemId -> Tree -> Maybe (Array Crumb)
crumbsTo wanted = case _ of
  Item { id } -> if id == wanted then Just [] else Nothing
  Container { id, layout } children -> do
    let withinChild index child = crumbsTo wanted child <#> Array.cons { container: id, layout, children, index }
    findMap identity (Array.mapWithIndex withinChild children)

innermostAlong :: Layout -> Array Crumb -> Maybe Crumb
innermostAlong layout crumbs = Array.findLastIndex (\crumb -> crumb.layout == layout) crumbs >>= Array.index crumbs

innermostFirstAlong :: Layout -> Array Crumb -> Array Crumb
innermostFirstAlong layout crumbs = Array.reverse (Array.filter (\crumb -> crumb.layout == layout) crumbs)

innermostIndex :: Array Crumb -> Int
innermostIndex crumbs = maybe 0 _.index (Array.last crumbs)

axisOf :: Motion -> Layout
axisOf = case _ of
  Left -> Horizontal
  Right -> Horizontal
  _ -> Vertical

destination :: Count -> Motion -> Crumb -> Int
destination (Count count) motion crumb = case motion of
  Down -> crumb.index + count
  Right -> crumb.index + count
  Up -> crumb.index - count
  Left -> crumb.index - count
  First -> 0
  Last -> Array.length crumb.children - 1

-- | Indices from `target` on to the edge, then back towards `from`, so empty containers are skipped.
outward :: { from :: Int, target :: Int, size :: Int } -> Array Int
outward { from, target, size }
  | target > from = indicesFrom target (size - 1) <> Array.reverse (indicesFrom (from + 1) (target - 1))
  | target < from = Array.reverse (indicesFrom 0 target) <> indicesFrom (target + 1) (from - 1)
  | otherwise = []

-- | Indices sorted by how close they are to `index`.
nearestFirst :: Int -> Int -> Array Int
nearestFirst index size = Array.sortWith (\candidate -> abs (candidate - index)) (indicesFrom 0 (size - 1))

indicesFrom :: Int -> Int -> Array Int
indicesFrom low high = if low > high then [] else Array.range low high

-- | Where a motion enters a container: sideways it keeps the row, downwards it starts at the top, upwards at the bottom.
selectedFirst :: Array Tree -> Array Tree
selectedFirst children = do
  let { yes: selected, no: rest } = Array.partition isSelected children
  selected <> rest

isSelected :: Tree -> Boolean
isSelected = case _ of
  Item item -> item.selected
  Container _ _ -> false

data Preference = AtIndex Int | FirstItem | LastItem | FromAbove | FromBelow

preferenceFor :: Motion -> Int -> Preference
preferenceFor motion position = case motion of
  First -> FirstItem
  Last -> LastItem
  Down -> FromAbove
  Up -> FromBelow
  Left -> AtIndex position
  Right -> AtIndex position

enter :: Preference -> Tree -> Maybe ItemId
enter preference = case _ of
  Item { id } -> Just id
  Container { layout } children -> findMap (enter preference) (preferredOrder layout children)
  where
  preferredOrder layout children = case preference of
    FirstItem -> children
    LastItem -> Array.reverse children
    FromAbove -> selectedFirst children
    FromBelow | layout == Vertical -> selectedFirst (Array.reverse children)
    FromBelow -> selectedFirst children
    AtIndex index -> do
      let at = clamp 0 (Array.length children - 1) index
      Array.mapMaybe (Array.index children) ([ at ] <> Array.filter (_ /= at) (Array.range 0 (Array.length children - 1)))
