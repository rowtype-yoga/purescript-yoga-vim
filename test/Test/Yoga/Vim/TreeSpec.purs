module Test.Yoga.Vim.TreeSpec where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)
import Yoga.Vim.Grammar (Count(..), Motion(..), Target(..))
import Yoga.Vim.Tree (ContainerId(..), ItemId(..), Layout(..), Tree(..), allItems, covered, firstInside, itemNear, items, navigate, ownerOf, placeOf)

spec :: Spec Unit
spec = describe "Yoga.Vim.Tree" do
  describe "levels" do
    it "j on the outer level moves from card to card, past their parts" do
      navigate once Down (card "pitch") cardsWithParts `shouldEqual` Just (card "notes")
      navigate (Count 2) Down (card "pitch") cardsWithParts `shouldEqual` Just (card "plain")
    it "gg, G and l count cards, not parts" do
      navigate once Last (card "pitch") cardsWithParts `shouldEqual` Just (card "plain")
      navigate once Right (card "notes") cardsWithParts `shouldEqual` Just (card "done-2")
    it "i lands on the first part, and items without parts have no inside" do
      firstInside (card "pitch") cardsWithParts `shouldEqual` Just (card "pitch/title")
      firstInside (card "plain") cardsWithParts `shouldEqual` Nothing
    it "j inside a card walks its parts and stops at the last" do
      navigate once Down (card "pitch/title") cardsWithParts `shouldEqual` Just (card "pitch/quote")
      navigate once Down (card "pitch/quote") cardsWithParts `shouldEqual` Nothing
      navigate once Last (card "notes/title") cardsWithParts `shouldEqual` Just (card "notes/notes")
    it "l inside a card stays inside" do
      navigate once Right (card "pitch/title") cardsWithParts `shouldEqual` Nothing
    it "operators cover one level: cards outside, parts inside" do
      covered (Lines (Count 2)) (card "pitch") cardsWithParts `shouldEqual` [ card "pitch", card "notes" ]
      covered (Lines (Count 2)) (card "pitch/title") cardsWithParts `shouldEqual` [ card "pitch/title", card "pitch/quote" ]
    it "Escape goes back to the card a part belongs to" do
      ownerOf (card "notes/notes") cardsWithParts `shouldEqual` Just (card "notes")
      ownerOf (card "notes") cardsWithParts `shouldEqual` Nothing
    it "jump hints reach every level" do
      allItems cardsWithParts `shouldEqual` (card <$> [ "pitch", "pitch/title", "pitch/quote", "notes", "notes/title", "notes/notes", "plain", "done-1", "done-1/title", "done-2" ])
      items cardsWithParts `shouldEqual` (card <$> [ "pitch", "notes", "plain", "done-1", "done-2" ])
  describe "navigate" do
    it "j and k move within a column" do
      navigate once Down (card "todo-1") board `shouldEqual` Just (card "todo-2")
      navigate once Up (card "todo-2") board `shouldEqual` Just (card "todo-1")
    it "counts stop at the edge" do
      navigate (Count 10) Down (card "todo-1") board `shouldEqual` Just (card "todo-3")
    it "gg and G jump to the ends of the column" do
      navigate once Last (card "todo-1") board `shouldEqual` Just (card "todo-3")
      navigate once First (card "todo-3") board `shouldEqual` Just (card "todo-1")
    it "l moves to the same row in the next column" do
      navigate once Right (card "todo-2") board `shouldEqual` Just (card "doing-2")
    it "l clamps to the last card when the next column is shorter" do
      navigate once Right (card "doing-2") board `shouldEqual` Just (card "done-1")
    it "l skips empty columns" do
      navigate once Right (card "done-1") boardWithEmptyColumn `shouldEqual` Just (card "later-1")
    it "h at the left edge stays put" do
      navigate once Left (card "todo-1") board `shouldEqual` Nothing
    it "j at the bottom of a column leaves it for the next vertical neighbour" do
      navigate once Down (card "header") page `shouldEqual` Just (card "todo-1")
    it "k at the top of a column climbs out to the list around it" do
      navigate once Up (card "todo-1") page `shouldEqual` Just (card "header")
    it "j at the bottom of a nested list moves on in the list around it" do
      navigate once Down (card "row-2") tabbedPage `shouldEqual` Just (card "footer")
      navigate once Up (card "row-1") tabbedPage `shouldEqual` Just (card "tab-1")
    it "j from a tab goes to the top of the list below, whichever tab it was" do
      navigate once Down (card "tab-2") tabbedPage `shouldEqual` Just (card "row-1")
    it "k from below a list lands on its bottom item" do
      navigate once Up (card "footer") tabbedPage `shouldEqual` Just (card "row-2")
    it "a nested list still keeps its own items first" do
      navigate once Down (card "row-1") tabbedPage `shouldEqual` Just (card "row-2")
    it "k back up to the tabs lands on the open tab" do
      navigate once Up (card "row-1") secondTabOpen `shouldEqual` Just (card "tab-2")
    it "h and l between columns still keep the row, selected or not" do
      navigate once Right (card "todo-1") boardWithSelection `shouldEqual` Just (card "doing-1")

  describe "covered" do
    it "dd covers the focused item" do
      covered (Lines once) (card "todo-2") board `shouldEqual` cards [ "todo-2" ]
    it "2dd covers the focused item and the next one" do
      covered (Lines (Count 2)) (card "todo-2") board `shouldEqual` cards [ "todo-2", "todo-3" ]
    it "d2k covers upwards" do
      covered (Along (Count 2) Up) (card "todo-3") board `shouldEqual` cards [ "todo-1", "todo-2", "todo-3" ]
    it "dG covers to the end of the column" do
      covered (Along once Last) (card "todo-2") board `shouldEqual` cards [ "todo-2", "todo-3" ]

  describe "focus restoration" do
    it "finds the item now at the deleted item's place" do
      placeOf (card "todo-2") board `shouldEqual` Just { container: ContainerId "todo", index: 1 }
      itemNear { container: ContainerId "todo", index: 1 } board `shouldEqual` Just (card "todo-2")
    it "falls back to the previous item when the last one was deleted" do
      itemNear { container: ContainerId "doing", index: 5 } board `shouldEqual` Just (card "doing-2")
    it "falls back to the first item anywhere when the container is empty" do
      itemNear { container: ContainerId "empty", index: 0 } boardWithEmptyColumn `shouldEqual` Just (card "todo-1")

  it "items are listed in document order" do
    items board `shouldEqual` cards [ "todo-1", "todo-2", "todo-3", "doing-1", "doing-2", "done-1" ]
  where
  once = Count 1
  card = ItemId
  cards = map ItemId
  board = row "board" [ column "todo" 3, column "doing" 2, column "done" 1 ]
  boardWithEmptyColumn = row "board" [ column "todo" 3, column "done" 1, column "empty" 0, column "later" 1 ]
  page = Container { id: ContainerId "page", layout: Vertical } [ plain "header", board ]
  tabbedPage = Container { id: ContainerId "page", layout: Vertical }
    [ row "tabs" [ plain "tab-1", plain "tab-2" ]
    , column "row" 2
    , plain "footer"
    ]
  secondTabOpen = Container { id: ContainerId "page", layout: Vertical }
    [ row "tabs" [ plain "tab-1", selected "tab-2" ]
    , column "row" 2
    ]
  boardWithSelection = row "board" [ column "todo" 1, Container { id: ContainerId "doing", layout: Vertical } [ plain "doing-1", selected "doing-2" ] ]
  row id = Container { id: ContainerId id, layout: Horizontal }
  column id size = Container { id: ContainerId id, layout: Vertical } (cardsOf id size)
  cardsOf id size = if size == 0 then [] else Array.range 1 size <#> \n -> plain (id <> "-" <> show n)
  plain id = Item { id: ItemId id, selected: false, inner: [] }
  selected id = Item { id: ItemId id, selected: true, inner: [] }
  withParts id parts = Item { id: ItemId id, selected: false, inner: [ Container { id: ContainerId (id <> "-parts"), layout: Vertical } (parts <#> \name -> plain (id <> "/" <> name)) ] }
  cardsWithParts = row "board"
    [ Container { id: ContainerId "todo", layout: Vertical } [ withParts "pitch" [ "title", "quote" ], withParts "notes" [ "title", "notes" ], plain "plain" ]
    , Container { id: ContainerId "done", layout: Vertical } [ withParts "done-1" [ "title" ], plain "done-2" ]
    ]
