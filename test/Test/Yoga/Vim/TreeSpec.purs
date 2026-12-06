module Test.Yoga.Vim.TreeSpec where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)
import Yoga.Vim.Grammar (Count(..), Motion(..), Target(..))
import Yoga.Vim.Tree (Layout(..), Tree(..), covered, itemNear, items, navigate, placeOf)

spec :: Spec Unit
spec = describe "Yoga.Vim.Tree" do
  describe "navigate" do
    it "j and k move within a column" do
      navigate once Down "todo-1" board `shouldEqual` Just "todo-2"
      navigate once Up "todo-2" board `shouldEqual` Just "todo-1"
    it "counts stop at the edge" do
      navigate (Count 10) Down "todo-1" board `shouldEqual` Just "todo-3"
    it "gg and G jump to the ends of the column" do
      navigate once Last "todo-1" board `shouldEqual` Just "todo-3"
      navigate once First "todo-3" board `shouldEqual` Just "todo-1"
    it "l moves to the same row in the next column" do
      navigate once Right "todo-2" board `shouldEqual` Just "doing-2"
    it "l clamps to the last card when the next column is shorter" do
      navigate once Right "doing-2" board `shouldEqual` Just "done-1"
    it "l skips empty columns" do
      navigate once Right "done-1" boardWithEmptyColumn `shouldEqual` Just "later-1"
    it "h at the left edge stays put" do
      navigate once Left "todo-1" board `shouldEqual` Nothing
    it "j at the bottom of a column leaves it for the next vertical neighbour" do
      navigate once Down "header" page `shouldEqual` Just "todo-1"

  describe "covered" do
    it "dd covers the focused item" do
      covered (Lines once) "todo-2" board `shouldEqual` [ "todo-2" ]
    it "2dd covers the focused item and the next one" do
      covered (Lines (Count 2)) "todo-2" board `shouldEqual` [ "todo-2", "todo-3" ]
    it "d2k covers upwards" do
      covered (Along (Count 2) Up) "todo-3" board `shouldEqual` [ "todo-1", "todo-2", "todo-3" ]
    it "dG covers to the end of the column" do
      covered (Along once Last) "todo-2" board `shouldEqual` [ "todo-2", "todo-3" ]

  describe "focus restoration" do
    it "finds the item now at the deleted item's place" do
      placeOf "todo-2" board `shouldEqual` Just { container: "todo", index: 1 }
      itemNear { container: "todo", index: 1 } board `shouldEqual` Just "todo-2"
    it "falls back to the previous item when the last one was deleted" do
      itemNear { container: "doing", index: 5 } board `shouldEqual` Just "doing-2"
    it "falls back to the first item anywhere when the container is empty" do
      itemNear { container: "empty", index: 0 } boardWithEmptyColumn `shouldEqual` Just "todo-1"

  it "items are listed in document order" do
    items board `shouldEqual` [ "todo-1", "todo-2", "todo-3", "doing-1", "doing-2", "done-1" ]
  where
  once = Count 1
  board = row "board" [ column "todo" 3, column "doing" 2, column "done" 1 ]
  boardWithEmptyColumn = row "board" [ column "todo" 3, column "done" 1, column "empty" 0, column "later" 1 ]
  page = Container { id: "page", layout: Vertical } [ Item "header", board ]
  row id = Container { id, layout: Horizontal }
  column id size = Container { id, layout: Vertical } (cardsOf id size)
  cardsOf id size = if size == 0 then [] else Array.range 1 size <#> \n -> Item (id <> "-" <> show n)
