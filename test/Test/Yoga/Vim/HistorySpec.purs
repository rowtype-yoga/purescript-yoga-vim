module Test.Yoga.Vim.HistorySpec where

import Prelude

import Data.Maybe (Maybe(..))
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)
import Yoga.Vim.Grammar (Count(..))
import Yoga.Vim.History (History, present, record, redo, start, undo)
import Yoga.Vim.Tree (ItemId(..))

spec :: Spec Unit
spec = describe "Yoga.Vim.History" do
  it "undo goes back one change and redo comes forward again" do
    let edited = start "a" # record nowhere "b" # record nowhere "c"
    stateOf (undo once nowhere edited) `shouldEqual` "b"
    stateOf (redo once nowhere (undo once nowhere edited)) `shouldEqual` "c"
  it "a count undoes several changes and stops at the beginning" do
    let edited = start "a" # record nowhere "b" # record nowhere "c"
    stateOf (undo (Count 2) nowhere edited) `shouldEqual` "a"
    stateOf (undo (Count 10) nowhere edited) `shouldEqual` "a"
  it "a change after undo forgets the undone future" do
    let branched = start "a" # record nowhere "b" # undo once nowhere # record nowhere "x"
    stateOf (redo once nowhere branched) `shouldEqual` "x"
  it "undo returns to where focus was before the change" do
    let edited = start "a" # record (Just (ItemId "card-2")) "b"
    (present (undo once (Just (ItemId "card-3")) edited)).focus `shouldEqual` Just (ItemId "card-2")
  it "redo returns to where focus was when undoing" do
    let undone = start "a" # record (Just (ItemId "card-2")) "b" # undo once (Just (ItemId "card-3"))
    (present (redo once Nothing undone)).focus `shouldEqual` Just (ItemId "card-3")
  where
  once = Count 1
  nowhere = Nothing
  stateOf :: History String -> String
  stateOf history = (present history).state
