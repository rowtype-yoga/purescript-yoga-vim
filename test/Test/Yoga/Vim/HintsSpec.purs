module Test.Yoga.Vim.HintsSpec where

import Prelude

import Data.Array as Array
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (fail, shouldEqual)
import Yoga.Vim.Hints (HintStep(..), choose, labelsFor)
import Yoga.Vim.Tree (ItemId(..))

spec :: Spec Unit
spec = describe "Yoga.Vim.Hints" do
  it "uses single home-row letters while they suffice" do
    labelsFor 3 `shouldEqual` [ "a", "s", "d" ]
  it "switches to pairs for more items" do
    Array.take 3 (labelsFor 20) `shouldEqual` [ "aa", "as", "ad" ]
    Array.length (labelsFor 20) `shouldEqual` 20
  it "a full label chooses its item" do
    case choose "as" hints of
      Chosen item -> item `shouldEqual` ItemId "second"
      _ -> fail "expected Chosen"
  it "a prefix narrows" do
    case choose "a" hints of
      Narrowed remaining -> (remaining <#> _.item) `shouldEqual` [ ItemId "first", ItemId "second" ]
      _ -> fail "expected Narrowed"
  it "a typo ends hinting" do
    case choose "x" hints of
      NoHint -> pure unit
      _ -> fail "expected NoHint"
  where
  hints =
    [ { label: "aa", item: ItemId "first", left: 0.0, top: 0.0 }
    , { label: "as", item: ItemId "second", left: 0.0, top: 0.0 }
    , { label: "sa", item: ItemId "third", left: 0.0, top: 0.0 }
    ]
