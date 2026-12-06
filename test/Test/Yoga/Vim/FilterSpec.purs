module Test.Yoga.Vim.FilterSpec where

import Prelude

import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)
import Yoga.Vim.Filter (Edit(..), edit, matches)
import Yoga.Vim.Grammar (Command(..), Step(..), parse)

spec :: Spec Unit
spec = describe "Yoga.Vim.Filter" do
  describe "matches" do
    it "finds the query anywhere in the text" do
      matches "2.3" "v2.3.1 failed linus" `shouldEqual` true
      matches "lin" "v2.3.1 failed linus" `shouldEqual` true
    it "needs the letters together, not just in order" do
      matches "re" "write the pitch" `shouldEqual` false
      matches "231" "v2.3.1" `shouldEqual` false
    it "ignores case until the query has a capital, like smartcase" do
      matches "tui" "a TUI" `shouldEqual` true
      matches "Tui" "a TUI" `shouldEqual` false
      matches "TUI" "a TUI" `shouldEqual` true
    it "an empty query matches everything" do
      matches "" "anything" `shouldEqual` true

  describe "typing the query" do
    it "letters add to it, Backspace takes one off" do
      edit "a" "v2" `shouldEqual` Typed "v2a"
      edit "Backspace" "v2" `shouldEqual` Typed "v"
    it "Enter keeps the filter, Escape clears it" do
      edit "Enter" "v2" `shouldEqual` Kept
      edit "Escape" "v2" `shouldEqual` Cleared
    it "Backspace on an empty query clears it, like vim's prompt" do
      edit "Backspace" "" `shouldEqual` Cleared
    it "other keys do nothing" do
      edit "ArrowDown" "v2" `shouldEqual` Ignored

  it "/ starts filtering" do
    parse [ "/" ] `shouldEqual` Done StartFilter
