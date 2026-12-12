module Test.Yoga.Vim.GrammarSpec where

import Prelude

import Data.String.CodeUnits (singleton, toCharArray)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)
import Yoga.Vim.Grammar (Command(..), Count(..), Motion(..), Operator(..), Step(..), Target(..), parse)

spec :: Spec Unit
spec = describe "Yoga.Vim.Grammar" do
  describe "motions" do
    it "j moves down once" do
      typed "j" `shouldEqual` Done (Move (Count 1) Down)
    it "a count repeats the motion" do
      typed "12k" `shouldEqual` Done (Move (Count 12) Up)
    it "gg waits for the second g" do
      typed "g" `shouldEqual` NeedMore
      typed "gg" `shouldEqual` Done (Move (Count 1) First)
    it "G jumps to the last" do
      typed "G" `shouldEqual` Done (Move (Count 1) Last)
    it "arrow keys are motions too" do
      parse [ "ArrowRight" ] `shouldEqual` Done (Move (Count 1) Right)
    it "a leading zero is not a count" do
      typed "0j" `shouldEqual` Wrong
    it "a count may contain zeros after the first digit" do
      typed "10j" `shouldEqual` Done (Move (Count 10) Down)

  describe "operators" do
    it "dd deletes the current line" do
      typed "dd" `shouldEqual` Done (Operate Delete (Lines (Count 1)))
    it "3yy yanks three lines" do
      typed "3yy" `shouldEqual` Done (Operate Yank (Lines (Count 3)))
    it "d2j deletes along a motion" do
      typed "d2j" `shouldEqual` Done (Operate Delete (Along (Count 2) Down))
    it "counts before and after the operator multiply" do
      typed "2d3j" `shouldEqual` Done (Operate Delete (Along (Count 6) Down))
    it "an operator waits for its motion" do
      typed "d" `shouldEqual` NeedMore
      typed "d2" `shouldEqual` NeedMore
      typed "dg" `shouldEqual` NeedMore
    it "dG deletes to the end" do
      typed "dG" `shouldEqual` Done (Operate Delete (Along (Count 1) Last))
    it "mixed operators are wrong" do
      typed "dy" `shouldEqual` Wrong

  describe "single keys" do
    it "reads the non-grammar commands" do
      typed "p" `shouldEqual` Done Paste
      typed "P" `shouldEqual` Done PasteBefore
      typed "i" `shouldEqual` Done EnterInsert
      typed "f" `shouldEqual` Done ShowHints
      typed "?" `shouldEqual` Done ShowHelp
      typed " " `shouldEqual` Done OpenLeader
      parse [ "Enter" ] `shouldEqual` Done Activate
    it "u, Ctrl-r and . take counts" do
      typed "3u" `shouldEqual` Done (Undo (Count 3))
      parse [ "<C-r>" ] `shouldEqual` Done (Redo (Count 1))
      typed "2." `shouldEqual` Done (Repeat (Count 2))
    it "Ctrl-d and Ctrl-u scroll half a page" do
      parse [ "<C-d>" ] `shouldEqual` Done (Scroll Down)
      parse [ "<C-u>" ] `shouldEqual` Done (Scroll Up)
    it "unknown keys are wrong" do
      typed "z" `shouldEqual` Wrong
      parse [ "Escape" ] `shouldEqual` Wrong
  where
  typed keys = parse (toCharArray keys <#> singleton)
