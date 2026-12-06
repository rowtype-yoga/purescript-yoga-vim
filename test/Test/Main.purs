module Test.Main where

import Prelude

import Effect (Effect)
import Test.Spec.Reporter (consoleReporter)
import Test.Spec.Runner.Node (runSpecAndExitProcess)
import Test.Yoga.Vim.FilterSpec as FilterSpec
import Test.Yoga.Vim.GrammarSpec as GrammarSpec
import Test.Yoga.Vim.HintsSpec as HintsSpec
import Test.Yoga.Vim.HistorySpec as HistorySpec
import Test.Yoga.Vim.MenuSpec as MenuSpec
import Test.Yoga.Vim.TrailSpec as TrailSpec
import Test.Yoga.Vim.TreeSpec as TreeSpec

main :: Effect Unit
main = runSpecAndExitProcess [ consoleReporter ] do
  GrammarSpec.spec
  TreeSpec.spec
  MenuSpec.spec
  HintsSpec.spec
  HistorySpec.spec
  TrailSpec.spec
  FilterSpec.spec
