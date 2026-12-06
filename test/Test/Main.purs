module Test.Main where

import Prelude

import Effect (Effect)
import Test.Spec.Reporter (consoleReporter)
import Test.Spec.Runner.Node (runSpecAndExitProcess)
import Test.Yoga.Vim.GrammarSpec as GrammarSpec

main :: Effect Unit
main = runSpecAndExitProcess [ consoleReporter ] do
  GrammarSpec.spec
