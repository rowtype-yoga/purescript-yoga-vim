module Test.Yoga.Vim.MenuSpec where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Class (liftEffect)
import Effect.Ref as Ref
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (fail, shouldEqual)
import Yoga.Vim.Menu (Lookup(..), Menu, action, entries, group, lookup, menu)

spec :: Spec Unit
spec = describe "Yoga.Vim.Menu" do
  it "walks into groups and runs actions" do
    ran <- runPath [ "f", "s" ] (menu [ group "f" "File" [ action "s" "Save" (pure unit) ] ]) # liftEffect
    ran `shouldEqual` true

  it "merging keeps entries from both sides" do
    let merged = (menu [ group "f" "File" [ action "s" "Save" (pure unit) ] ] <> menu [ group "f" "File" [ action "o" "Open" (pure unit) ] ])
    (entries merged # map (const unit)) `shouldEqual` [ unit ]
    opened <- runPath [ "f", "o" ] merged # liftEffect
    saved <- runPath [ "f", "s" ] merged # liftEffect
    [ opened, saved ] `shouldEqual` [ true, true ]

  it "the right side wins on the same key" do
    winner <- Ref.new "" # liftEffect
    _ <- runPath [ "a" ] (menu [ action "a" "Left" (Ref.write "left" winner) ] <> menu [ action "a" "Right" (Ref.write "right" winner) ]) # liftEffect
    Ref.read winner # liftEffect >>= shouldEqual "right"

  it "unknown keys are missing" do
    case lookup "x" (menu [ action "a" "A" (pure unit) ]) of
      Missing -> pure unit
      _ -> fail "expected Missing"

runPath :: Array String -> Menu -> Effect Boolean
runPath keys current = case Array.uncons keys of
  Nothing -> pure false
  Just { head, tail } -> case lookup head current, tail of
    Runs run, [] -> run $> true
    Opens submenu, _ -> runPath tail submenu
    _, _ -> pure false
