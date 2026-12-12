module Test.Yoga.Vim.TrailSpec where

import Prelude

import Data.Array as Array
import Data.Maybe (fromMaybe)
import Data.Time.Duration (Seconds(..))
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)
import Yoga.Vim.Trail (Point, Trail, advance, bounds, corners, flyTo, hasLanded, landedOn, outline, outlineFrom)

spec :: Spec Unit
spec = describe "Yoga.Vim.Trail" do
  it "rests where it landed" do
    hasLanded (landedOn top) `shouldEqual` true
  it "sets off when the target moves" do
    hasLanded (flyTo below (landedOn top)) `shouldEqual` false
  it "corners leading the way arrive before the trailing ones" do
    let flying = landedOn top # flyTo below # advance (Seconds 0.05)
    let bottomLeft = corner 3 flying
    let topLeft = corner 0 flying
    ((below.bottom - bottomLeft.y) < (below.top - topLeft.y)) `shouldEqual` true
  it "corners leading the way set off first while trailing ones wait" do
    let justOff = landedOn top # flyTo below # advance (Seconds 0.01)
    (corner 0 justOff).y `shouldEqual` top.top
    ((corner 3 justOff).y > top.bottom) `shouldEqual` true
  it "the block stretches along its path while flying" do
    let flying = landedOn top # flyTo below # advance (Seconds 0.05)
    ((corner 3 flying).y - (corner 0 flying).y > 24.0) `shouldEqual` true
  it "draws a resting block with rounded corners" do
    outline 3.0 (landedOn top) `shouldEqual`
      "M0.0 3.0 Q0.0 0.0 3.0 0.0 L87.0 0.0 Q90.0 0.0 90.0 3.0 L90.0 21.0 Q90.0 24.0 87.0 24.0 L3.0 24.0 Q0.0 24.0 0.0 21.0 Z"
  it "draws sharp corners without a radius" do
    outline 0.0 (landedOn top) `shouldEqual`
      "M0.0 0.0 Q0.0 0.0 0.0 0.0 L90.0 0.0 Q90.0 0.0 90.0 0.0 L90.0 24.0 Q90.0 24.0 90.0 24.0 L0.0 24.0 Q0.0 24.0 0.0 24.0 Z"
  it "is bounded by its corners, also while stretched" do
    bounds (landedOn top) `shouldEqual` top
    let flying = landedOn top # flyTo below # advance (Seconds 0.05)
    bounds flying `shouldEqual` { left: (corner 0 flying).x, top: (corner 0 flying).y, right: (corner 2 flying).x, bottom: (corner 3 flying).y }
  it "draws the same block measured from its own corner" do
    outlineFrom { x: 30.0, y: 100.0 } 3.0 (landedOn { left: 30.0, top: 100.0, right: 120.0, bottom: 124.0 }) `shouldEqual` outline 3.0 (landedOn top)
  it "lands on the target" do
    let flown = Array.foldl (\trail _ -> advance (Seconds (1.0 / 60.0)) trail) (landedOn top # flyTo below) (Array.range 1 60)
    hasLanded flown `shouldEqual` true
  where
  top = { left: 0.0, top: 0.0, right: 90.0, bottom: 24.0 }
  below = { left: 0.0, top: 240.0, right: 90.0, bottom: 264.0 }
  corner :: Int -> Trail -> Point
  corner index trail = fromMaybe { x: 0.0, y: 0.0 } (Array.index (corners trail) index)
