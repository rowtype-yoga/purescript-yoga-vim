-- | Small motions that say something happened: the mode label pops when the mode changes, a list settles after `dd`, the status line shakes its head at a key that means nothing.
-- | They only move what they talk about, never the page, and they all stay still for people who ask for reduced motion.
module Yoga.Vim.Juice
  ( pop
  , settle
  , shake
  ) where

import Prelude

import Data.Time.Duration (Milliseconds(..))
import Effect (Effect)
import Effect.Uncurried (EffectFn3, runEffectFn3)
import Web.DOM (Element)

-- | The mode changed.
pop :: Element -> Effect Unit
pop = animate (Milliseconds 160.0) [ scaled 1.18, scaled 1.0 ]

-- | Items left the list, and the rest falls into place.
settle :: Element -> Effect Unit
settle = animate (Milliseconds 180.0) [ shiftedDown 3.0, shiftedDown 0.0 ]

-- | That key means nothing here.
shake :: Element -> Effect Unit
shake = animate (Milliseconds 220.0) (shiftedRight <$> [ 0.0, -4.0, 4.0, -3.0, 2.0, 0.0 ])

type Keyframe = { transform :: String }

scaled :: Number -> Keyframe
scaled factor = { transform: "scale(" <> show factor <> ")" }

shiftedDown :: Number -> Keyframe
shiftedDown pixels = { transform: "translateY(" <> show pixels <> "px)" }

shiftedRight :: Number -> Keyframe
shiftedRight pixels = { transform: "translateX(" <> show pixels <> "px)" }

animate :: Milliseconds -> Array Keyframe -> Element -> Effect Unit
animate duration keyframes element = do
  still <- prefersReducedMotion
  unless still (runEffectFn3 animateImpl element keyframes duration)

foreign import animateImpl :: EffectFn3 Element (Array Keyframe) Milliseconds Unit

foreign import prefersReducedMotion :: Effect Boolean
