-- | The focus highlight flies to the next item instead of jumping. Each corner is its own spring: corners leading the way arrive quickly, trailing corners take longer, so the block stretches along its path and snaps back, the way Neovide's cursor does.
module Yoga.Vim.Trail
  ( Trail
  , Rect
  , Point
  , landedOn
  , flyTo
  , advance
  , hasLanded
  , corners
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (all)
import Data.Newtype (un)
import Data.Number (exp, sqrt)
import Data.Time.Duration (Seconds(..))
import Data.Tuple.Nested ((/\))

type Rect = { left :: Number, top :: Number, right :: Number, bottom :: Number }

type Point = { x :: Number, y :: Number }

newtype Trail = Trail { target :: Rect, corners :: Array Corner }

type Corner = { position :: Point, velocity :: Point, target :: Point, flightTime :: Seconds }

-- | Already resting on `rect`, with nothing to animate.
landedOn :: Rect -> Trail
landedOn rect = Trail { target: rect, corners: cornersOf rect <#> resting }
  where
  resting point = { position: point, velocity: still, target: point, flightTime: leadingFlight }

-- | Sets off towards `rect` from wherever the corners are now.
flyTo :: Rect -> Trail -> Trail
flyTo rect trail@(Trail current)
  | rect == current.target = trail
  | otherwise = Trail { target: rect, corners: Array.zipWith aim (cornersOf rect) (Array.zip outwards current.corners) }
      where
      travel = center rect `minus` center current.target
      aim destination (outward /\ corner) = corner { target = destination, flightTime = flightTimeFor outward travel }

-- | Moves every corner `elapsed` further along its spring.
advance :: Seconds -> Trail -> Trail
advance elapsed (Trail trail) = Trail trail { corners = trail.corners <#> springTowardsTarget elapsed }

hasLanded :: Trail -> Boolean
hasLanded (Trail trail) = all landed trail.corners
  where
  landed corner = distance corner.position corner.target < 0.5 && length corner.velocity < 1.0

-- | Top left, top right, bottom right, bottom left.
corners :: Trail -> Array Point
corners (Trail trail) = trail.corners <#> _.position

-- | A corner pointing along the travel direction leads; one pointing away trails.
flightTimeFor :: Point -> Point -> Seconds
flightTimeFor outward travel
  | length travel < 0.5 = middleFlight
  | otherwise = do
      let alignment = dot (normalised outward) (normalised travel)
      let trailing = (1.0 - alignment) / 2.0
      Seconds (un Seconds leadingFlight + trailing * (un Seconds trailingFlight - un Seconds leadingFlight))

leadingFlight :: Seconds
leadingFlight = Seconds 0.03

trailingFlight :: Seconds
trailingFlight = Seconds 0.09

middleFlight :: Seconds
middleFlight = Seconds 0.05

-- | A critically damped spring, solved exactly so any frame rate is stable. It is settled after roughly its flight time.
springTowardsTarget :: Seconds -> Corner -> Corner
springTowardsTarget (Seconds elapsed) corner = corner { position = corner.target `plus` offset, velocity = velocity }
  where
  stiffness = 4.0 / un Seconds corner.flightTime
  decay = exp (negate stiffness * elapsed)
  away = corner.position `minus` corner.target
  momentum = corner.velocity `plus` scale stiffness away
  offset = scale decay (away `plus` scale elapsed momentum)
  velocity = scale decay (corner.velocity `minus` scale (stiffness * elapsed) momentum)

cornersOf :: Rect -> Array Point
cornersOf rect =
  [ { x: rect.left, y: rect.top }
  , { x: rect.right, y: rect.top }
  , { x: rect.right, y: rect.bottom }
  , { x: rect.left, y: rect.bottom }
  ]

outwards :: Array Point
outwards = [ { x: -1.0, y: -1.0 }, { x: 1.0, y: -1.0 }, { x: 1.0, y: 1.0 }, { x: -1.0, y: 1.0 } ]

center :: Rect -> Point
center rect = { x: (rect.left + rect.right) / 2.0, y: (rect.top + rect.bottom) / 2.0 }

still :: Point
still = { x: 0.0, y: 0.0 }

plus :: Point -> Point -> Point
plus a b = { x: a.x + b.x, y: a.y + b.y }

minus :: Point -> Point -> Point
minus a b = { x: a.x - b.x, y: a.y - b.y }

scale :: Number -> Point -> Point
scale factor point = { x: factor * point.x, y: factor * point.y }

dot :: Point -> Point -> Number
dot a b = a.x * b.x + a.y * b.y

length :: Point -> Number
length point = sqrt (dot point point)

distance :: Point -> Point -> Number
distance a b = length (a `minus` b)

normalised :: Point -> Point
normalised point = scale (1.0 / length point) point
