-- | The focus highlight flies to the next item instead of jumping. Each corner is its own spring: corners leading the way set off first and arrive quickly, trailing corners wait a moment and take longer, so the block stretches along its path and snaps back, the way Neovide's cursor does.
module Yoga.Vim.Trail
  ( Trail
  , Rect
  , Point
  , landedOn
  , flyTo
  , advance
  , hasLanded
  , corners
  , outline
  , outlineFrom
  , bounds
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (all, maximum, minimum)
import Data.Maybe (fromMaybe)
import Data.String (joinWith)
import Data.Newtype (un)
import Data.Number (exp, sqrt)
import Data.Time.Duration (Seconds(..))
import Data.Tuple.Nested ((/\))

type Rect = { left :: Number, top :: Number, right :: Number, bottom :: Number }

type Point = { x :: Number, y :: Number }

newtype Trail = Trail { target :: Rect, corners :: Array Corner }

-- | A corner springs towards its `heading`. After a new target it keeps that heading until it `departsIn`, then turns to its `destination`.
type Corner =
  { position :: Point
  , velocity :: Point
  , heading :: Point
  , destination :: Point
  , departsIn :: Seconds
  , flightTime :: Seconds
  }

-- | Already resting on `rect`, with nothing to animate.
landedOn :: Rect -> Trail
landedOn rect = Trail { target: rect, corners: cornersOf rect <#> resting }
  where
  resting point = { position: point, velocity: still, heading: point, destination: point, departsIn: Seconds 0.0, flightTime: leadingFlight }

-- | Sets off towards `rect` from wherever the corners are now.
flyTo :: Rect -> Trail -> Trail
flyTo rect trail@(Trail current)
  | rect == current.target = trail
  | otherwise = Trail { target: rect, corners: Array.zipWith aim (cornersOf rect) (Array.zip outwards current.corners) }
      where
      travel = center rect `minus` center current.target
      aim destination (outward /\ corner) = do
        let trailing = trailingFor outward travel
        departNow corner
          { destination = destination
          , departsIn = blend (Seconds 0.0) longestWait trailing
          , flightTime = blend leadingFlight trailingFlight trailing
          }

-- | Moves every corner `elapsed` further along its spring.
advance :: Seconds -> Trail -> Trail
advance elapsed (Trail trail) = Trail trail { corners = trail.corners <#> advanceCorner elapsed }

hasLanded :: Trail -> Boolean
hasLanded (Trail trail) = all landed trail.corners
  where
  landed corner = un Seconds corner.departsIn <= 0.0 && distance corner.position corner.destination < 0.5 && length corner.velocity < 1.0

-- | The smallest rectangle around the corners, wherever the springs have stretched them.
bounds :: Trail -> Rect
bounds trail = { left: smallest xs, top: smallest ys, right: largest xs, bottom: largest ys }
  where
  xs = corners trail <#> _.x
  ys = corners trail <#> _.y
  smallest = fromMaybe 0.0 <<< minimum
  largest = fromMaybe 0.0 <<< maximum

-- | Top left, top right, bottom right, bottom left.
corners :: Trail -> Array Point
corners (Trail trail) = trail.corners <#> _.position

-- | The block as an SVG path with rounded corners. Works while it is stretched and skewed: each corner is cut back along both of its edges and joined by a curve through the corner.
outline :: Number -> Trail -> String
outline = outlineFrom still

-- | The same path, measured from `origin` instead of from the top left.
outlineFrom :: Point -> Number -> Trail -> String
outlineFrom origin radius trail = "M" <> joinWith " " (Array.mapWithIndex roundCorner points) <> " Z"
  where
  points = corners trail <#> \corner -> corner `minus` origin
  count = Array.length points
  pointAt index = fromMaybe still (Array.index points (index `mod` count))
  roundCorner index corner = do
    let before = pointAt (index + count - 1)
    let after = pointAt (index + 1)
    let entry = corner `plus` towards before corner
    let exit = corner `plus` towards after corner
    (if index == 0 then "" else "L") <> coordinates entry <> " Q" <> coordinates corner <> " " <> coordinates exit
  towards other corner = do
    let edge = other `minus` corner
    let cut = min radius (length edge / 2.0)
    if length edge < 0.001 then still else scale (cut / length edge) edge
  coordinates point = show point.x <> " " <> show point.y

-- | Waits out the rest of the corner's departure, then springs towards its destination for the remaining time.
advanceCorner :: Seconds -> Corner -> Corner
advanceCorner (Seconds elapsed) corner
  | elapsed < un Seconds corner.departsIn = (spring (Seconds elapsed) corner) { departsIn = Seconds (un Seconds corner.departsIn - elapsed) }
  | otherwise = do
      let waited = un Seconds corner.departsIn
      let departed = departNow ((spring (Seconds waited) corner) { departsIn = Seconds 0.0 })
      spring (Seconds (elapsed - waited)) departed

departNow :: Corner -> Corner
departNow corner
  | un Seconds corner.departsIn <= 0.0 = corner { heading = corner.destination }
  | otherwise = corner

-- | 0 for a corner pointing along the travel direction, 1 for one pointing straight back.
trailingFor :: Point -> Point -> Number
trailingFor outward travel
  | length travel < 0.5 = 0.5
  | otherwise = (1.0 - dot (normalised outward) (normalised travel)) / 2.0

blend :: Seconds -> Seconds -> Number -> Seconds
blend (Seconds from) (Seconds to) fraction = Seconds (from + fraction * (to - from))

leadingFlight :: Seconds
leadingFlight = Seconds 0.03

trailingFlight :: Seconds
trailingFlight = Seconds 0.06

longestWait :: Seconds
longestWait = Seconds 0.04

-- | A critically damped spring, solved exactly so any frame rate is stable. It is settled after roughly its flight time.
spring :: Seconds -> Corner -> Corner
spring (Seconds elapsed) corner = corner { position = corner.heading `plus` offset, velocity = velocity }
  where
  stiffness = 4.0 / un Seconds corner.flightTime
  decay = exp (negate stiffness * elapsed)
  away = corner.position `minus` corner.heading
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
