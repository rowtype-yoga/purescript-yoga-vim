-- | The focus highlight as one block that flies between items. Colour it by styling `.vim-focus-trail`.
module Yoga.Vim.FocusTrail (focusTrail) where

import Prelude hiding (div)

import Data.Foldable (for_, traverse_)
import Data.Maybe (Maybe(..), maybe)
import Data.Newtype (un)
import Data.Nullable (Nullable, null)
import Data.Tuple.Nested ((/\))
import Data.Time.Duration (Milliseconds(..), Seconds(..))
import Data.DateTime.Instant (unInstant)
import Effect (Effect)
import Effect.Now (now)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import React.Basic (JSX)
import React.Basic.Hooks (component, readRefMaybe, useEffectOnce, useRef)
import React.Basic.Hooks as React
import Web.DOM (Node) as DOM
import Web.DOM.Element as Element
import Web.Event.Event (EventType(..))
import Web.Event.EventTarget (addEventListener, eventListener, removeEventListener)
import Web.HTML (window)
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.Window (document, requestAnimationFrame)
import Web.HTML.Window as Window
import Yoga.React.DOM (reactRef)
import Yoga.React.DOM.HTML (div)
import Yoga.Vim.DOM (focusedItemShape)
import Yoga.Vim.Trail (Trail, advance, flyTo, hasLanded, landedOn, outline)

focusTrail :: JSX
focusTrail = focusTrailComponent unit

focusTrailComponent :: Unit -> JSX
focusTrailComponent = unsafePerformEffect do
  component "VimFocusTrail" \_ -> React.do
    elementRef <- useRef null
    useEffectOnce (animate elementRef)
    pure $ div { ref: reactRef elementRef, className: "vim-focus-trail", "aria-hidden": true } []

type Animation =
  { element :: React.Ref (Nullable DOM.Node)
  , trail :: Ref (Maybe Trail)
  , running :: Ref Boolean
  , lastFrame :: Ref Milliseconds
  }

-- | Runs frames only while the block is moving, and wakes whenever focus, keys, scrolling or resizing may have moved its target.
animate :: React.Ref (Nullable DOM.Node) -> Effect (Effect Unit)
animate element = do
  trail <- Ref.new Nothing
  running <- Ref.new false
  lastFrame <- Ref.new (Milliseconds 0.0)
  let animation = { element, trail, running, lastFrame }
  wake animation
  wakeOnChanges (wake animation)

wake :: Animation -> Effect Unit
wake animation = do
  alreadyRunning <- Ref.read animation.running
  unless alreadyRunning do
    Ref.write true animation.running
    currentTime >>= flip Ref.write animation.lastFrame
    requestFrame (frame animation)

frame :: Animation -> Effect Unit
frame animation = do
  elapsed <- timeSinceLastFrame
  target <- focusedItemShape
  previous <- Ref.read animation.trail
  let next = target <#> \{ box } -> snapWhenLanded box (maybe (landedOn box) (flyTo box >>> advance elapsed) previous)
  Ref.write next animation.trail
  draw animation.element (target <#> _.radius) next
  if maybe true hasLanded next then Ref.write false animation.running
  else requestFrame (frame animation)
  where
  timeSinceLastFrame = do
    current <- currentTime
    last <- Ref.read animation.lastFrame
    Ref.write current animation.lastFrame
    pure (Seconds (min longestStep (un Milliseconds current - un Milliseconds last) / 1000.0))
  longestStep = 50.0
  snapWhenLanded box trail = if hasLanded trail then landedOn box else trail

draw :: React.Ref (Nullable DOM.Node) -> Maybe Number -> Maybe Trail -> Effect Unit
draw elementRef radius trail = do
  node <- readRefMaybe elementRef
  for_ (node >>= Element.fromNode) (Element.setAttribute "style" style)
  where
  style = case radius, trail of
    Just cornerRadius, Just flying -> "position: fixed; inset: 0; pointer-events: none; clip-path: path('" <> outline cornerRadius flying <> "')"
    _, _ -> "display: none"

wakeOnChanges :: Effect Unit -> Effect (Effect Unit)
wakeOnChanges onChange = do
  listener <- eventListener \_ -> onChange
  documentTarget <- window >>= document <#> HTMLDocument.toEventTarget
  windowTarget <- window <#> Window.toEventTarget
  let subscriptions = [ documentTarget /\ "focusin", documentTarget /\ "focusout", documentTarget /\ "keydown", documentTarget /\ "keyup", windowTarget /\ "scroll", windowTarget /\ "resize" ]
  for_ subscriptions \(target /\ name) -> addEventListener (EventType name) listener true target
  pure (traverse_ (\(target /\ name) -> removeEventListener (EventType name) listener true target) subscriptions)

requestFrame :: Effect Unit -> Effect Unit
requestFrame effect = window >>= requestAnimationFrame effect # void

currentTime :: Effect Milliseconds
currentTime = now <#> unInstant
