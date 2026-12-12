-- | The focus highlight as one block that flies between items. Colour it by styling `.vim-focus-trail`.
-- |
-- | The block lives in the page, not on the screen: it is an absolutely placed element in `body`, its springs count in page
-- | coordinates, and the browser scrolls it together with the items. Scrolling never makes it lag; only a change of focus sets it flying.
-- | It sits around the focused item, and stays there while the focus is somewhere inside it, like in its text field.
module Yoga.Vim.FocusTrail (focusTrail) where

import Prelude

import Data.Foldable (for_, traverse_)
import Data.Maybe (Maybe(..), maybe)
import Data.Newtype (un)
import Data.Tuple.Nested ((/\))
import Data.Time.Duration (Milliseconds(..), Seconds(..))
import Data.DateTime.Instant (unInstant)
import Effect (Effect)
import Effect.Now (now)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import React.Basic (JSX)
import React.Basic.Hooks (component, useEffectOnce)
import React.Basic.Hooks as React
import Web.DOM.ChildNode as ChildNode
import Web.DOM.Document (createElement)
import Web.DOM.Element (Element)
import Web.DOM.Element as Element
import Web.DOM.Node (appendChild)
import Web.Event.Event (EventType(..))
import Web.Event.EventTarget (addEventListener, eventListener, removeEventListener)
import Web.HTML (window)
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.HTMLElement as HTMLElement
import Web.HTML.Window (document, requestAnimationFrame, scrollX, scrollY)
import Web.HTML.Window as Window
import Yoga.Vim.DOM (focusedItemShape)
import Yoga.Vim.Trail (Point, Rect, Trail, advance, bounds, flyTo, hasLanded, landedOn, outlineFrom)

focusTrail :: JSX
focusTrail = focusTrailComponent unit

focusTrailComponent :: Unit -> JSX
focusTrailComponent = unsafePerformEffect do
  component "VimFocusTrail" \_ -> React.do
    useEffectOnce do
      block <- createBlock
      stop <- animate block
      pure (stop *> ChildNode.remove (Element.toChildNode block))
    pure mempty

-- | A `div.vim-focus-trail` at the end of `body`, so the page is what it is placed in.
createBlock :: Effect Element
createBlock = do
  page <- window >>= document
  block <- createElement "div" (HTMLDocument.toDocument page)
  Element.setClassName "vim-focus-trail" block
  Element.setAttribute "aria-hidden" "true" block
  Element.setAttribute "style" hidden block
  HTMLDocument.body page >>= traverse_ \body -> appendChild (Element.toNode block) (HTMLElement.toNode body)
  pure block

type Animation =
  { block :: Element
  , trail :: Ref (Maybe Trail)
  , running :: Ref Boolean
  , lastFrame :: Ref Milliseconds
  }

-- | Runs frames only while the block is moving, and wakes whenever focus, keys or resizing may have moved its target.
animate :: Element -> Effect (Effect Unit)
animate block = do
  trail <- Ref.new Nothing
  running <- Ref.new false
  lastFrame <- Ref.new (Milliseconds 0.0)
  let animation = { block, trail, running, lastFrame }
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
  scrolled <- scrollOffset
  target <- focusedItemShape <#> map \shape -> shape { box = onPage scrolled shape.box }
  previous <- Ref.read animation.trail
  let next = target <#> \{ box } -> snapWhenLanded box (maybe (landedOn box) (flyTo box >>> advance elapsed) previous)
  Ref.write next animation.trail
  draw animation.block (target <#> _.radius) next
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

-- | Where the window has scrolled to, so a box on screen can be placed on the page.
scrollOffset :: Effect Point
scrollOffset = do
  w <- window
  x <- scrollX w
  y <- scrollY w
  pure { x, y }

onPage :: Point -> Rect -> Rect
onPage scrolled box = { left: box.left + scrolled.x, top: box.top + scrolled.y, right: box.right + scrolled.x, bottom: box.bottom + scrolled.y }

-- | The block is only as large as its stretched corners, and its rounded outline is cut from that.
draw :: Element -> Maybe Number -> Maybe Trail -> Effect Unit
draw block radius trail = Element.setAttribute "style" style block
  where
  style = case radius, trail of
    Just cornerRadius, Just flying -> placed cornerRadius flying
    _, _ -> hidden
  placed cornerRadius flying = do
    let area = bounds flying
    let corner = { x: area.left, y: area.top }
    "position: absolute; pointer-events: none; left: " <> px area.left <> "; top: " <> px area.top
      <> "; width: " <> px (area.right - area.left) <> "; height: " <> px (area.bottom - area.top)
      <> "; clip-path: path('" <> outlineFrom corner cornerRadius flying <> "')"
  px number = show number <> "px"

hidden :: String
hidden = "display: none"

-- | Scrolling is missing on purpose: the page carries the block along by itself.
wakeOnChanges :: Effect Unit -> Effect (Effect Unit)
wakeOnChanges onChange = do
  listener <- eventListener \_ -> onChange
  documentTarget <- window >>= document <#> HTMLDocument.toEventTarget
  windowTarget <- window <#> Window.toEventTarget
  let subscriptions = [ documentTarget /\ "focusin", documentTarget /\ "focusout", documentTarget /\ "keydown", documentTarget /\ "keyup", windowTarget /\ "resize" ]
  for_ subscriptions \(target /\ name) -> addEventListener (EventType name) listener true target
  pure (traverse_ (\(target /\ name) -> removeEventListener (EventType name) listener true target) subscriptions)

requestFrame :: Effect Unit -> Effect Unit
requestFrame effect = window >>= requestAnimationFrame effect # void

currentTime :: Effect Milliseconds
currentTime = now <#> unInstant
