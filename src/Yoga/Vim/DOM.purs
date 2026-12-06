-- | The few DOM facts the library needs. Items are marked with `data-vim-item`, so focus is real DOM focus.
module Yoga.Vim.DOM
  ( focusedItemId
  , isTypingTarget
  , isSingleLineInput
  , isInsideCodeMirror
  , closestItem
  , firstEditableWithin
  , focusElement
  , isConnected
  , sortInDocumentOrder
  , Position
  , visiblePosition
  , flushSync
  , onDocumentKeydown
  ) where

import Prelude

import Data.Maybe (Maybe)
import Data.Nullable (Nullable, toMaybe)
import Effect (Effect)
import Effect.Uncurried (EffectFn1, EffectFn2, mkEffectFn1, runEffectFn1, runEffectFn2)
import Web.DOM (Element)
import Web.Event.EventTarget (EventTarget)
import Web.UIEvent.KeyboardEvent (KeyboardEvent)

focusedItemId :: Effect (Maybe String)
focusedItemId = focusedItemIdImpl <#> toMaybe

foreign import focusedItemIdImpl :: Effect (Nullable String)

-- | Typing targets keep their keys, apart from `Escape` which leaves them.
isTypingTarget :: EventTarget -> Effect Boolean
isTypingTarget = runEffectFn1 isTypingTargetImpl

foreign import isTypingTargetImpl :: EffectFn1 EventTarget Boolean

-- | `Enter` leaves single-line inputs, like `Escape` leaves any text field.
isSingleLineInput :: EventTarget -> Effect Boolean
isSingleLineInput = runEffectFn1 isSingleLineInputImpl

foreign import isSingleLineInputImpl :: EffectFn1 EventTarget Boolean

-- | CodeMirror runs its own vim, and decides itself when to hand keys back.
isInsideCodeMirror :: EventTarget -> Effect Boolean
isInsideCodeMirror = runEffectFn1 isInsideCodeMirrorImpl

foreign import isInsideCodeMirrorImpl :: EffectFn1 EventTarget Boolean

closestItem :: EventTarget -> Effect (Maybe Element)
closestItem target = runEffectFn1 closestItemImpl target <#> toMaybe

foreign import closestItemImpl :: EffectFn1 EventTarget (Nullable Element)

firstEditableWithin :: Element -> Effect (Maybe Element)
firstEditableWithin element = runEffectFn1 firstEditableWithinImpl element <#> toMaybe

foreign import firstEditableWithinImpl :: EffectFn1 Element (Nullable Element)

focusElement :: Element -> Effect Unit
focusElement = runEffectFn1 focusElementImpl

foreign import focusElementImpl :: EffectFn1 Element Unit

isConnected :: Element -> Effect Boolean
isConnected = runEffectFn1 isConnectedImpl

foreign import isConnectedImpl :: EffectFn1 Element Boolean

sortInDocumentOrder :: forall a. (a -> Element) -> Array a -> Effect (Array a)
sortInDocumentOrder = runEffectFn2 sortInDocumentOrderImpl

foreign import sortInDocumentOrderImpl :: forall a. EffectFn2 (a -> Element) (Array a) (Array a)

type Position = { left :: Number, top :: Number }

-- | Where an element starts on screen, if any of it is in the viewport.
visiblePosition :: Element -> Effect (Maybe Position)
visiblePosition element = runEffectFn1 visibleRectImpl element <#> toMaybe

foreign import visibleRectImpl :: EffectFn1 Element (Nullable Position)

-- | Commits React updates before returning, so focus can be restored right after an action.
flushSync :: Effect Unit -> Effect Unit
flushSync = runEffectFn1 flushSyncImpl

foreign import flushSyncImpl :: EffectFn1 (Effect Unit) Unit

-- | Listens in the capture phase so vim keys win over page handlers. Returns the unsubscribe.
onDocumentKeydown :: (KeyboardEvent -> Effect Unit) -> Effect (Effect Unit)
onDocumentKeydown handler = runEffectFn1 onDocumentKeydownImpl (mkEffectFn1 handler)

foreign import onDocumentKeydownImpl :: EffectFn1 (EffectFn1 KeyboardEvent Unit) (Effect Unit)
