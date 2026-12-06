-- | The few DOM facts the library needs. Items are marked with `data-vim-item`, so focus is real DOM focus.
module Yoga.Vim.DOM
  ( focusedItemId
  , focusedItemShape
  , Box
  , Shape
  , isTypingTarget
  , isSingleLineInput
  , isInsideCodeMirror
  , closestItem
  , firstEditableWithin
  , focusElement
  , textOf
  , isInsidePopup
  , pressKey
  , isPressable
  , press
  , scrollHalfPage
  , commandLineElement
  , commandLineHasFocus
  , statusLineElement
  , statusModeElement
  , VimElement(..)
  , vimElementsInDocumentOrder
  , Position
  , visiblePosition
  , flushSync
  , onDocumentKeydown
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Number as Number
import Data.String (Pattern(..))
import Data.String as String
import Control.Alt ((<|>))
import Data.Nullable (Nullable, toMaybe, toNullable)
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Uncurried (EffectFn1, EffectFn2, mkEffectFn1, runEffectFn1, runEffectFn2)
import Web.DOM (Element)
import Web.DOM.Element as Element
import Web.DOM.Node as Node
import Web.DOM.ParentNode (QuerySelector(..))
import Web.HTML.HTMLElement as HTMLElement
import Data.Foldable (for_)
import Yoga.Vim.Grammar (Key)
import Web.Event.EventTarget (EventTarget)
import Web.UIEvent.KeyboardEvent (KeyboardEvent)
import Yoga.Vim.Tree (ContainerId(..), ItemId(..))

-- | Where the focused item is on screen and how round its corners are. Only when the item itself has focus, not something inside it.
focusedItemShape :: Effect (Maybe Shape)
focusedItemShape = do
  active <- activeElement
  isItem <- maybe (pure false) (attribute itemAttribute >>> map isJust) active
  case active of
    Just element | isItem -> do
      box <- runEffectFn1 boundingRectImpl element
      radius <- runEffectFn1 cornerRadiusImpl element
      pure (Just { box, radius: pixels radius })
    _ -> pure Nothing
  where
  pixels written = fromMaybe 0.0 (Number.fromString (fromMaybe written (String.stripSuffix (Pattern "px") written)))

foreign import cornerRadiusImpl :: EffectFn1 Element String

type Box = { left :: Number, top :: Number, right :: Number, bottom :: Number }

type Shape = { box :: Box, radius :: Number }

focusedItemId :: Effect (Maybe ItemId)
focusedItemId = do
  active <- activeElement
  item <- join <$> traverse (closest itemSelector <<< Element.toEventTarget) active
  id <- join <$> traverse (attribute itemAttribute) item
  pure (ItemId <$> id)

-- | Typing targets keep their keys, apart from the keys that leave them.
isTypingTarget :: EventTarget -> Effect Boolean
isTypingTarget target = closest editableSelector target <#> isJust

-- | `Enter` leaves single-line inputs, like `Escape` leaves any text field.
isSingleLineInput :: EventTarget -> Effect Boolean
isSingleLineInput = runEffectFn1 isInputElementImpl

foreign import isInputElementImpl :: EffectFn1 EventTarget Boolean

-- | CodeMirror runs its own vim, and decides itself when to hand keys back.
isInsideCodeMirror :: EventTarget -> Effect Boolean
isInsideCodeMirror target = closest codeMirrorSelector target <#> isJust

closestItem :: EventTarget -> Effect (Maybe Element)
closestItem = closest itemSelector

firstEditableWithin :: Element -> Effect (Maybe Element)
firstEditableWithin element = runEffectFn2 querySelectorWithinImpl enterableSelector element <#> toMaybe

foreign import querySelectorWithinImpl :: EffectFn2 Selector Element (Nullable Element)

-- | Where text fields open vim's `:` and `/` prompt: inside the status line, like in vim.
commandLineElement :: Effect (Maybe Element)
commandLineElement = runEffectFn1 querySelectorImpl commandLineSelector <#> toMaybe

foreign import querySelectorImpl :: EffectFn1 Selector (Nullable Element)

statusLineElement :: Effect (Maybe Element)
statusLineElement = runEffectFn1 querySelectorImpl (Selector ".vim-status") <#> toMaybe

statusModeElement :: Effect (Maybe Element)
statusModeElement = runEffectFn1 querySelectorImpl (Selector ".vim-status-mode") <#> toMaybe

-- | Whether you are typing into a text field's `:` or `/` prompt.
commandLineHasFocus :: Effect Boolean
commandLineHasFocus = do
  active <- activeElement
  inside <- traverse (Element.toEventTarget >>> closest commandLineSelector) active
  pure (isJust (join inside))

focusElement :: Element -> Effect Unit
focusElement = runEffectFn1 focusElementImpl

foreign import focusElementImpl :: EffectFn1 Element Unit

-- | Items know whether they are selected, like the open tab (`aria-selected`).
data VimElement = ItemElement { id :: ItemId, selected :: Boolean } | ContainerElement ContainerId

-- | Open listboxes, menus and dialogs keep the keys while they have focus, apart from `j` and `k`, which become arrow keys.
isInsidePopup :: EventTarget -> Effect Boolean
isInsidePopup target = closest popupSelector target <#> isJust

-- | Hands a key to whatever has focus, as if it had been pressed there.
pressKey :: Key -> EventTarget -> Effect Unit
pressKey = runEffectFn2 pressKeyImpl

foreign import pressKeyImpl :: EffectFn2 Key EventTarget Unit

-- | Items that are themselves controls, like a select trigger or a checkbox. `Enter` presses them instead of activating the item.
isPressable :: Element -> Effect Boolean
isPressable = Element.matches (QuerySelector pressableSelector)

press :: Element -> Effect Unit
press element = for_ (HTMLElement.fromElement element) HTMLElement.click

-- | `Ctrl-d` and `Ctrl-u` scroll what the focused item holds, like a log in a pager, else the scrolling box around it, else the page.
scrollHalfPage :: Number -> Maybe Element -> Effect Unit
scrollHalfPage direction focused = do
  inside <- maybe (pure Nothing) (runEffectFn1 scrollableWithinImpl >>> map toMaybe) focused
  around <- maybe (pure Nothing) (runEffectFn1 closestScrollableImpl >>> map toMaybe) focused
  runEffectFn2 scrollHalfPageImpl direction (toNullable (inside <|> around))

foreign import scrollableWithinImpl :: EffectFn1 Element (Nullable Element)

foreign import closestScrollableImpl :: EffectFn1 Element (Nullable Element)

foreign import scrollHalfPageImpl :: EffectFn2 Number (Nullable Element) Unit

-- | What an item says, for `/` to match against.
textOf :: Element -> Effect String
textOf = Element.toNode >>> Node.textContent

-- | Every mounted list, row and item, in the order they appear on the page. Items hidden by a filter are left out, so motions skip them.
vimElementsInDocumentOrder :: Effect (Array VimElement)
vimElementsInDocumentOrder = do
  elements <- runEffectFn1 querySelectorAllImpl vimElementSelector
  Array.catMaybes <$> traverse vimElementOf elements
  where
  vimElementOf element = do
    item <- attribute itemAttribute element
    container <- attribute containerAttribute element
    selected <- attribute selectedAttribute element <#> (_ == Just "true")
    pure case item, container of
      Just id, _ -> Just (ItemElement { id: ItemId id, selected })
      _, Just id -> Just (ContainerElement (ContainerId id))
      _, _ -> Nothing

foreign import querySelectorAllImpl :: EffectFn1 Selector (Array Element)

type Position = { left :: Number, top :: Number }

-- | Where an element starts on screen, if any of it is in the viewport.
visiblePosition :: Element -> Effect (Maybe Position)
visiblePosition element = do
  rect <- runEffectFn1 boundingRectImpl element
  viewport <- viewportImpl
  let visible = rect.bottom > 0.0 && rect.right > 0.0 && rect.top < viewport.height && rect.left < viewport.width
  pure if visible then Just { left: rect.left, top: rect.top } else Nothing

foreign import boundingRectImpl :: EffectFn1 Element Box

foreign import viewportImpl :: Effect { width :: Number, height :: Number }

-- | Commits React updates before returning, so focus can be restored right after an action.
flushSync :: forall a. Effect a -> Effect a
flushSync = runEffectFn1 flushSyncImpl

foreign import flushSyncImpl :: forall a. EffectFn1 (Effect a) a

-- | Listens in the capture phase so vim keys win over page handlers. Returns the unsubscribe.
onDocumentKeydown :: (KeyboardEvent -> Effect Unit) -> Effect (Effect Unit)
onDocumentKeydown handler = runEffectFn1 onDocumentKeydownImpl (mkEffectFn1 handler)

foreign import onDocumentKeydownImpl :: EffectFn1 (EffectFn1 KeyboardEvent Unit) (Effect Unit)

newtype Selector = Selector String

newtype AttributeName = AttributeName String

itemSelector :: Selector
itemSelector = Selector "[data-vim-item]"

itemAttribute :: AttributeName
itemAttribute = AttributeName "data-vim-item"

selectedAttribute :: AttributeName
selectedAttribute = AttributeName "aria-selected"

containerAttribute :: AttributeName
containerAttribute = AttributeName "data-vim-container"

vimElementSelector :: Selector
vimElementSelector = Selector "[data-vim-item]:not([hidden]), [data-vim-container]"

editableSelector :: Selector
editableSelector = Selector "input, textarea, select, [contenteditable=''], [contenteditable='true'], .cm-editor"

enterableSelector :: Selector
enterableSelector = Selector "input, textarea, select, [contenteditable='true'], .cm-content"

commandLineSelector :: Selector
commandLineSelector = Selector ".vim-status-command"

popupSelector :: Selector
popupSelector = Selector "[role='listbox'], [role='menu'], [role='dialog'], [role='alertdialog']"

pressableSelector :: String
pressableSelector = "button, [role='button'], [role='combobox'], [role='checkbox'], [role='switch']"

codeMirrorSelector :: Selector
codeMirrorSelector = Selector ".cm-editor"

activeElement :: Effect (Maybe Element)
activeElement = activeElementImpl <#> toMaybe

foreign import activeElementImpl :: Effect (Nullable Element)

closest :: Selector -> EventTarget -> Effect (Maybe Element)
closest selector target = runEffectFn2 closestImpl selector target <#> toMaybe

foreign import closestImpl :: EffectFn2 Selector EventTarget (Nullable Element)

attribute :: AttributeName -> Element -> Effect (Maybe String)
attribute name element = runEffectFn2 attributeImpl name element <#> toMaybe

foreign import attributeImpl :: EffectFn2 AttributeName Element (Nullable String)
