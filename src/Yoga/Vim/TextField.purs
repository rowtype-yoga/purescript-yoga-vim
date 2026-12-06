-- | Text with vim inside vim: a CodeMirror field whose edges are part of the app's navigation.
module Yoga.Vim.TextField
  ( vimTextField
  , TextFieldProps
  , Exit(..)
  , exitFor
  ) where

import Prelude hiding (div)

import Data.Foldable (for_, traverse_)
import Data.Maybe (Maybe(..), maybe)
import Data.Newtype (wrap)
import Data.Nullable (null)
import Effect (Effect)
import Effect.Unsafe (unsafePerformEffect)
import React.Basic (JSX)
import React.Basic.Hooks (component, readRef, readRefMaybe, useContext, useEffect, useEffectAlways, useEffectOnce, useRef, writeRef)
import React.Basic.Hooks as React
import Web.DOM (Element)
import Web.DOM.Element as Element
import Web.Event.Event (preventDefault)
import Web.UIEvent.KeyboardEvent (KeyboardEvent, altKey, ctrlKey, key, metaKey, toEvent)
import Yoga.React.DOM (reactRef)
import Yoga.React.DOM.HTML (div)
import Yoga.Vim.CodeMirror (Cursor, Editor, VimMode(..), VimStatus, cursor, defaultKeymapExtension, destroyEditor, documentText, drawSelectionExtension, enterInsertMode, focusEditor, gridThemeExtension, hasFocus, historyExtension, keydownFirst, lineWrappingExtension, mountEditor, onDocChange, onFocusChange, onVimModeChange, replaceDocument, singleLineExtension, vimExtension, vimStatus)
import Yoga.Vim.DOM (closestItem, focusElement)
import Yoga.Vim.Grammar (Command(..), Count(..), Key, Motion(..))
import Yoga.Vim.Scope (Scope, scopeContext)

type TextFieldProps =
  { value :: String
  , onChange :: String -> Effect Unit
  , onBlur :: Effect Unit
  , multiline :: Boolean
  , autoFocus :: Boolean
  }

-- | Put it inside a `vimItem`. `i` enters it, `Esc` in normal mode returns to the item, and `j`/`k` at its edges move on to the neighbouring items.
vimTextField :: TextFieldProps -> JSX
vimTextField = unsafePerformEffect do
  component "VimTextField" \props -> React.do
    scope <- useContext scopeContext
    hostRef <- useRef null
    editorRef <- useRef Nothing
    latestProps <- useRef props
    useEffectAlways (writeRef latestProps props $> mempty)

    useEffectOnce do
      host <- readRefMaybe hostRef <#> (_ >>= Element.fromNode)
      case host of
        Nothing -> mempty
        Just element -> do
          editor <- mountWithin element scope latestProps props editorRef
          when props.autoFocus (focusEditor editor)
          pure (destroyEditor editor)

    useEffect props.value do
      readRef editorRef >>= traverse_ (showValue props.value)
      mempty

    pure $ div { ref: reactRef hostRef, className: "vim-text-field" } ([] :: Array JSX)

-- | How the user leaves the field.
data Exit = Leave | ExitDown | ExitUp

derive instance Eq Exit

-- | Leaves on `Enter` in a single line, and in normal mode with nothing half typed on `Esc`, `j` in the last line or `k` in the first.
exitFor :: { singleLine :: Boolean, pressed :: Key, withModifier :: Boolean, status :: VimStatus, cursor :: Cursor } -> Maybe Exit
exitFor situation
  | situation.singleLine && situation.pressed == "Enter" = Just Leave
  | situation.withModifier || situation.status.pending || situation.status.mode /= VimNormal = Nothing
  | otherwise = case situation.pressed of
      "Escape" -> Just Leave
      "j" | situation.cursor.line == situation.cursor.lastLine -> Just ExitDown
      "k" | situation.cursor.line == firstLine -> Just ExitUp
      _ -> Nothing
  where
  firstLine = wrap 1

mountWithin :: Element -> Maybe Scope -> React.Ref TextFieldProps -> TextFieldProps -> React.Ref (Maybe Editor) -> Effect Editor
mountWithin host scope latestProps props editorRef = do
  editor <- mountEditor host props.value extensions
  writeRef editorRef (Just editor)
  onVimModeChange (reportModeOf editor) editor
  pure editor
  where
  extensions =
    [ keydownFirst \event -> readRef editorRef >>= maybe (pure false) (leaveOn event)
    , vimExtension
    , historyExtension
    , drawSelectionExtension
    , defaultKeymapExtension
    , if props.multiline then lineWrappingExtension else singleLineExtension
    , gridThemeExtension
    , onDocChange \text -> readRef latestProps >>= \latest -> latest.onChange text
    , onFocusChange \focused -> readRef editorRef >>= traverse_ (focusChanged focused)
    ]

  leaveOn :: KeyboardEvent -> Editor -> Effect Boolean
  leaveOn event editor = do
    status <- vimStatus editor
    position <- cursor editor
    let withModifier = ctrlKey event || metaKey event || altKey event
    case exitFor { singleLine: not props.multiline, pressed: key event, withModifier, status, cursor: position } of
      Nothing -> pure false
      Just exit -> preventDefault (toEvent event) *> leave exit $> true

  leave exit = do
    item <- closestItem (Element.toEventTarget host)
    for_ item focusElement
    for_ scope \{ perform } -> case exit of
      Leave -> pure unit
      ExitDown -> perform (Move (Count 1) Down)
      ExitUp -> perform (Move (Count 1) Up)

  -- Empty fields have nothing to do in normal mode, so they start in insert mode.
  focusChanged focused editor = do
    if focused then do
      text <- documentText editor
      status <- vimStatus editor
      when (text == "" && status.mode /= VimInsert) (enterInsertMode editor)
      reportModeOf editor
    else do
      report Nothing
      readRef latestProps >>= _.onBlur

  reportModeOf editor = do
    focused <- hasFocus editor
    status <- vimStatus editor
    when focused (report (Just status.mode))

  report mode = for_ scope \{ reportTextMode } -> reportTextMode mode

-- | Replaces the text only when the app's value differs, so typing never fights the app's state.
showValue :: String -> Editor -> Effect Unit
showValue value editor = do
  shown <- documentText editor
  when (shown /= value) (replaceDocument value editor)
