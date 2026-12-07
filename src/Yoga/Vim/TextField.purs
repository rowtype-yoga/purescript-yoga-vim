-- | Text with vim inside vim: a CodeMirror field whose edges are part of the app's navigation.
module Yoga.Vim.TextField
  ( vimTextField
  , TextFieldProps
  , leavesOn
  ) where

import Prelude hiding (div)

import Data.Array as Array
import Data.Foldable (for_, traverse_)
import Data.Maybe (Maybe(..), maybe)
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
import Yoga.Vim.CodeMirror (Editor, VimMode(..), VimStatus, bottomPanelsIn, defaultKeymapExtension, destroyEditor, documentText, drawSelectionExtension, enterInsertMode, focusEditor, gridThemeExtension, hasFocus, historyExtension, keydownFirst, lineWrappingExtension, mountEditor, onDocChange, onFocusChange, onVimModeChange, placeholderExtension, replaceDocument, singleLineExtension, vimExtension, vimStatus)
import Yoga.Vim.DOM (closestItem, commandLineElement, commandLineHasFocus, focusElement)
import Yoga.Vim.Grammar (Key)
import Yoga.Vim.Scope (Scope, scopeContext)

type TextFieldProps =
  { value :: String
  , onChange :: String -> Effect Unit
  , onBlur :: Effect Unit
  , multiline :: Boolean
  , autoFocus :: Boolean
  , placeholder :: String
  }

-- | Put it inside a `vimItem`. `i` or `Enter` enter it, keys the app has no use for (`A`, `ciw`, `x`) go straight into its vim, `Esc` in normal mode returns to the item, and `j`/`k` at its edges move on to the neighbouring items.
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

-- | Leaves on `Enter` in a single line, and on `Esc` in normal mode with nothing half typed. `j` and `k` always stay in the text.
leavesOn :: { singleLine :: Boolean, pressed :: Key, withModifier :: Boolean, status :: VimStatus } -> Boolean
leavesOn situation
  | situation.singleLine && situation.pressed == "Enter" = true
  | situation.withModifier || situation.status.pending || situation.status.mode /= VimNormal = false
  | otherwise = situation.pressed == "Escape"

mountWithin :: Element -> Maybe Scope -> React.Ref TextFieldProps -> TextFieldProps -> React.Ref (Maybe Editor) -> Effect Editor
mountWithin host scope latestProps props editorRef = do
  commandLine <- commandLineElement
  editor <- mountEditor host props.value (extensions <> (commandLine <#> bottomPanelsIn # Array.fromFoldable))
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
    , placeholderExtension props.placeholder
    , onDocChange \text -> readRef latestProps >>= \latest -> latest.onChange text
    , onFocusChange \focused -> readRef editorRef >>= traverse_ (focusChanged focused)
    ]

  leaveOn :: KeyboardEvent -> Editor -> Effect Boolean
  leaveOn event editor = do
    status <- vimStatus editor
    let withModifier = ctrlKey event || metaKey event || altKey event
    if leavesOn { singleLine: not props.multiline, pressed: key event, withModifier, status } then preventDefault (toEvent event) *> backToItem $> true
    else pure false

  backToItem = closestItem (Element.toEventTarget host) >>= traverse_ focusElement

  -- Empty fields have nothing to do in normal mode, so they start in insert mode.
  focusChanged focused editor = do
    if focused then do
      text <- documentText editor
      status <- vimStatus editor
      when (text == "" && status.mode /= VimInsert && not status.pending) (enterInsertMode editor)
      reportModeOf editor
    else do
      prompting <- commandLineHasFocus
      if prompting then report (Just VimCommand)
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
