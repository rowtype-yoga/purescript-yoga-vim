-- | A CodeMirror editor running its own vim. Only building blocks live here; `Yoga.Vim.TextField` decides what they do.
module Yoga.Vim.CodeMirror
  ( Editor
  , Extension
  , VimMode(..)
  , VimStatus
  , LineNumber(..)
  , Cursor
  , mountEditor
  , vimExtension
  , historyExtension
  , defaultKeymapExtension
  , drawSelectionExtension
  , lineWrappingExtension
  , singleLineExtension
  , gridThemeExtension
  , keydownFirst
  , onDocChange
  , onFocusChange
  , onVimModeChange
  , vimStatus
  , enterInsertMode
  , cursor
  , documentText
  , replaceDocument
  , hasFocus
  , focusEditor
  , destroyEditor
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (isJust)
import Data.Newtype (class Newtype)
import Data.Nullable (Nullable, toMaybe)
import Effect (Effect)
import Effect.Uncurried (EffectFn1, EffectFn2, EffectFn3, mkEffectFn1, runEffectFn1, runEffectFn2, runEffectFn3)
import Web.DOM (Element)
import Web.UIEvent.KeyboardEvent (KeyboardEvent)

foreign import data Editor :: Type

foreign import data Extension :: Type

data VimMode = VimNormal | VimInsert | VimVisual

derive instance Eq VimMode

-- | Which vim mode the editor is in, and whether a command is half typed (`d`, `2`, `g`).
type VimStatus = { mode :: VimMode, pending :: Boolean }

newtype LineNumber = LineNumber Int

derive instance Newtype LineNumber _
derive newtype instance Eq LineNumber
derive newtype instance Ord LineNumber

-- | The line the cursor is on and the last line of the document.
type Cursor = { line :: LineNumber, lastLine :: LineNumber }

mountEditor :: Element -> String -> Array Extension -> Effect Editor
mountEditor = runEffectFn3 mountEditorImpl

foreign import mountEditorImpl :: EffectFn3 Element String (Array Extension) Editor

foreign import vimExtension :: Extension

foreign import historyExtension :: Extension

foreign import defaultKeymapExtension :: Extension

foreign import drawSelectionExtension :: Extension

foreign import lineWrappingExtension :: Extension

foreign import singleLineExtension :: Extension

foreign import gridThemeExtension :: Extension

-- | Sees keys before vim does. Returning `true` means the key was taken and vim never sees it.
keydownFirst :: (KeyboardEvent -> Effect Boolean) -> Extension
keydownFirst handler = keydownFirstImpl (mkEffectFn1 handler)

foreign import keydownFirstImpl :: EffectFn1 KeyboardEvent Boolean -> Extension

onDocChange :: (String -> Effect Unit) -> Extension
onDocChange handler = onDocChangeImpl (mkEffectFn1 handler)

foreign import onDocChangeImpl :: EffectFn1 String Unit -> Extension

-- | Called with whether the editor has focus now.
onFocusChange :: (Boolean -> Effect Unit) -> Extension
onFocusChange handler = onFocusChangeImpl (mkEffectFn1 handler)

foreign import onFocusChangeImpl :: EffectFn1 Boolean Unit -> Extension

onVimModeChange :: Effect Unit -> Editor -> Effect Unit
onVimModeChange handler editor = runEffectFn2 onVimModeChangeImpl editor handler

foreign import onVimModeChangeImpl :: EffectFn2 Editor (Effect Unit) Unit

vimStatus :: Editor -> Effect VimStatus
vimStatus editor = runEffectFn1 vimStateImpl editor <#> \state ->
  { mode: modeOf state, pending: isPending state }
  where
  modeOf state
    | state.insertMode = VimInsert
    | state.visualMode = VimVisual
    | otherwise = VimNormal
  isPending state = isJust (toMaybe state.operator)
    || not (Array.null state.keyBuffer)
    || not (Array.null state.prefixRepeat)
    || not (Array.null state.motionRepeat)

foreign import vimStateImpl
  :: EffectFn1 Editor
       { insertMode :: Boolean
       , visualMode :: Boolean
       , operator :: Nullable String
       , keyBuffer :: Array String
       , prefixRepeat :: Array String
       , motionRepeat :: Array String
       }

enterInsertMode :: Editor -> Effect Unit
enterInsertMode = runEffectFn1 enterInsertModeImpl

foreign import enterInsertModeImpl :: EffectFn1 Editor Unit

cursor :: Editor -> Effect Cursor
cursor editor = runEffectFn1 cursorImpl editor <#> \{ line, lineCount } ->
  { line: LineNumber line, lastLine: LineNumber lineCount }

foreign import cursorImpl :: EffectFn1 Editor { line :: Int, lineCount :: Int }

documentText :: Editor -> Effect String
documentText = runEffectFn1 documentTextImpl

foreign import documentTextImpl :: EffectFn1 Editor String

replaceDocument :: String -> Editor -> Effect Unit
replaceDocument text editor = runEffectFn2 replaceDocumentImpl editor text

foreign import replaceDocumentImpl :: EffectFn2 Editor String Unit

hasFocus :: Editor -> Effect Boolean
hasFocus = runEffectFn1 hasFocusImpl

foreign import hasFocusImpl :: EffectFn1 Editor Boolean

focusEditor :: Editor -> Effect Unit
focusEditor = runEffectFn1 focusEditorImpl

foreign import focusEditorImpl :: EffectFn1 Editor Unit

destroyEditor :: Editor -> Effect Unit
destroyEditor = runEffectFn1 destroyEditorImpl

foreign import destroyEditorImpl :: EffectFn1 Editor Unit
