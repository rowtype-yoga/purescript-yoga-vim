-- | A CodeMirror editor running its own vim. Only building blocks live here; `Yoga.Vim.TextField` decides what they do.
module Yoga.Vim.CodeMirror
  ( Editor
  , Extension
  , VimMode(..)
  , VimStatus
  , mountEditor
  , vimExtension
  , historyExtension
  , defaultKeymapExtension
  , drawSelectionExtension
  , bottomPanelsIn
  , lineWrappingExtension
  , singleLineExtension
  , gridThemeExtension
  , keydownFirst
  , onDocChange
  , onFocusChange
  , onVimModeChange
  , vimStatus
  , enterInsertMode
  , documentText
  , replaceDocument
  , hasFocus
  , focusEditor
  , destroyEditor
  , editorWithin
  , typeKeys
  , placeholderExtension
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe, isJust)
import Data.Nullable (Nullable, toMaybe)
import Effect (Effect)
import Effect.Uncurried (EffectFn1, EffectFn2, EffectFn3, mkEffectFn1, runEffectFn1, runEffectFn2, runEffectFn3)
import Web.DOM (Element)
import Web.UIEvent.KeyboardEvent (KeyboardEvent)

foreign import data Editor :: Type

foreign import data Extension :: Type

-- | `VimCommand` is the field's `:` or `/` prompt, which lives in the status line.
data VimMode = VimNormal | VimInsert | VimVisual | VimCommand

derive instance Eq VimMode

-- | Which vim mode the editor is in, and whether a command is half typed (`d`, `2`, `g`).
type VimStatus = { mode :: VimMode, pending :: Boolean }

mountEditor :: Element -> String -> Array Extension -> Effect Editor
mountEditor = runEffectFn3 mountEditorImpl

foreign import mountEditorImpl :: EffectFn3 Element String (Array Extension) Editor

foreign import vimExtension :: Extension

foreign import historyExtension :: Extension

foreign import defaultKeymapExtension :: Extension

foreign import drawSelectionExtension :: Extension

-- | Panels like vim's `:` and `/` prompt open inside `container` instead of under the editor.
bottomPanelsIn :: Element -> Extension
bottomPanelsIn = bottomPanelsInImpl

foreign import bottomPanelsInImpl :: Element -> Extension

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

-- | The editor whose DOM sits inside `element`, if there is one.
editorWithin :: Element -> Effect (Maybe Editor)
editorWithin element = runEffectFn1 editorWithinImpl element <#> toMaybe

foreign import editorWithinImpl :: EffectFn1 Element (Nullable Editor)

-- | Types the keys into the editor's vim, as if they had been pressed there.
typeKeys :: Array String -> Editor -> Effect Unit
typeKeys keys editor = runEffectFn2 typeKeysImpl editor keys

foreign import typeKeysImpl :: EffectFn2 Editor (Array String) Unit

-- | Shown while the editor is empty.
placeholderExtension :: String -> Extension
placeholderExtension = placeholderImpl

foreign import placeholderImpl :: String -> Extension
