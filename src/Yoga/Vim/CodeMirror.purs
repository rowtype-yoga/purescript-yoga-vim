-- | A CodeMirror editor in vim mode whose edges lead back to the app.
module Yoga.Vim.CodeMirror
  ( Editor
  , Exit(..)
  , EditorConfig
  , mountEditor
  , setValue
  , focusEditor
  , destroyEditor
  ) where

import Prelude

import Effect (Effect)
import Effect.Uncurried (EffectFn1, EffectFn2, mkEffectFn1, runEffectFn1, runEffectFn2)
import Web.DOM (Element)

foreign import data Editor :: Type

-- | How the user left the editor in normal mode: `Esc` (or `Enter` in a single line) leaves, `j` on the last line goes down, `k` on the first goes up.
data Exit = Leave | ExitDown | ExitUp

derive instance Eq Exit

type EditorConfig =
  { initial :: String
  , multiline :: Boolean
  , onChange :: String -> Effect Unit
  , onExit :: Exit -> Effect Unit
  , onBlur :: Effect Unit
  }

mountEditor :: Element -> EditorConfig -> Effect Editor
mountEditor parent config = runEffectFn2 mountEditorImpl parent
  { initial: config.initial
  , multiline: config.multiline
  , onChange: mkEffectFn1 config.onChange
  , onExit: mkEffectFn1 (config.onExit <<< exitFromString)
  , onBlur: config.onBlur
  }
  where
  exitFromString = case _ of
    "down" -> ExitDown
    "up" -> ExitUp
    _ -> Leave

foreign import mountEditorImpl
  :: EffectFn2 Element
       { initial :: String
       , multiline :: Boolean
       , onChange :: EffectFn1 String Unit
       , onExit :: EffectFn1 String Unit
       , onBlur :: Effect Unit
       }
       Editor

-- | Replaces the text only when it differs, so typing never fights the app's state.
setValue :: String -> Editor -> Effect Unit
setValue value editor = runEffectFn2 setValueImpl editor value

foreign import setValueImpl :: EffectFn2 Editor String Unit

focusEditor :: Editor -> Effect Unit
focusEditor = runEffectFn1 focusEditorImpl

foreign import focusEditorImpl :: EffectFn1 Editor Unit

destroyEditor :: Editor -> Effect Unit
destroyEditor = runEffectFn1 destroyEditorImpl

foreign import destroyEditorImpl :: EffectFn1 Editor Unit
