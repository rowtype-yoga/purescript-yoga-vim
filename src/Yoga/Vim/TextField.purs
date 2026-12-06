-- | Text with vim inside vim: a CodeMirror field whose edges are part of the app's navigation.
module Yoga.Vim.TextField
  ( vimTextField
  , TextFieldProps
  ) where

import Prelude hiding (div)

import Data.Foldable (for_, traverse_)
import Data.Maybe (Maybe(..))
import Data.Nullable (null)
import Effect (Effect)
import Effect.Unsafe (unsafePerformEffect)
import React.Basic (JSX)
import React.Basic.Hooks (component, readRef, readRefMaybe, useContext, useEffect, useEffectAlways, useEffectOnce, useRef, writeRef)
import React.Basic.Hooks as React
import Web.DOM.Element as Element
import Yoga.React.DOM (reactRef)
import Yoga.React.DOM.HTML (div)
import Yoga.Vim.CodeMirror (Exit(..), destroyEditor, focusEditor, mountEditor, setValue)
import Yoga.Vim.DOM (closestItem, focusElement)
import Yoga.Vim.Grammar (Command(..), Count(..), Motion(..))
import Yoga.Vim.Scope (scopeContext)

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
          editor <- mountEditor element
            { initial: props.value
            , multiline: props.multiline
            , onChange: \text -> readRef latestProps >>= \latest -> latest.onChange text
            , onBlur: readRef latestProps >>= _.onBlur
            , onExit: leaveTowards element (scope <#> _.perform)
            }
          writeRef editorRef (Just editor)
          when props.autoFocus (focusEditor editor)
          pure (destroyEditor editor)

    useEffect props.value do
      readRef editorRef >>= traverse_ (setValue props.value)
      mempty

    pure $ div { ref: reactRef hostRef, className: "vim-text-field" } ([] :: Array JSX)

-- | Hands focus back to the surrounding item, then lets the app's navigation take the step the user asked for.
leaveTowards :: Element.Element -> Maybe (Command -> Effect Unit) -> Exit -> Effect Unit
leaveTowards host perform exit = do
  item <- closestItem (Element.toEventTarget host)
  for_ item focusElement
  for_ perform \run -> case exit of
    Leave -> pure unit
    ExitDown -> run (Move (Count 1) Down)
    ExitUp -> run (Move (Count 1) Up)
