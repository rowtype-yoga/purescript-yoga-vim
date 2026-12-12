-- | What vim shows on top of the app: the status line, the which-key panel, link hints and the `?` help.
module Yoga.Vim.Overlay (overlays, modeLabel) where

import Prelude hiding (div)

import Data.Maybe (Maybe(..))
import Data.Tuple.Nested ((/\))
import Data.String (joinWith)
import React.Basic (JSX, fragment)
import Yoga.React.DOM (css, text)
import Yoga.React.DOM.HTML (div, span)
import Yoga.Vim.CodeMirror (VimMode(..))
import Yoga.Vim.Engine (Mode(..))
import Yoga.Vim.Filter (Filter)
import Yoga.Vim.Grammar (Key)
import Yoga.Vim.Hints (Hint)
import Yoga.Vim.Menu (EntryView(..), Menu, entries, view)

-- | `textMode` is the vim mode of the focused text field, if one has focus. `filter` is the list filter `/` left in place.
overlays :: Mode -> Maybe VimMode -> Maybe Filter -> JSX
overlays mode textMode filter = fragment [ panelFor mode, statusLine mode textMode filter ]

-- | The name of the mode, as the status line shows it.
modeLabel :: Mode -> Maybe VimMode -> String
modeLabel mode textMode = case textMode, mode of
  Just VimInsert, _ -> "TEXT INSERT"
  Just VimVisual, _ -> "TEXT VISUAL"
  Just VimNormal, _ -> "TEXT NORMAL"
  Just VimCommand, _ -> "TEXT COMMAND"
  Nothing, Filtering _ -> "FILTER"
  Nothing, Confirming _ -> "CONFIRM"
  Nothing, Normal _ -> "NORMAL"
  Nothing, Leader _ _ -> "LEADER"
  Nothing, Hinting _ _ -> "HINT"
  Nothing, Helping _ -> "HELP"

-- | Shows which of the two vims has the keys: the app's, or the text field's.
statusLine :: Mode -> Maybe VimMode -> Maybe Filter -> JSX
statusLine mode textMode filter = div { className: "vim-status" }
  [ span { className: "vim-status-mode" } (text (modeLabel mode textMode))
  , span { className: "vim-status-command" } ([] :: Array JSX)
  , span { className: "vim-status-keys" } (text typed)
  , span { className: "vim-status-filter" } (text filterShown)
  , span { className: "vim-status-help" } (text "? for help")
  ]
  where
  filterShown = case mode, filter of
    Filtering _, _ -> ""
    _, Just { query } -> "/" <> query <> "  Esc clears"
    _, Nothing -> ""
  typed = case textMode, mode of
    Just _, _ -> ""
    Nothing, Filtering { query } -> "/" <> query <> "▏"
    Nothing, Confirming { question } -> question <> "  y/n"
    Nothing, Normal pending -> showKeys pending
    Nothing, Leader path _ -> showKeys ([ " " ] <> path)
    Nothing, Hinting typedHint _ -> typedHint
    Nothing, Helping _ -> ""

panelFor :: Mode -> JSX
panelFor = case _ of
  Normal _ -> mempty
  Leader _ current -> whichKey current
  Hinting _ hints -> fragment (hints <#> hintBadge)
  Helping leader -> help leader
  Filtering _ -> mempty
  Confirming _ -> mempty

whichKey :: Menu -> JSX
whichKey current = div { className: "vim-which-key" } (entries current <#> view >>> entryRow)

hintBadge :: Hint -> JSX
hintBadge hint = span
  { className: "vim-hint"
  , style: css { left: show hint.left <> "px", top: show hint.top <> "px" }
  }
  (text hint.label)

help :: Menu -> JSX
help leader = div { className: "vim-help" }
  [ div { className: "vim-help-section" } ([ heading "Move" ] <> (motions <#> binding))
  , div { className: "vim-help-section" } ([ heading "Act" ] <> (actions <#> binding))
  , div { className: "vim-help-section" } [ heading "SPC", menuTree leader ]
  ]
  where
  heading title = div { className: "vim-help-heading" } (text title)
  binding (keys /\ label) = div { className: "vim-entry" } [ keyCap keys, span {} (text label) ]
  motions =
    [ "j k" /\ "down, up"
    , "h l" /\ "left, right"
    , "gg G" /\ "first, last"
    , "3j" /\ "counts repeat"
    , "f" /\ "jump with hints"
    , "/" /\ "filter this list"
    , "C-d C-u" /\ "scroll half a page"
    ]
  actions =
    [ "dd 3dd d2j" /\ "delete"
    , "yy" /\ "yank"
    , "p" /\ "paste after"
    , "P" /\ "paste before"
    , "cc" /\ "edit"
    , "i Enter" /\ "go inside: parts, then text"
    , "A ciw x" /\ "straight into the text"
    , "." /\ "repeat last change"
    , "u C-r" /\ "undo, redo"
    , "Esc" /\ "one level back out"
    ]

menuTree :: Menu -> JSX
menuTree current = div { className: "vim-menu-tree" } (entries current <#> view >>> treeRow)
  where
  treeRow entry = case entry of
    GroupView _ _ submenu -> fragment [ entryRow entry, div { className: "vim-menu-nested" } [ menuTree submenu ] ]
    ActionView _ _ -> entryRow entry

entryRow :: EntryView -> JSX
entryRow = case _ of
  ActionView key label -> div { className: "vim-entry" } [ keyCap (showKey key), label ]
  GroupView key label _ -> div { className: "vim-entry vim-entry-group" } [ keyCap (showKey key), label, text " …" ]

keyCap :: String -> JSX
keyCap keys = span { className: "vim-key" } (text keys)

showKeys :: Array Key -> String
showKeys keys = joinWith "" (keys <#> showKey)

showKey :: Key -> String
showKey = case _ of
  " " -> "SPC "
  other -> other
