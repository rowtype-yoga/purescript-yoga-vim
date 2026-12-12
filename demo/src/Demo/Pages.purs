-- | `SPC s` switches between the demo pages: the same keys in three very different looks.
module Demo.Pages (switchPage) where

import Prelude

import Web.HTML (window)
import Web.HTML.Location (assign)
import Web.HTML.Window (location)
import Yoga.Vim.Menu (Entry, action, group)

switchPage :: Entry
switchPage = group "s" "switch page"
  [ action "b" "board, on the grid" (go "./")
  , action "s" "shadcn components" (go "shadcn")
  , action "k" "kanban, the board in other clothes" (go "kanban")
  , action "j" "journal, no grid at all" (go "journal")
  ]
  where
  -- Relative, so the links work on the dev server and under GitHub Pages alike.
  go page = window >>= location >>= assign page
