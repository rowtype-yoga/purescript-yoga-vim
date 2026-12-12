module Demo.Minimal (todos) where

import Prelude

import Data.Array as Array
import Data.Tuple.Nested ((/\))
import Data.Variant (match)
import Effect.Unsafe (unsafePerformEffect)
import React.Basic (JSX)
import React.Basic.Hooks (component)
import React.Basic.Hooks as React
import Yoga.React.DOM (text)
import Yoga.Vim.Menu (action, group, menu)
import Yoga.Vim.React (ContainerId(..), ItemId(..), useTimeline, vimItem, vimList, vimRoot)

todos :: Unit -> JSX
todos = unsafePerformEffect do
  component "Todos" \_ -> React.do
    items /\ change /\ timeline <- useTimeline [ "milk", "eggs", "bread" ] update
    let globalMenu = menu [ group "f" "file" [ action "c" "clear all" (change (Remove items)) ] ]
    pure $ vimRoot { menu: globalMenu, timeline }
      [ vimList { id: ContainerId "todos", dispatch: onVim change }
          (items <#> \item -> vimItem { id: ItemId item, menu: mempty } [ text item ])
      ]
  where
  onVim change = match
    { delete: \ids -> change (Remove (ids <#> \(ItemId id) -> id))
    , yank: \_ -> pure unit
    , change: \_ -> pure unit
    , paste: \_ -> pure unit
    , pasteBefore: \_ -> pure unit
    , activate: \_ -> pure unit
    }

data Change = Remove (Array String)

update :: Change -> Array String -> Array String
update (Remove gone) = Array.filter (\item -> not (Array.elem item gone))
