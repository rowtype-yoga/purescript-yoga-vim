module Demo.Shadcn (main) where

import Prelude hiding (div)

import Data.Array as Array
import Data.Foldable (for_)
import Data.Tuple.Nested ((/\))
import Data.Variant (match)
import Effect (Effect)
import Effect.Unsafe (unsafePerformEffect)
import React.Basic (JSX)
import React.Basic.Hooks (component, useState')
import React.Basic.Hooks as React
import ShadCN.Badge (badgeDestructive, badgeOutline, badgeSecondary)
import ShadCN.ScrollArea (scrollArea)
import ShadCN.Sonner (sonner, toast)
import ShadCN.Table (shadTable, tableCell, tableHead, tableHeader, tableRow)
import ShadCN.Tabs (tabs, tabsContent)
import ShadCN.Terminal (textProgress, textSpinner)
import ShadCN.Vim.Form (vimCheckbox, vimInput, vimSelect, vimSwitch)
import ShadCN.Vim.Table (vimTableBody, vimTableRow)
import ShadCN.Vim.Tabs (vimTabsList, vimTabsTrigger)
import Web.DOM.NonElementParentNode (getElementById)
import Web.HTML (window)
import Web.HTML.HTMLDocument (toNonElementParentNode)
import Web.HTML.Window (document)
import Yoga.React.DOM (text)
import Yoga.React.DOM.Client (createRoot, renderRoot)
import Yoga.React.DOM.HTML (div, h1, p, span)
import Demo.Pages (switchPage)
import Yoga.Vim.Menu (menu)
import Yoga.Vim.React (ContainerId(..), Dispatch, ItemId(..), useTimeline, vimConfirm, vimItem, vimList, vimRoot)

main :: Effect Unit
main = do
  root <- window >>= document >>= toNonElementParentNode >>> getElementById "root"
  for_ root \element -> do
    reactRoot <- createRoot element
    renderRoot reactRoot (releases unit)

type Release = { version :: String, status :: Status, rollout :: Number, owner :: String }

data Status = Shipped | Building | Failed

-- | shadcn's table and tabs, driven by vim: `h`/`l` switch tabs, `j` goes into the open tab, `dd` deletes a release, `u` brings it back.
releases :: Unit -> JSX
releases = unsafePerformEffect do
  component "Releases" \_ -> React.do
    rows /\ change /\ timeline <- useTimeline initialReleases update
    deleting /\ setDeleting <- useState' []
    pure $ div { className: "app vim-shadcn" }
      [ vimRoot { menu: menu [ switchPage ], timeline }
          [ confirmDeleting deleting (change (Remove deleting) *> setDeleting [] *> toast (deleted deleting)) (setDeleting [])
          , sonner { position: "bottom-right", theme: "dark", offset: "36px" }
          , div { className: "title" }
              [ h1 {} "release.table"
              , p { className: "subtitle" } "shadcn components with vim keys. h and l switch tabs, j goes into them, SPC s for the other pages."
              ]
          , tabs "releases" {}
              [ vimList { id: ContainerId "page", dispatch: ignoreActions }
                  [ vimTabsList { id: ContainerId "tabs" }
                      [ vimTabsTrigger { id: ItemId "tab-releases", value: "releases" } "releases"
                      , vimTabsTrigger { id: ItemId "tab-build", value: "build" } "build"
                      , vimTabsTrigger { id: ItemId "tab-settings", value: "settings" } "settings"
                      ]
                  , tabsContent "releases" {} [ releaseTable (onRelease setDeleting) rows ]
                  , tabsContent "build" {} [ buildSteps ]
                  , tabsContent "settings" {} [ settingsForm unit ]
                  ]
              ]
          ]
      ]
  where
  deleted = case _ of
    [ ItemId version ] -> "deleted " <> version <> " · u brings it back"
    several -> "deleted " <> show (Array.length several) <> " releases · u brings them back"
  -- Releases are not deleted lightly: `dd` asks first.
  confirmDeleting = case _ of
    [] -> \_ _ -> mempty
    [ ItemId version ] -> \yes no -> vimConfirm { question: "delete " <> version <> "?", yes, no }
    several -> \yes no -> vimConfirm { question: "delete " <> show (Array.length several) <> " releases?", yes, no }
  onRelease askToDelete = match
    { delete: askToDelete
    , yank: \_ -> pure unit
    , change: \_ -> pure unit
    , paste: \_ -> pure unit
    , pasteBefore: \_ -> pure unit
    , activate: \_ -> pure unit
    }

releaseTable :: Dispatch -> Array Release -> JSX
releaseTable dispatch rows = shadTable {}
  [ tableHeader {} [ tableRow {} [ tableHead {} "version", tableHead {} "status", tableHead {} "rollout", tableHead {} "owner" ] ]
  , vimTableBody { id: ContainerId "releases", dispatch } (rows <#> releaseRow)
  ]
  where
  releaseRow release = vimTableRow { id: ItemId release.version, menu: mempty }
    [ tableCell {} release.version
    , tableCell {} (statusBadge release.status)
    , tableCell {} (textProgress { value: release.rollout, width: 20 })
    , tableCell {} release.owner
    ]

-- | A form is a list of fields: `j`/`k` between them, `i` to type, `Enter` to toggle or open.
settingsForm :: Unit -> JSX
settingsForm = unsafePerformEffect do
  component "Settings" \_ -> React.do
    name /\ setName <- useState' "v2.5.0"
    channel /\ setChannel <- useState' "beta"
    notify /\ setNotify <- useState' true
    autoRollout /\ setAutoRollout <- useState' false
    pure $ vimList { id: ContainerId "settings", dispatch: ignoreActions }
      [ field "name" (vimInput { id: ItemId "name", value: name, placeholder: "version", onChange: setName })
      , field "channel" (vimSelect { id: ItemId "channel", value: channel, options: channels, onChange: setChannel })
      , field "notify the team" (vimCheckbox { id: ItemId "notify", checked: notify, onChange: setNotify })
      , field "roll out by itself" (vimSwitch { id: ItemId "auto-rollout", checked: autoRollout, onChange: setAutoRollout })
      ]
  where
  field label control = div { className: "form-field" } [ span { className: "form-label" } (text label), control ]
  channels =
    [ { value: "stable", label: "stable" }
    , { value: "beta", label: "beta" }
    , { value: "nightly", label: "nightly" }
    ]

statusBadge :: Status -> JSX
statusBadge = case _ of
  Shipped -> badgeSecondary { className: "status status-shipped" } "shipped"
  Building -> badgeOutline { className: "status status-building" } [ textSpinner, text " building" ]
  Failed -> badgeDestructive { className: "status status-failed" } "failed"

buildSteps :: JSX
buildSteps = vimList { id: ContainerId "steps", dispatch: ignoreActions } ((steps <#> stepRow) <> [ buildLog ])
  where
  -- A pager: focus it, then Ctrl-d and Ctrl-u page through the log.
  buildLog = vimItem { id: ItemId "log", menu: mempty }
    [ div { className: "form-label build-log-title" } (text "log  C-d C-u to page")
    , scrollArea { className: "build-log" } (logLines <#> \line -> div {} (text line))
    ]
  logLines = Array.range 1 120 <#> \n -> "[" <> show n <> "] " <> logLine n
  logLine n
    | n `mod` 17 == 0 = "warn: bundle chunk over 400 kB"
    | n `mod` 5 == 0 = "test: ok " <> show n
    | otherwise = "compile: Module.Number" <> show n
  stepRow { name, done } = vimItem { id: ItemId name, menu: mempty }
    [ div { className: "build-step" } [ span {} (text name), textProgress { value: done, width: 24 } ] ]
  steps =
    [ { name: "compile", done: 100.0 }
    , { name: "test", done: 100.0 }
    , { name: "bundle", done: 64.0 }
    , { name: "publish", done: 0.0 }
    ]

ignoreActions :: Dispatch
ignoreActions = match
  { delete: \_ -> pure unit
  , yank: \_ -> pure unit
  , change: \_ -> pure unit
  , paste: \_ -> pure unit
  , pasteBefore: \_ -> pure unit
  , activate: \_ -> pure unit
  }

data Change = Remove (Array ItemId)

update :: Change -> Array Release -> Array Release
update (Remove gone) = Array.filter \release -> not (Array.elem (ItemId release.version) gone)

initialReleases :: Array Release
initialReleases =
  [ { version: "v2.4.0", status: Building, rollout: 35.0, owner: "mark" }
  , { version: "v2.3.2", status: Shipped, rollout: 100.0, owner: "ada" }
  , { version: "v2.3.1", status: Failed, rollout: 12.0, owner: "linus" }
  , { version: "v2.3.0", status: Shipped, rollout: 100.0, owner: "grace" }
  , { version: "v2.2.9", status: Shipped, rollout: 100.0, owner: "ken" }
  ]
