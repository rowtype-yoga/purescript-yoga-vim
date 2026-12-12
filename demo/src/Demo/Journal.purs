-- | The same keys on a page with no grid at all: a travel journal in proportional type, photos of every height, and a masonry of three columns.
module Demo.Journal (main) where

import Prelude hiding (div)

import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.Tuple.Nested ((/\))
import Data.Variant (Variant, inj, match)
import Effect (Effect)
import Effect.Unsafe (unsafePerformEffect)
import React.Basic (JSX)
import React.Basic.Hooks (component, useEffect, useState, useState')
import React.Basic.Hooks as React
import Type.Proxy (Proxy(..))
import Web.DOM.NonElementParentNode (getElementById)
import Web.HTML (window)
import Web.HTML.HTMLDocument (toNonElementParentNode)
import Web.HTML.Window (document)
import Yoga.React.DOM.Client (createRoot, renderRoot)
import Yoga.React.DOM.HTML (div, h1, img, p, span)
import Yoga.React.DOM.Internal (css)
import Demo.Pages (switchPage)
import Yoga.Vim.Menu (Menu, action, group, menu)
import Yoga.Vim.React (ContainerId(..), ItemId(..), VimAction, useTimeline, vimItem, vimList, vimRoot, vimRow, vimTextField)

main :: Effect Unit
main = do
  root <- window >>= document >>= toNonElementParentNode >>> getElementById "root"
  for_ root \element -> do
    reactRoot <- createRoot element
    renderRoot reactRoot (journal unit)

-- | The journal: what undo travels through.
type Journal = { columns :: Array Column, nextId :: Int }

type Column = { id :: ContainerId, entries :: Array Entry }

type Entry = { id :: ItemId, kind :: Kind }

data Kind
  = Photo { place :: String, day :: String, photo :: String, height :: Int, caption :: String }
  | Saying { words :: String, by :: String }
  | Figure { number :: String, label :: String }

type JournalChange = Variant
  ( remove :: Array ItemId
  , insertAfter :: { after :: ItemId, entries :: Array Entry }
  , insertBefore :: { before :: ItemId, entries :: Array Entry }
  , caption :: { entry :: ItemId, text :: String }
  )

-- | What undo leaves alone: what was yanked, and whether the lights are on.
type Ui = { register :: Array Entry, dark :: Boolean }

type Context = { journal :: Journal, ui :: Ui, change :: JournalChange -> Effect Unit, setUi :: (Ui -> Ui) -> Effect Unit }

journal :: Unit -> JSX
journal = unsafePerformEffect do
  component "Journal" \_ -> React.do
    current /\ change /\ timeline <- useTimeline initialJournal update
    ui /\ setUi <- useState { register: [], dark: false }
    let context = { journal: current, ui, change, setUi }
    pure $ div { className: if ui.dark then "journal dark" else "journal" }
      [ vimRoot { menu: pageMenu context, timeline }
          [ masthead
          , vimRow { id: ContainerId "columns" } (current.columns <#> columnView context)
          ]
      ]

masthead :: JSX
masthead = div { className: "masthead" }
  [ span { className: "kicker" } "No. 7 · Autumn"
  , h1 {} "Northbound"
  , p { className: "dek" } "Eleven days from Lisbon to the Lofoten, read with j and k. Press ? for every key, f to jump anywhere, SPC s for the other pages."
  ]

pageMenu :: Context -> Menu
pageMenu context = menu
  [ group "t" "toggle" [ action "d" "dark pages" (context.setUi \ui -> ui { dark = not ui.dark }) ]
  , switchPage
  ]

columnView :: Context -> Column -> JSX
columnView context column = vimList { id: column.id, dispatch: onVimAction context } (column.entries <#> entryView context)

-- | Vim's intents become changes to the journal; `Enter` and `cc` land in the caption on their own.
onVimAction :: Context -> Variant VimAction -> Effect Unit
onVimAction context = match
  { delete: \ids -> yank ids *> context.change (inj (Proxy @"remove") ids)
  , yank
  , change: \_ -> pure unit
  , activate: \_ -> pure unit
  , paste: \after -> context.change (inj (Proxy @"insertAfter") { after, entries: context.ui.register })
  , pasteBefore: \before -> context.change (inj (Proxy @"insertBefore") { before, entries: context.ui.register })
  }
  where
  yank ids = context.setUi _ { register = Array.filter (\entry -> Array.elem entry.id ids) (allEntries context.journal) }

entryView :: Context -> Entry -> JSX
entryView context entry = vimItem { id: entry.id, menu: entryMenu context entry } [ body entry.kind ]
  where
  body = case _ of
    Photo photo -> div { className: "entry photo" }
      [ img { src: photo.photo, alt: photo.place, style: css { aspectRatio: "3 / " <> show photo.height } }
      , div { className: "meta" } photo.day
      , div { className: "place" } photo.place
      , captionEditor { entry: entry.id, text: photo.caption, context }
      ]
    Saying saying -> div { className: "entry saying" }
      [ p { className: "words" } ("“" <> saying.words <> "”")
      , div { className: "meta" } saying.by
      ]
    Figure figure -> div { className: "entry figure" }
      [ div { className: "number" } figure.number
      , div { className: "meta" } figure.label
      ]

entryMenu :: Context -> Entry -> Menu
entryMenu context entry = menu [ action "a" "archive" (context.change (inj (Proxy @"remove") [ entry.id ])) ]

-- | The caption is always a vim text field, so `A`, `ciw` and `x` on a photo go straight into it. Typing stays local, leaving makes it one change.
captionEditor :: { entry :: ItemId, text :: String, context :: Context } -> JSX
captionEditor = unsafePerformEffect do
  component "CaptionEditor" \{ entry, text, context } -> React.do
    draft /\ setDraft <- useState' text
    useEffect text (setDraft text $> mempty)
    pure $ div { className: "caption" }
      [ vimTextField
          { value: draft
          , onChange: setDraft
          , onBlur: when (draft /= text) (context.change (inj (Proxy @"caption") { entry, text: draft }))
          , multiline: true
          , autoFocus: false
          , placeholder: "Say something about this place"
          }
      ]

update :: JournalChange -> Journal -> Journal
update = match
  { remove: \ids -> mapColumns \column -> column { entries = Array.filter (\entry -> not (Array.elem entry.id ids)) column.entries }
  , insertAfter: \{ after, entries } current -> insertNear after 1 entries current
  , insertBefore: \{ before, entries } current -> insertNear before 0 entries current
  , caption: \{ entry, text } -> mapColumns \column -> column { entries = column.entries <#> recaption entry text }
  }
  where
  mapColumns f current = current { columns = map f current.columns }

  recaption id text entry = case entry.kind of
    Photo photo | entry.id == id -> entry { kind = Photo photo { caption = text } }
    _ -> entry

  -- `past` is 1 to land after the anchor, 0 to land before it.
  insertNear anchor past entries current = do
    let copies = Array.mapWithIndex (\offset entry -> entry { id = ItemId ("copy-" <> show (current.nextId + offset)) }) entries
    let placed column = case Array.findIndex (\entry -> entry.id == anchor) column.entries of
          Just index -> column { entries = Array.take (index + past) column.entries <> copies <> Array.drop (index + past) column.entries }
          Nothing -> column
    (mapColumns placed current) { nextId = current.nextId + Array.length copies }

allEntries :: Journal -> Array Entry
allEntries current = current.columns >>= _.entries

initialJournal :: Journal
initialJournal =
  { columns:
      [ { id: ContainerId "left"
        , entries:
            [ photo "lisbon" 162 "Day 1 · Near Lisbon" "Cabo da Roca" 4 "Where the continent ends, the trip starts."
            , saying "lagom" "Go slowly enough that the next town is still a surprise." "Note on the first ticket"
            , photo "biarritz" 13 "Day 3 · 1,021 km" "Biarritz" 3 "Pines down to the beach, and surfers in October."
            , figure "11" "days on the road"
            ]
        }
      , { id: ContainerId "middle"
        , entries:
            [ figure "4,312" "kilometres, most of them north"
            , photo "bruges" 164 "Day 5 · 2,140 km" "Bruges" 5 "Canals so still the houses are printed twice."
            , photo "baltic" 16 "Day 6 · 2,610 km" "The Baltic, finally" 3 ""
            ]
        }
      , { id: ContainerId "right"
        , entries:
            [ photo "aarhus" 188 "Day 8 · 3,180 km" "Aarhus" 4 "Snow on the roofs before the first coffee."
            , saying "fjord" "Every fjord looks like the last one until you are in it." "Ferry from Bodø"
            , photo "lofoten" 166 "Day 11 · 4,312 km" "Reine, Lofoten" 4 "Grey sky, black water, and a light that never quite leaves."
            ]
        }
      ]
  , nextId: 1
  }
  where
  photo id picture day place height caption = { id: ItemId id, kind: Photo { place, day, photo: "https://picsum.photos/id/" <> show picture <> "/720/" <> show (height * 240), height, caption } }
  saying id words by = { id: ItemId id, kind: Saying { words, by } }
  figure number label = { id: ItemId ("figure-" <> number), kind: Figure { number, label } }
