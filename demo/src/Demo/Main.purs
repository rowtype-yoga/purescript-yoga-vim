module Demo.Main (main) where

import Prelude hiding (div)

import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.Newtype (un)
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
import Demo.Pages (switchPage)
import Yoga.Vim.Menu (Menu, action, group, menu)
import Yoga.Vim.React (ContainerId(..), ItemId(..), VimAction, useTimeline, vimItem, vimList, vimRoot, vimRow, vimTextField)

main :: Effect Unit
main = do
  root <- window >>= document >>= toNonElementParentNode >>> getElementById "root"
  for_ root \element -> do
    reactRoot <- createRoot element
    renderRoot reactRoot (app unit)

-- | The document: what undo travels through.
type Board = { columns :: Array Column, nextId :: Int }

type Column = { id :: ContainerId, title :: String, key :: String, cards :: Array Card }

type Card = { id :: ItemId, title :: String, detail :: Detail }

data Detail = Plain | Picture String | Quote String | Notes String

type BoardChange = Variant
  ( remove :: Array ItemId
  , insertAfter :: { after :: ItemId, cards :: Array Card }
  , insertBefore :: { before :: ItemId, cards :: Array Card }
  , rename :: { card :: ItemId, title :: String }
  , moveTo :: { card :: ItemId, column :: ContainerId }
  , addCard :: Unit
  , editDetail :: { card :: ItemId, detail :: Detail }
  )

-- | What undo leaves alone: which editor is open, what was yanked, how it looks.
type Ui = { editing :: Maybe ItemId, register :: Array Card, showGrid :: Boolean }

type Context = { board :: Board, ui :: Ui, change :: BoardChange -> Effect Unit, setUi :: (Ui -> Ui) -> Effect Unit }

app :: Unit -> JSX
app = unsafePerformEffect do
  component "App" \_ -> React.do
    board /\ change /\ timeline <- useTimeline initialBoard update
    ui /\ setUi <- useState initialUi
    let context = { board, ui, change, setUi }
    pure $ div { className: if ui.showGrid then "app show-grid" else "app" }
      [ vimRoot { menu: globalMenu context, timeline }
          [ div { className: "title" }
              [ h1 {} "release.board"
              , p { className: "subtitle" } "A keyboard-first board. Press ? to see every key, SPC s for the other pages."
              ]
          , vimRow { id: ContainerId "board" } (board.columns <#> columnView context)
          ]
      ]

globalMenu :: Context -> Menu
globalMenu context = menu
  [ group "b" "board" [ action "n" "new card" addCard ]
  , switchPage
  , group "t" "toggle" [ action "g" "grid lines" (context.setUi \ui -> ui { showGrid = not ui.showGrid }) ]
  ]
  where
  addCard = do
    context.change (inj (Proxy @"addCard") unit)
    context.setUi _ { editing = Just (freshId context.board.nextId) }

columnView :: Context -> Column -> JSX
columnView context column = div { className: "column" }
  [ div { className: "column-title" } [ span {} column.title, span { className: "count" } (show (Array.length column.cards)) ]
  , vimList { id: column.id, dispatch: onVimAction context } (column.cards <#> cardView context)
  ]

-- | Vim's intents become changes to the board, or UI state that undo leaves alone.
onVimAction :: Context -> Variant VimAction -> Effect Unit
onVimAction context = match
  { delete: \ids -> yank ids *> context.change (inj (Proxy @"remove") ids)
  , yank: \ids -> yank ids
  , change: edit
  , activate: edit
  , paste: \after -> context.change (inj (Proxy @"insertAfter") { after, cards: context.ui.register })
  , pasteBefore: \before -> context.change (inj (Proxy @"insertBefore") { before, cards: context.ui.register })
  }
  where
  yank ids = context.setUi _ { register = Array.filter (\card -> Array.elem card.id ids) (allCards context.board) }
  edit id = context.setUi _ { editing = Just id }

-- | A card is one item on the board: `j` and `k` move from card to card, and `dd`, `yy`, `p` act on whole cards.
-- | A card with a quote or notes has parts, one level down: `i` or `Enter` goes inside, where `j` and `k` walk its title and its text,
-- | `dd` on the text drops just the text, and `Escape` comes back out to the card. A card with only a title has no inside; `Enter` opens the title.
cardView :: Context -> Card -> JSX
cardView context card = vimItem { id: card.id, menu: cardMenu context card }
  [ div { className: "card" } case card.detail of
      Quote quote -> parts [ detailPart "card-quote" (detailEditor { card, text: quote, keep: Quote, context }) ]
      Notes text -> parts [ detailPart "card-notes" (detailEditor { card, text, keep: Notes, context }) ]
      Picture source -> [ title, img { className: "card-picture", src: source, alt: "" } ]
      Plain -> [ title ]
  ]
  where
  title = if context.ui.editing == Just card.id then titleEditor { card, context } else div { className: "card-title" } card.title
  parts details = [ vimList { id: ContainerId (un ItemId card.id <> "/parts"), dispatch: onPartAction context card } ([ titlePart ] <> details) ]
  titlePart = vimItem { id: part "title", menu: cardMenu context card } [ title ]
  detailPart className editor = vimItem { id: part "detail", menu: cardMenu context card } [ div { className } [ editor ] ]
  part name = ItemId (un ItemId card.id <> "/" <> name)

-- | Inside a card: the title stands for the card, so deleting it deletes the card; deleting the text leaves the card with just its title.
-- | Yanking and pasting always take whole cards.
onPartAction :: Context -> Card -> Variant VimAction -> Effect Unit
onPartAction context card = match
  { delete: \ids -> if Array.elem (titleOf card) ids then onCard (inj (Proxy @"delete") [ card.id ]) else context.change (inj (Proxy @"editDetail") { card: card.id, detail: Plain })
  , yank: \_ -> onCard (inj (Proxy @"yank") [ card.id ])
  , change: \_ -> onCard (inj (Proxy @"change") card.id)
  , activate: \_ -> onCard (inj (Proxy @"activate") card.id)
  , paste: \_ -> onCard (inj (Proxy @"paste") card.id)
  , pasteBefore: \_ -> onCard (inj (Proxy @"pasteBefore") card.id)
  }
  where
  onCard = onVimAction context
  titleOf { id } = ItemId (un ItemId id <> "/title")

cardMenu :: Context -> Card -> Menu
cardMenu context card = menu
  [ action "a" "archive" (context.change (inj (Proxy @"remove") [ card.id ]))
  , group "m" "move to" (context.board.columns <#> moveTo)
  ]
  where
  moveTo column = action column.key column.title (context.change (inj (Proxy @"moveTo") { card: card.id, column: column.id }))

-- | Edits stay local while typing and become one change on leaving, so `u` undoes the whole edit.
titleEditor :: { card :: Card, context :: Context } -> JSX
titleEditor = unsafePerformEffect do
  component "TitleEditor" \{ card, context } -> React.do
    title /\ setTitle <- useState' card.title
    pure $ div { className: "card-title-input" }
      [ vimTextField
          { value: title
          , onChange: setTitle
          , onBlur: commit context card title
          , multiline: false
          , autoFocus: true
          , placeholder: ""
          }
      ]
  where
  commit context card title = do
    when (title /= card.title) (context.change (inj (Proxy @"rename") { card: card.id, title }))
    context.setUi _ { editing = Nothing }

-- | Quotes and notes are vim text fields, so `Enter`, `A`, `ciw` and `x` on their card go straight into the text; `cc` still renames the card.
detailEditor :: { card :: Card, text :: String, keep :: String -> Detail, context :: Context } -> JSX
detailEditor = unsafePerformEffect do
  component "DetailEditor" \{ card, text, keep, context } -> React.do
    draft /\ setDraft <- useState' text
    useEffect text (setDraft text $> mempty)
    pure $ vimTextField
      { value: draft
      , onChange: setDraft
      , onBlur: when (draft /= text) (context.change (inj (Proxy @"editDetail") { card: card.id, detail: keep draft }))
      , multiline: true
      , autoFocus: false
      , placeholder: ""
      }

update :: BoardChange -> Board -> Board
update = match
  { remove: \ids -> withoutCards ids
  , insertAfter: \{ after, cards } board -> insertNear after 1 cards board
  , insertBefore: \{ before, cards } board -> insertNear before 0 cards board
  , rename: \{ card, title } -> mapCards card _ { title = title }
  , moveTo: \{ card, column } board -> moveCard card column board
  , addCard: \_ board -> addCard board
  , editDetail: \{ card, detail } -> mapCards card _ { detail = detail }
  }
  where
  withoutCards ids = mapColumns \column -> column { cards = Array.filter (\card -> not (Array.elem card.id ids)) column.cards }
  mapCards id f = mapColumns \column -> column { cards = column.cards <#> \card -> if card.id == id then f card else card }
  mapColumns f board = board { columns = map f board.columns }

  -- `past` is 1 to land after the anchor, 0 to land before it.
  insertNear anchor past cards board = do
    let copies = Array.mapWithIndex (\offset card -> card { id = freshId (board.nextId + offset) }) cards
    let placed column = case Array.findIndex (\card -> card.id == anchor) column.cards of
          Just index -> column { cards = Array.take (index + past) column.cards <> copies <> Array.drop (index + past) column.cards }
          Nothing -> column
    (mapColumns placed board) { nextId = board.nextId + Array.length copies }

  moveCard id target board = case Array.find (\card -> card.id == id) (allCards board) of
    Nothing -> board
    Just card -> withoutCards [ id ] board # mapColumns \column ->
      if column.id == target then column { cards = Array.snoc column.cards card } else column

  addCard board = do
    let fresh = { id: freshId board.nextId, title: "", detail: Plain }
    (mapColumns (\column -> if column.id == ContainerId "todo" then column { cards = Array.cons fresh column.cards } else column) board)
      { nextId = board.nextId + 1 }

allCards :: Board -> Array Card
allCards board = board.columns >>= _.cards

freshId :: Int -> ItemId
freshId number = ItemId ("card-" <> show number)

initialUi :: Ui
initialUi = { editing: Nothing, register: [], showGrid: false }

initialBoard :: Board
initialBoard =
  { columns:
      [ { id: ContainerId "todo"
        , title: "Todo"
        , key: "t"
        , cards:
            [ { id: ItemId "pitch", title: "Write the pitch", detail: Quote "The keyboard ergonomics of a TUI, with everything the web can show." }
            , { id: ItemId "codemirror", title: "CodeMirror with vim mode", detail: Notes "Inside here vim is CodeMirror's.\nEsc in normal mode returns to the card." }
            , { id: ItemId "which-key", title: "Which-key after a pause", detail: Plain }
            , { id: ItemId "grid", title: "vimGrid container", detail: Plain }
            ]
        }
      , { id: ContainerId "doing"
        , title: "Doing"
        , key: "w"
        , cards:
            [ { id: ItemId "hints", title: "Jump hints with f", detail: Picture "https://picsum.photos/seed/yoga-vim/480/200" }
            , { id: ItemId "restore", title: "Focus after dd", detail: Plain }
            ]
        }
      , { id: ContainerId "done"
        , title: "Done"
        , key: "d"
        , cards:
            [ { id: ItemId "grammar", title: "count operator motion", detail: Plain }
            , { id: ItemId "menus", title: "SPC menus that merge", detail: Plain }
            ]
        }
      ]
  , nextId: 1
  }
