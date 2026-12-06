module Demo.Main (main) where

import Prelude hiding (div)

import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.Tuple.Nested ((/\))
import Data.Variant (Variant, expand, inj, match)
import Effect (Effect)
import Effect.Unsafe (unsafePerformEffect)
import React.Basic (JSX)
import React.Basic.Hooks (component, useState, useState')
import React.Basic.Hooks as React
import Type.Proxy (Proxy(..))
import Web.DOM.NonElementParentNode (getElementById)
import Web.HTML (window)
import Web.HTML.HTMLDocument (toNonElementParentNode)
import Web.HTML.Window (document)
import Yoga.React.DOM.Client (createRoot, renderRoot)
import Yoga.React.DOM.HTML (div, h1, img, p, span)
import Yoga.Vim.Menu (Menu, action, group, menu)
import Yoga.Vim.React (ContainerId(..), ItemId(..), VimActionR, vimItem, vimList, vimRoot, vimRow, vimTextField)

main :: Effect Unit
main = do
  root <- window >>= document >>= toNonElementParentNode >>> getElementById "root"
  for_ root \element -> do
    reactRoot <- createRoot element
    renderRoot reactRoot (app unit)

type Card = { id :: ItemId, title :: String, detail :: Detail }

data Detail = Plain | Picture String | Quote String | Notes String

type Column = { id :: ContainerId, title :: String, key :: String, cards :: Array Card }

type Board =
  { columns :: Array Column
  , register :: Array Card
  , editing :: Maybe ItemId
  , nextId :: Int
  , showGrid :: Boolean
  }

type BoardAction = VimActionR
  ( rename :: { card :: ItemId, title :: String }
  , archive :: ItemId
  , moveTo :: { card :: ItemId, column :: ContainerId }
  , addCard :: Unit
  , toggleGrid :: Unit
  , editNotes :: { card :: ItemId, text :: String }
  )

type Send = Variant BoardAction -> Effect Unit

app :: Unit -> JSX
app = unsafePerformEffect do
  component "App" \_ -> React.do
    board /\ setBoard <- useState initialBoard
    let send action = setBoard (update action)
    pure $ div { className: if board.showGrid then "app show-grid" else "app" }
      [ vimRoot { menu: globalMenu send }
          [ div { className: "title" }
              [ h1 {} "release.board"
              , p { className: "subtitle" } "A keyboard-first board. Press ? to see every key."
              ]
          , vimRow { id: ContainerId "board" } (board.columns <#> columnView board send)
          ]
      ]
  where
  globalMenu send = menu
    [ group "b" "board" [ action "n" "new card" (send (inj (Proxy @"addCard") unit)) ]
    , group "t" "toggle" [ action "g" "grid lines" (send (inj (Proxy @"toggleGrid") unit)) ]
    ]

columnView :: Board -> Send -> Column -> JSX
columnView board send column = div { className: "column" }
  [ div { className: "column-title" } [ span {} column.title, span { className: "count" } (show (Array.length column.cards)) ]
  , vimList { id: column.id, dispatch: send <<< expand } (column.cards <#> cardView board send)
  ]

cardView :: Board -> Send -> Card -> JSX
cardView board send card = vimItem { id: card.id, menu: cardMenu board send card }
  [ div { className: "card" }
      [ if board.editing == Just card.id then titleEditor { card, send } else div { className: "card-title" } card.title
      , detailView send card
      ]
  ]

cardMenu :: Board -> Send -> Card -> Menu
cardMenu board send card = menu
  [ action "a" "archive" (send (inj (Proxy @"archive") card.id))
  , group "m" "move to" (board.columns <#> moveTo)
  ]
  where
  moveTo column = action column.key column.title (send (inj (Proxy @"moveTo") { card: card.id, column: column.id }))

detailView :: Send -> Card -> JSX
detailView send card = case card.detail of
  Plain -> mempty
  Picture source -> img { className: "card-picture", src: source, alt: "" }
  Quote quote -> p { className: "card-quote" } quote
  Notes text -> div { className: "card-notes" }
    [ vimTextField
        { value: text
        , onChange: \changed -> send (inj (Proxy @"editNotes") { card: card.id, text: changed })
        , onBlur: pure unit
        , multiline: true
        , autoFocus: false
        }
    ]

titleEditor :: { card :: Card, send :: Send } -> JSX
titleEditor = unsafePerformEffect do
  component "TitleEditor" \{ card, send } -> React.do
    title /\ setTitle <- useState' card.title
    pure $ div { className: "card-title-input" }
      [ vimTextField
          { value: title
          , onChange: setTitle
          , onBlur: send (inj (Proxy @"rename") { card: card.id, title })
          , multiline: false
          , autoFocus: true
          }
      ]

update :: Variant BoardAction -> Board -> Board
update = match
  { delete: \ids board -> (withoutCards ids board) { register = cardsWithIds ids board }
  , yank: \ids board -> board { register = cardsWithIds ids board }
  , change: \id board -> board { editing = Just id }
  , activate: \id board -> board { editing = Just id }
  , paste: \after board -> pasteAfter after board
  , rename: \{ card, title } board -> (mapCards (\each -> if each.id == card then each { title = title } else each) board) { editing = Nothing }
  , archive: \id board -> withoutCards [ id ] board
  , moveTo: \{ card, column } board -> moveCard card column board
  , addCard: \_ board -> addCard board
  , toggleGrid: \_ board -> board { showGrid = not board.showGrid }
  , editNotes: \{ card, text } board -> mapCards (\each -> if each.id == card then each { detail = Notes text } else each) board
  }
  where
  allCards board = board.columns >>= _.cards
  cardsWithIds ids board = Array.filter (\card -> Array.elem card.id ids) (allCards board)
  withoutCards ids = mapColumns \column -> column { cards = Array.filter (\card -> not (Array.elem card.id ids)) column.cards }
  mapCards f = mapColumns \column -> column { cards = map f column.cards }
  mapColumns f board = board { columns = map f board.columns }

  pasteAfter after board = do
    let copies = Array.mapWithIndex (\offset card -> card { id = freshId (board.nextId + offset) }) board.register
    let insertAfter cards = case Array.findIndex (\card -> card.id == after) cards of
          Just index -> Array.take (index + 1) cards <> copies <> Array.drop (index + 1) cards
          Nothing -> cards
    (mapColumns (\column -> column { cards = insertAfter column.cards }) board) { nextId = board.nextId + Array.length copies }

  moveCard id target board = case Array.find (\card -> card.id == id) (allCards board) of
    Nothing -> board
    Just card -> (withoutCards [ id ] board) # mapColumns \column ->
      if column.id == target then column { cards = Array.snoc column.cards card } else column

  addCard board = do
    let id = freshId board.nextId
    let fresh = { id, title: "", detail: Plain }
    (mapColumns (\column -> if column.id == ContainerId "todo" then column { cards = Array.cons fresh column.cards } else column) board)
      { nextId = board.nextId + 1, editing = Just id }

  freshId number = ItemId ("card-" <> show number)

initialBoard :: Board
initialBoard =
  { columns:
      [ { id: ContainerId "todo"
        , title: "Todo"
        , key: "t"
        , cards:
            [ { id: ItemId "pitch", title: "Write the pitch", detail: Quote "The keyboard ergonomics of a TUI, with everything the web can show." }
            , { id: ItemId "codemirror", title: "CodeMirror with vim mode", detail: Notes "Inside here vim is CodeMirror's.\nEsc in normal mode returns to the card.\nj on the last line moves on to the next card." }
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
  , register: []
  , editing: Nothing
  , nextId: 1
  , showGrid: false
  }
