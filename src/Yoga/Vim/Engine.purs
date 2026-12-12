-- | Turns key presses into focus moves, dispatched actions and menus.
module Yoga.Vim.Engine
  ( Mode(..)
  , Question
  , Env
  , Change
  , handleKey
  , run
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_, traverse_)
import Data.Maybe (Maybe(..), isJust, isNothing, maybe)
import Data.Traversable (traverse)
import Data.Variant (Variant, inj)
import Effect (Effect)
import Type.Proxy (Proxy(..))
import Web.Event.Event (preventDefault, target)
import Web.UIEvent.KeyboardEvent (KeyboardEvent, altKey, ctrlKey, key, metaKey, toEvent)
import Yoga.React.DOM (text)
import Data.Set as Set
import Yoga.Vim.DOM (closestItem, firstEditableWithin, flushSync, focusElement, focusedItemId, isInsideCodeMirror, isInsidePopup, isPressable, isSingleLineInput, isTypingTarget, onDocumentKeydown, press, pressKey, scrollHalfPage, statusLineElement, textOf, visiblePosition)
import Yoga.Vim.CodeMirror (editorWithin, focusEditor, typeKeys)
import Yoga.Vim.Filter (Edit(..), Filter, edit, matches)
import Yoga.Vim.Grammar (Command(..), Count(..), Key, Motion(..), Operator(..), Step(..), parse)
import Yoga.Vim.Hints (Hint, HintStep(..), choose, labelsFor)
import Yoga.Vim.Menu (Lookup(..), Menu, entries, groupWithLabel, isEmpty, lookup, menu)
import Yoga.Vim.Registry (Registry, Snapshot, VimAction, containerElementOf, dispatchFor, elementOf, itemsIn, menuOf, snapshot)
import Yoga.Vim.Juice (settle, shake)
import Data.String.CodeUnits as String
import Yoga.Vim.Timeline (Timeline)
import Yoga.Vim.Tree (ContainerId, ItemId, allItems, covered, firstInside, itemNear, items, navigate, ownerOf, placeOf)

data Mode
  = Normal (Array Key)
  | Leader (Array Key) Menu
  | Hinting String (Array Hint)
  | Helping Menu
  | Filtering Filter
  | Confirming Question

-- | A yes/no question in the status line. Focus stays on the item, so `yes` can remove it and focus lands where it would after a plain `dd`.
type Question = { question :: String, yes :: Effect Unit, no :: Effect Unit }

type Env =
  { registry :: Registry
  , readMode :: Effect Mode
  , setMode :: Mode -> Effect Unit
  , readFilter :: Effect (Maybe Filter)
  , setFilter :: Maybe Filter -> Effect Unit
  , globalMenu :: Effect Menu
  , timeline :: Timeline
  , lastChange :: Effect (Maybe Change)
  , rememberChange :: Change -> Effect Unit
  }

-- | What `.` repeats: a command like `dd`, or a menu path like `SPC m a`, replayed on whatever has focus then.
data Change = ChangedBy Command | ChangedByMenu (Array Key)

-- | Listens to the whole document and returns how to stop.
handleKey :: Env -> Effect (Effect Unit)
handleKey env = onDocumentKeydown \event -> do
  typing <- maybe (pure false) isTypingTarget (target (toEvent event))
  inPopup <- maybe (pure false) isInsidePopup (target (toEvent event))
  mode <- env.readMode
  case vimKey event of
    Nothing -> pure unit
    Just pressed
      | inPopup -> movePopupWith event pressed
      | typing -> leaveTextField event
      | otherwise -> stepIn env mode pressed (preventDefault (toEvent event))

-- | An open listbox, menu or dialog has the keys; `j` and `k` move through it like the arrow keys.
movePopupWith :: KeyboardEvent -> Key -> Effect Unit
movePopupWith event pressed = for_ (arrowFor pressed) \arrow -> for_ (target (toEvent event)) \focused -> do
  preventDefault (toEvent event)
  pressKey arrow focused
  where
  arrowFor = case _ of
    "j" -> Just "ArrowDown"
    "k" -> Just "ArrowUp"
    _ -> Nothing

-- | The key as the grammar spells it. Other modifier combinations stay with the browser.
vimKey :: KeyboardEvent -> Maybe Key
vimKey event
  | Array.elem (key event) modifierKeys = Nothing
  | ctrlKey event && Array.elem (key event) [ "r", "d", "u" ] = Just ("<C-" <> key event <> ">")
  | ctrlKey event || metaKey event || altKey event = Nothing
  | otherwise = Just (key event)

modifierKeys :: Array Key
modifierKeys = [ "Shift", "Control", "Alt", "Meta", "CapsLock" ]

stepIn :: Env -> Mode -> Key -> Effect Unit -> Effect Unit
stepIn env mode pressed consume = case mode of
  Normal [] | pressed == "Escape" -> do
    filter <- env.readFilter
    case filter of
      Just _ -> consume *> clearFilter env
      Nothing -> do
        current <- snapshot env.registry
        focused <- focusedItemId
        for_ (focused >>= flip ownerOf current.tree) \owner -> consume *> focusItem owner current
  Normal pending -> case parse (pending <> [ pressed ]) of
    NeedMore -> consume *> env.setMode (Normal (pending <> [ pressed ]))
    Done command -> do
      consume
      env.setMode (Normal [])
      when (changesDocument command) (env.rememberChange (ChangedBy command))
      run env command
    Wrong -> do
      env.setMode (Normal [])
      handed <- handToText env (pending <> [ pressed ])
      if handed then consume
      else do
        unless (Array.null pending) consume
        when (not (Array.null pending) || String.length pressed == 1) (statusLineElement >>= traverse_ shake)
  Leader path current -> consume *> case lookup pressed current of
    Opens submenu -> env.setMode (Leader (path <> [ pressed ]) submenu)
    Runs action -> do
      env.setMode (Normal [])
      env.rememberChange (ChangedByMenu (path <> [ pressed ]))
      restoringFocus env.registry action
    Missing -> env.setMode (Normal [])
  Hinting typed hints -> consume *> case choose (typed <> pressed) hints of
    Chosen item -> env.setMode (Normal []) *> (snapshot env.registry >>= focusItem item)
    Narrowed remaining -> env.setMode (Hinting (typed <> pressed) remaining)
    NoHint -> env.setMode (Normal [])
  Helping _ -> consume *> env.setMode (Normal [])
  Filtering filter -> consume *> case edit pressed filter.query of
    Typed query -> filterBy env filter.container query
    Kept -> env.setMode (Normal [])
    Cleared -> clearFilter env
    Ignored -> pure unit
  Confirming { yes, no } -> consume *> case pressed of
    "y" -> env.setMode (Normal []) *> restoringFocus env.registry yes
    "Enter" -> env.setMode (Normal []) *> restoringFocus env.registry yes
    "n" -> env.setMode (Normal []) *> no
    "Escape" -> env.setMode (Normal []) *> no
    _ -> pure unit

-- | Keys the app has no use for are vim keys for the text in the focused item: `A`, `ciw` or `x` go into its field, which takes over from there.
handToText :: Env -> Array Key -> Effect Boolean
handToText env keys = do
  current <- snapshot env.registry
  focused <- focusedItemId
  -- An item with parts hands nothing over: its fields are one level down.
  let hasParts = maybe false (\id -> isJust (firstInside id current.tree)) focused
  editor <- if hasParts then pure Nothing else maybe (pure Nothing) editorWithin (focused >>= flip elementOf current)
  case editor of
    Just field | Array.all isCharacter keys -> focusEditor field *> typeKeys keys field $> true
    _ -> pure false
  where
  isCharacter key = String.length key == 1

-- | Hides the items of the list that don't match, and keeps focus on one that does.
filterBy :: Env -> ContainerId -> String -> Effect Unit
filterBy env container query = do
  before <- snapshot env.registry
  said <- traverse (\item -> textOf item.element <#> \text -> { id: item.id, text }) (itemsIn container before)
  let filter = { container, query, hidden: Set.fromFoldable (said # Array.filter (not <<< matches query <<< _.text) <#> _.id) }
  flushSync (env.setMode (Filtering filter) *> env.setFilter (Just filter))
  focused <- focusedItemId
  let onAHiddenItem = maybe true (flip Set.member filter.hidden) focused
  let anyLeft = Array.length said > Set.size filter.hidden
  when (onAHiddenItem && anyLeft) do
    after <- snapshot env.registry
    for_ (itemNear { container, index: 0 } after.tree) (flip focusItem after)

-- | Shows every item again, and keeps focus in the list.
clearFilter :: Env -> Effect Unit
clearFilter env = do
  filter <- env.readFilter
  flushSync (env.setMode (Normal []) *> env.setFilter Nothing)
  focusLost <- focusedItemId <#> isNothing
  when focusLost do
    after <- snapshot env.registry
    for_ (filter >>= \{ container } -> itemNear { container, index: 0 } after.tree) (flip focusItem after)

run :: Env -> Command -> Effect Unit
run env = case _ of
  Move count motion -> withFocused \focused current ->
    traverse_ (flip focusItem current) (navigate count motion focused current.tree)
  Operate operator target -> withFocused \focused current -> case operator of
    Delete -> dispatch focused current (inj (Proxy @"delete") (covered target focused current.tree))
    Yank -> dispatch focused current (inj (Proxy @"yank") (covered target focused current.tree))
    Change -> dispatch focused current (inj (Proxy @"change") focused)
  Paste -> withFocused \focused current -> dispatch focused current (inj (Proxy @"paste") focused)
  PasteBefore -> withFocused \focused current -> dispatch focused current (inj (Proxy @"pasteBefore") focused)
  Activate -> withFocused \focused current -> case firstInside focused current.tree of
    Just part -> focusItem part current
    Nothing -> open focused current
  EnterInsert -> withFocused \focused current -> case firstInside focused current.tree of
    Just part -> focusItem part current
    Nothing -> editInside focused current
  ShowHints -> snapshot env.registry >>= visibleHints >>= Hinting "" >>> env.setMode
  ShowHelp -> leaderMenu env >>= Helping >>> env.setMode
  OpenLeader -> leaderMenu env >>= Leader [] >>> env.setMode
  Undo count -> flushSync (env.timeline.undo count) >>= focusAfterTimeTravel env.registry
  Redo count -> flushSync (env.timeline.redo count) >>= focusAfterTimeTravel env.registry
  Repeat (Count times) -> env.lastChange >>= traverse_ \change ->
    traverse_ (replay env) (Array.replicate times change)
  Scroll motion -> do
    current <- snapshot env.registry
    focused <- focusedItemId
    scrollHalfPage (if motion == Up then -1.0 else 1.0) (focused >>= flip elementOf current)
  StartFilter -> withFocused \focused current -> for_ (placeOf focused current.tree) \{ container } -> do
    active <- env.readFilter
    filterBy env container (continuing container active)
  where
  -- `/` on a list that is already filtered carries on with its query, so it can be refined.
  continuing container = case _ of
    Just active | active.container == container -> active.query
    _ -> ""

  withFocused :: (ItemId -> Snapshot -> Effect Unit) -> Effect Unit
  withFocused act = do
    current <- snapshot env.registry
    focused <- focusedItemId
    case focused of
      Just item -> act item current
      Nothing -> for_ (Array.head (items current.tree)) (flip focusItem current)

  dispatch :: ItemId -> Snapshot -> Variant VimAction -> Effect Unit
  dispatch focused current action = do
    handler <- dispatchFor focused current
    for_ handler \send -> restoringFocus env.registry (send action)

  -- `Enter` on an item without parts: press it if it is a button, else go into its field, else let the app open it.
  open focused current = case elementOf focused current of
    Just element -> do
      pressable <- isPressable element
      editable <- firstEditableWithin element
      case pressable, editable of
        true, _ -> press element
        false, Just field -> focusElement field
        false, Nothing -> dispatch focused current (inj (Proxy @"activate") focused)
    Nothing -> dispatch focused current (inj (Proxy @"activate") focused)

  -- `i` on an item without parts: into its field, or the app's own way to change it.
  editInside focused current = do
    editable <- maybe (pure Nothing) firstEditableWithin (elementOf focused current)
    case editable of
      Just element -> focusElement element
      Nothing -> dispatch focused current (inj (Proxy @"change") focused)

-- | Changes are what `.` repeats; moving, yanking and opening menus are not.
changesDocument :: Command -> Boolean
changesDocument = case _ of
  Operate Delete _ -> true
  Paste -> true
  PasteBefore -> true
  _ -> false

-- | Runs a remembered change again, on whatever has focus now.
replay :: Env -> Change -> Effect Unit
replay env = case _ of
  ChangedBy command -> run env command
  ChangedByMenu path -> leaderMenu env >>= runPath path
  where
  runPath path current = case Array.uncons path of
    Nothing -> pure unit
    Just { head, tail } -> case lookup head current of
      Opens submenu -> runPath tail submenu
      Runs action -> restoringFocus env.registry action
      Missing -> pure unit

-- | Undo and redo bring the cursor back to where it was at that point in time.
focusAfterTimeTravel :: Registry -> Maybe ItemId -> Effect Unit
focusAfterTimeTravel registry wanted = do
  current <- snapshot registry
  for_ wanted (flip focusItem current)
  focusLost <- focusedItemId <#> isNothing
  when focusLost (for_ (Array.head (items current.tree)) (flip focusItem current))

-- | Runs an action that may remove the focused item, then focuses whatever took its place, and the list settles.
restoringFocus :: Registry -> Effect Unit -> Effect Unit
restoringFocus registry action = do
  before <- snapshot registry
  focused <- focusedItemId
  let place = focused >>= flip placeOf before.tree
  let list = focused >>= flip containerElementOf before
  flushSync action
  focusLost <- focusedItemId <#> isNothing
  when focusLost do
    after <- snapshot registry
    for_ (place >>= flip itemNear after.tree) (flip focusItem after)
    traverse_ settle list

-- | `SPC` shows the global menu plus, under `m`, the focused item's menu.
leaderMenu :: Env -> Effect Menu
leaderMenu env = do
  global <- env.globalMenu
  current <- snapshot env.registry
  itemMenu <- focusedItemId >>= maybe (pure Nothing) (flip menuOf current)
  pure (global <> itemSection itemMenu)
  where
  itemSection = case _ of
    Just itemMenu | not (isEmpty itemMenu) -> menu [ groupWithLabel "m" (text "this item") (entries itemMenu) ]
    _ -> mempty

visibleHints :: Snapshot -> Effect (Array Hint)
visibleHints current = do
  positions <- traverse positioned (allItems current.tree)
  let visible = Array.catMaybes positions
  pure (Array.zipWith (\label { item, left, top } -> { label, item, left, top }) (labelsFor (Array.length visible)) visible)
  where
  positioned item = case elementOf item current of
    Nothing -> pure Nothing
    Just element -> visiblePosition element <#> map \{ left, top } -> { item, left, top }

focusItem :: ItemId -> Snapshot -> Effect Unit
focusItem item current = traverse_ focusElement (elementOf item current)

-- | `Escape` leaves any text field for its item, `Enter` leaves single-line inputs. CodeMirror fields leave by themselves.
leaveTextField :: KeyboardEvent -> Effect Unit
leaveTextField event = do
  singleLine <- maybe (pure false) isSingleLineInput eventTarget
  inCodeMirror <- maybe (pure false) isInsideCodeMirror eventTarget
  when (not inCodeMirror && (key event == "Escape" || key event == "Enter" && singleLine)) do
    item <- maybe (pure Nothing) closestItem eventTarget
    for_ item \element -> preventDefault (toEvent event) *> focusElement element
  where
  eventTarget = target (toEvent event)
