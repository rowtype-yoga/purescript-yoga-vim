-- | Turns key presses into focus moves, dispatched actions and menus.
module Yoga.Vim.Engine
  ( Mode(..)
  , Env
  , Change
  , handleKey
  , run
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_, traverse_)
import Data.Maybe (Maybe(..), isNothing, maybe)
import Data.Traversable (traverse)
import Data.Variant (Variant, inj)
import Effect (Effect)
import Type.Proxy (Proxy(..))
import Web.Event.Event (preventDefault, target)
import Web.UIEvent.KeyboardEvent (KeyboardEvent, altKey, ctrlKey, key, metaKey, toEvent)
import Yoga.React.DOM (text)
import Yoga.Vim.DOM (closestItem, firstEditableWithin, flushSync, focusElement, focusedItemId, isInsideCodeMirror, isSingleLineInput, isTypingTarget, onDocumentKeydown, visiblePosition)
import Yoga.Vim.Grammar (Command(..), Count(..), Key, Operator(..), Step(..), parse)
import Yoga.Vim.Hints (Hint, HintStep(..), choose, labelsFor)
import Yoga.Vim.Menu (Lookup(..), Menu, entries, groupWithLabel, isEmpty, lookup, menu)
import Yoga.Vim.Registry (Registry, Snapshot, VimAction, dispatchFor, elementOf, menuOf, snapshot)
import Yoga.Vim.Timeline (Timeline)
import Yoga.Vim.Tree (ItemId, covered, itemNear, items, navigate, placeOf)

data Mode
  = Normal (Array Key)
  | Leader (Array Key) Menu
  | Hinting String (Array Hint)
  | Helping Menu

type Env =
  { registry :: Registry
  , readMode :: Effect Mode
  , setMode :: Mode -> Effect Unit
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
  mode <- env.readMode
  case vimKey event of
    Nothing -> pure unit
    Just pressed
      | typing -> leaveTextField event
      | otherwise -> stepIn env mode pressed (preventDefault (toEvent event))

-- | The key as the grammar spells it. Other modifier combinations stay with the browser.
vimKey :: KeyboardEvent -> Maybe Key
vimKey event
  | Array.elem (key event) modifierKeys = Nothing
  | ctrlKey event && key event == "r" = Just "<C-r>"
  | ctrlKey event || metaKey event || altKey event = Nothing
  | otherwise = Just (key event)

modifierKeys :: Array Key
modifierKeys = [ "Shift", "Control", "Alt", "Meta", "CapsLock" ]

stepIn :: Env -> Mode -> Key -> Effect Unit -> Effect Unit
stepIn env mode pressed consume = case mode of
  Normal pending -> case parse (pending <> [ pressed ]) of
    NeedMore -> consume *> env.setMode (Normal (pending <> [ pressed ]))
    Done command -> do
      consume
      env.setMode (Normal [])
      when (changesDocument command) (env.rememberChange (ChangedBy command))
      run env command
    Wrong -> unless (Array.null pending) consume *> env.setMode (Normal [])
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

run :: Env -> Command -> Effect Unit
run env = case _ of
  Move count motion -> withFocused \focused current ->
    traverse_ (flip focusItem current) (navigate count motion focused current.tree)
  Operate operator target -> withFocused \focused current -> case operator of
    Delete -> dispatch focused current (inj (Proxy @"delete") (covered target focused current.tree))
    Yank -> dispatch focused current (inj (Proxy @"yank") (covered target focused current.tree))
    Change -> dispatch focused current (inj (Proxy @"change") focused)
  Paste -> withFocused \focused current -> dispatch focused current (inj (Proxy @"paste") focused)
  Activate -> withFocused \focused current -> dispatch focused current (inj (Proxy @"activate") focused)
  EnterInsert -> withFocused \focused current -> do
    editable <- maybe (pure Nothing) firstEditableWithin (elementOf focused current)
    case editable of
      Just element -> focusElement element
      Nothing -> dispatch focused current (inj (Proxy @"change") focused)
  ShowHints -> snapshot env.registry >>= visibleHints >>= Hinting "" >>> env.setMode
  ShowHelp -> leaderMenu env >>= Helping >>> env.setMode
  OpenLeader -> leaderMenu env >>= Leader [] >>> env.setMode
  Undo count -> flushSync (env.timeline.undo count) >>= focusAfterTimeTravel env.registry
  Redo count -> flushSync (env.timeline.redo count) >>= focusAfterTimeTravel env.registry
  Repeat (Count times) -> env.lastChange >>= traverse_ \change ->
    traverse_ (replay env) (Array.replicate times change)
  where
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

-- | Changes are what `.` repeats; moving, yanking and opening menus are not.
changesDocument :: Command -> Boolean
changesDocument = case _ of
  Operate Delete _ -> true
  Paste -> true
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

-- | Runs an action that may remove the focused item, then focuses whatever took its place.
restoringFocus :: Registry -> Effect Unit -> Effect Unit
restoringFocus registry action = do
  before <- snapshot registry
  place <- focusedItemId <#> (_ >>= flip placeOf before.tree)
  flushSync action
  focusLost <- focusedItemId <#> isNothing
  when focusLost do
    after <- snapshot registry
    for_ (place >>= flip itemNear after.tree) (flip focusItem after)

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
  positions <- traverse positioned (items current.tree)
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
