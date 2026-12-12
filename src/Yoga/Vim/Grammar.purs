module Yoga.Vim.Grammar
  ( Key
  , Count(..)
  , Motion(..)
  , Operator(..)
  , Target(..)
  , Command(..)
  , Step(..)
  , parse
  ) where

import Prelude

import Data.Array (span)
import Data.Array as Array
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.CodeUnits (fromCharArray, toCharArray)
import Data.String.CodeUnits as String

-- | A key as reported by `KeyboardEvent.key`, so `"j"`, `"G"`, `" "`, `"Escape"`. Control combinations are written like vim does: `"<C-r>"`.
type Key = String

newtype Count = Count Int

derive newtype instance Eq Count
derive newtype instance Show Count

data Motion = Down | Up | Left | Right | First | Last

derive instance Eq Motion

instance Show Motion where
  show = case _ of
    Down -> "Down"
    Up -> "Up"
    Left -> "Left"
    Right -> "Right"
    First -> "First"
    Last -> "Last"

data Operator = Delete | Yank | Change

derive instance Eq Operator

instance Show Operator where
  show = case _ of
    Delete -> "Delete"
    Yank -> "Yank"
    Change -> "Change"

-- | What an operator acts on: `3dd` is `Lines (Count 3)`, `d2j` is `Along (Count 2) Down`.
data Target = Lines Count | Along Count Motion

derive instance Eq Target

instance Show Target where
  show = case _ of
    Lines count -> "(Lines " <> show count <> ")"
    Along count motion -> "(Along " <> show count <> " " <> show motion <> ")"

data Command
  = Move Count Motion
  | Operate Operator Target
  | Paste
  | PasteBefore
  | Activate
  | EnterInsert
  | ShowHints
  | ShowHelp
  | OpenLeader
  | Undo Count
  | Redo Count
  | Repeat Count
  | StartFilter
  | Scroll Motion

derive instance Eq Command

instance Show Command where
  show = case _ of
    Move count motion -> "(Move " <> show count <> " " <> show motion <> ")"
    Operate operator target -> "(Operate " <> show operator <> " " <> show target <> ")"
    Paste -> "Paste"
    PasteBefore -> "PasteBefore"
    Activate -> "Activate"
    EnterInsert -> "EnterInsert"
    ShowHints -> "ShowHints"
    ShowHelp -> "ShowHelp"
    OpenLeader -> "OpenLeader"
    Undo count -> "(Undo " <> show count <> ")"
    Redo count -> "(Redo " <> show count <> ")"
    Repeat count -> "(Repeat " <> show count <> ")"
    StartFilter -> "StartFilter"
    Scroll motion -> "(Scroll " <> show motion <> ")"

-- | The result of reading the keys typed so far.
data Step a = NeedMore | Done a | Wrong

derive instance Eq a => Eq (Step a)
derive instance Functor Step

instance Show a => Show (Step a) where
  show = case _ of
    NeedMore -> "NeedMore"
    Done a -> "(Done " <> show a <> ")"
    Wrong -> "Wrong"

-- | Reads vim's `[count] operator [count] motion` grammar.
parse :: Array Key -> Step Command
parse keys = do
  let counted = readCount keys
  readCommand counted.count counted.rest

readCommand :: Count -> Array Key -> Step Command
readCommand count = case _ of
  [] -> NeedMore
  [ "p" ] -> Done Paste
  [ "P" ] -> Done PasteBefore
  [ "Enter" ] -> Done Activate
  [ "i" ] -> Done EnterInsert
  [ "f" ] -> Done ShowHints
  [ "?" ] -> Done ShowHelp
  [ " " ] -> Done OpenLeader
  [ "u" ] -> Done (Undo count)
  [ "<C-r>" ] -> Done (Redo count)
  [ "." ] -> Done (Repeat count)
  [ "/" ] -> Done StartFilter
  [ "<C-d>" ] -> Done (Scroll Down)
  [ "<C-u>" ] -> Done (Scroll Up)
  keys -> case Array.uncons keys of
    Just { head, tail } | Just operator <- operatorFor head -> readOperation count operator tail
    _ -> readMotion keys <#> Move count

readOperation :: Count -> Operator -> Array Key -> Step Command
readOperation count operator = case _ of
  [ key ] | operatorFor key == Just operator -> Done (Operate operator (Lines count))
  keys -> do
    let motionCount = readCount keys
    readMotion motionCount.rest <#> \motion -> Operate operator (Along (count `times` motionCount.count) motion)
  where
  times (Count a) (Count b) = Count (a * b)

readMotion :: Array Key -> Step Motion
readMotion = case _ of
  [] -> NeedMore
  [ "j" ] -> Done Down
  [ "ArrowDown" ] -> Done Down
  [ "k" ] -> Done Up
  [ "ArrowUp" ] -> Done Up
  [ "h" ] -> Done Left
  [ "ArrowLeft" ] -> Done Left
  [ "l" ] -> Done Right
  [ "ArrowRight" ] -> Done Right
  [ "G" ] -> Done Last
  [ "g" ] -> NeedMore
  [ "g", "g" ] -> Done First
  _ -> Wrong

operatorFor :: Key -> Maybe Operator
operatorFor = case _ of
  "d" -> Just Delete
  "y" -> Just Yank
  "c" -> Just Change
  _ -> Nothing

-- | Splits off a leading count. A leading `0` is not a count, as in vim.
readCount :: Array Key -> { count :: Count, rest :: Array Key }
readCount keys = case Array.head keys of
  Just "0" -> { count: Count 1, rest: keys }
  _ -> do
    let { init: digits, rest } = span isDigit keys
    { count: Count (fromMaybe 1 (Int.fromString (joined digits))), rest }
  where
  isDigit key = String.length key == 1 && key >= "0" && key <= "9"
  joined digits = fromCharArray (digits >>= toCharArray)
