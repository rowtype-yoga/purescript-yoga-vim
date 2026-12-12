-- | What every vim component can reach: the registry, its container, a way to run commands, and where to report the vim mode of a focused text field.
module Yoga.Vim.Scope
  ( Scope
  , scopeContext
  ) where

import Prelude

import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Unsafe (unsafePerformEffect)
import React.Basic (ReactContext, createContext)
import Yoga.Vim.CodeMirror (VimMode)
import Yoga.Vim.Engine (Question)
import Yoga.Vim.Grammar (Command)
import Yoga.Vim.Registry (Registry)
import Data.Set (Set)
import Yoga.Vim.Tree (ContainerId, ItemId)

type Scope =
  { registry :: Registry
  , parent :: Maybe ContainerId
  , owner :: Maybe ItemId
  , perform :: Command -> Effect Unit
  , reportTextMode :: Maybe VimMode -> Effect Unit
  , hidden :: Set ItemId
  , ask :: Question -> Effect Unit
  , dismiss :: Effect Unit
  }

scopeContext :: ReactContext (Maybe Scope)
scopeContext = unsafePerformEffect (createContext Nothing)
