-- | What every vim component can reach: the registry, its container, and a way to run commands.
module Yoga.Vim.Scope
  ( Scope
  , scopeContext
  ) where

import Prelude

import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Unsafe (unsafePerformEffect)
import React.Basic (ReactContext, createContext)
import Yoga.Vim.Grammar (Command)
import Yoga.Vim.Registry (Registry)
import Yoga.Vim.Tree (ContainerId)

type Scope = { registry :: Registry, parent :: Maybe ContainerId, perform :: Command -> Effect Unit }

scopeContext :: ReactContext (Maybe Scope)
scopeContext = unsafePerformEffect (createContext Nothing)
