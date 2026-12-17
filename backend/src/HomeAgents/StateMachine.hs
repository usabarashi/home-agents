{-# LANGUAGE DerivingStrategies #-}

module HomeAgents.StateMachine
  ( TaskEvent (..)
  , TransitionError (..)
  , transition
  ) where

import HomeAgents.Types (FailureReason, TaskState (..), isTerminal)

data TaskEvent
  = Dispatch
  | AgentReady
  | Complete
  | Fail FailureReason
  | RequestCancel
  | TeardownComplete
  | HostRestart
  deriving stock (Eq, Show)

data TransitionError
  = TerminalState TaskState
  | InvalidTransition TaskState TaskEvent
  deriving stock (Eq, Show)

transition :: TaskState -> TaskEvent -> Either TransitionError TaskState
transition state event
  | isTerminal state = Left (TerminalState state)
  | otherwise = case (state, event) of
      (Queued, Dispatch) -> Right Starting
      (Queued, RequestCancel) -> Right Cancelling
      (Queued, Fail _) -> Right Failed
      (Starting, AgentReady) -> Right Running
      (Starting, RequestCancel) -> Right Cancelling
      (Starting, Fail _) -> Right Failed
      (Starting, HostRestart) -> Right Interrupted
      (Running, Complete) -> Right Succeeded
      (Running, RequestCancel) -> Right Cancelling
      (Running, Fail _) -> Right Failed
      (Running, HostRestart) -> Right Interrupted
      (Cancelling, RequestCancel) -> Right Cancelling
      (Cancelling, Fail _) -> Right Failed
      (Cancelling, TeardownComplete) -> Right Cancelled
      (Cancelling, HostRestart) -> Right Interrupted
      _ -> Left (InvalidTransition state event)
