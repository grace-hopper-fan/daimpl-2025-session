import Std.Sync.Channel

import LeanSessionTypes.BasicTypes
import LeanSessionTypes.ChannelAPI

open SessionType
open MsgType
open Cmd

def exec {A: ApplicationState α} {S : SessionType} (cmd : Cmd A S) (applicationState : ApplicationState α) (channel : Channel MsgType) : IO (ApplicationState α) := do
  match cmd with
    | CLOSE => do
      primClose channel
      pure applicationState
    | (SEND getMsgFromState nextCommand) => do
        let (applicationState, message) := getMsgFromState applicationState -- maps A -> A x MsgType
        primSend channel message
        exec nextCommand applicationState channel -- SEND does not modify the application state (in 2.1) but it is up to the user to do so
    | (RECV putMsgToState nextCommand) => do
        let message ← primRecv channel
        let applicationState := putMsgToState message applicationState -- maps MsgType x A -> A
        exec nextCommand applicationState channel
    | (SELECT i nextCommand) => do -- i is a branch index, nextCommand is the command for branch i
        primSend channel (MsgType.INT i.val) -- sends the branch label
        exec nextCommand applicationState channel -- executes branch i
    | (DSELECT getl getNextCommand) => do
        let (applicationState, label) := getl applicationState -- getl takes ApplicationState nimmt and returns the application state and the branch label
        primSend channel (MsgType.INT label.val) -- sends the branch label
        let nextCommand := getNextCommand label -- getNextCommand returns the command for the branch with index label
        exec nextCommand applicationState channel -- executes branch i
    | (@CHOICE _ _ k _ continuation) => do -- continuation maps
      let labelNat := (denoteMsgType (← primRecv channel)).natAbs
      if h : labelNat < k then
        let label : Fin k := ⟨labelNat, h⟩
        exec (continuation label) applicationState channel
      else
        throw (IO.userError s!"Invalid branch index: {labelNat} >= {k}")
