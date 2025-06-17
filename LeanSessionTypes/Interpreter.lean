import Std.Sync.Channel

import LeanSessionTypes.BasicTypes
import LeanSessionTypes.ChannelAPI

open SessionType
open MsgType
open Cmd

def exec {A : Type} {S : SessionType} (cmd : Cmd A S) (applicationState : A) (channel : Channel MsgType) : IO (A) := do
  match cmd with
    | CLOSE => do
      primClose channel
      pure applicationState
    | (SEND getMsgFromState nextCommand) => do
        let (newApplicationState, message) := getMsgFromState applicationState -- Funktion mapt A -> A x MsgType
        primSend channel message
        exec nextCommand newApplicationState channel
    | (RECV putMsgToState nextCommand) => do
        let message ← primRecv channel
        let newApplicationState := putMsgToState message applicationState -- Funktion mapt MsgType x A -> A
        exec nextCommand newApplicationState channel


--def runServer {A : Type} {S : SessionType} (cmd : Cmd A S) (initialState : A) : IO A := do
  --let channel ← primAccept
  --exec cmd initialState channel
