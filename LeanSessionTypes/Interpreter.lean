import Std.Sync.Channel

import LeanSessionTypes.BasicTypes
import LeanSessionTypes.ChannelAPI

open SessionType
open MsgType
open Cmd

def exec {A: ApplicationState} {S : SessionType} (cmd : Cmd A S) (applicationState : ApplicationState) (channel : Channel MsgType) : IO (ApplicationState) := do
  match cmd with
    | CLOSE => do
      primClose channel
      pure applicationState
    | (SEND getMsgFromState nextCommand) => do
        let (applicationState, message) := getMsgFromState applicationState -- Funktion mapt A -> A x MsgType
        primSend channel message
        exec nextCommand applicationState channel -- die SEND funktion kann den applicationState (zmd in 2.1) eigentlich nicht modifizieren, das wird hier aber dem user überlassen (machen die im Paper aber genauso)
    | (RECV putMsgToState nextCommand) => do
        let message ← primRecv channel
        let applicationState := putMsgToState message applicationState -- Funktion mapt MsgType x A -> A
        exec nextCommand applicationState channel


--def runServer {A : Type} {S : SessionType} (cmd : Cmd A S) (initialState : A) : IO A := do
  --let channel ← primAccept
  --exec cmd initialState channel
