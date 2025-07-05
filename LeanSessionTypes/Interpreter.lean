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
        let (applicationState, message) := getMsgFromState applicationState -- Funktion mapt A -> A x MsgType
        primSend channel message
        exec nextCommand applicationState channel -- die SEND funktion kann den applicationState (zmd in 2.1) eigentlich nicht modifizieren, das wird hier aber dem user überlassen (machen die im Paper aber genauso)
    | (RECV putMsgToState nextCommand) => do
        let message ← primRecv channel
        let applicationState := putMsgToState message applicationState -- Funktion mapt MsgType x A -> A
        exec nextCommand applicationState channel
    | (SELECT i nextCommand) => do -- i ist das Label und nextCommmand ist der zugehörige Cmd
        primSend channel (MsgType.INT i.val) -- sendet die Branch-Nummer
        exec nextCommand applicationState channel -- führt den Branch i aus
    | (@CHOICE _ _ k _ continuation) => do -- continuation ist eine Funktion, die ein Label auf den zugehörigen Cmd mapt
      let labelNat := (denoteMsgType (← primRecv channel)).natAbs
      if h : labelNat < k then
        let label : Fin k := ⟨labelNat, h⟩
        exec (continuation label) applicationState channel
      else
        throw (IO.userError s!"Invalid branch index: {labelNat} >= {k}")
