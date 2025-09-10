import Std.Sync.Channel

import LeanSessionTypes.BasicTypes
import LeanSessionTypes.ChannelAPI

/--
Helper function used in `Cmd.SELECT` to convert an `Int` to a `MsgType.int.denoteMsgType`
-/
def toMsgTypeInt (x : Int) : MsgType.int.denoteMsgType := x


/--
Helper function used in `Cmd.CHOICE` to convert an `Int` to a `MsgType.int.denoteMsgType`
-/
def fromMsgTypeIntToInt (x : MsgType.int.denoteMsgType) : Int := x


/--
Implementation of the interpreter.

This is used to execute a `Cmd` with a given application state and channel API.

`exec cmd state channelAPI (channel := channel)` executes the interpreter with a given command, application state, and channel API.
-/
def exec {App : Type} {S : SessionType} (cmd : Cmd App S) (applicationState : App) (channelAPI : Channel) {channel: channelAPI.ch}: IO App := do
  match cmd with
    | Cmd.CLOSE => do
      pure applicationState

    | (Cmd.SEND getMsgFromState nextCommand (T:=T)) => do
      let (applicationState, message) := getMsgFromState applicationState -- maps A -> A x MsgType
      channelAPI.primSend message channel
      exec nextCommand applicationState channelAPI (channel := channel)

    | (Cmd.RECV putMsgToState nextCommand (T:=T)) => do
      let message ← channelAPI.primRecv channel
      let applicationState := putMsgToState message applicationState -- maps MsgType x A -> A
      exec nextCommand applicationState channelAPI (channel := channel)

    | (Cmd.SELECT i nextCommand) => do -- i is a branch index, nextCommand is the command for branch i
      channelAPI.primSend (toMsgTypeInt i) channel -- sends the branch label as an Int
      exec nextCommand applicationState channelAPI (channel := channel) -- executes branch i

    | (Cmd.DSELECT getl getNextCommand) => do
      let (applicationState, label) := getl applicationState -- getl takes an ApplicationState and returns the application state and the branch label
      channelAPI.primSend (toMsgTypeInt label) channel -- sends the branch label as an Int
      let nextCommand := getNextCommand label -- getNextCommand returns the command for the branch with index label
      exec nextCommand applicationState channelAPI (channel := channel) -- executes branch i

    | (Cmd.CHOICE k proof1 cont) => do
      let msg ← channelAPI.primRecv channel
      let num := match msg with
      | Int => (fromMsgTypeIntToInt msg).natAbs
      let label : Fin k := if proof2 : num < k then
        ⟨num, proof2⟩
      else
        ⟨0, by apply proof1⟩
      exec (cont label) applicationState channelAPI (channel := channel)
