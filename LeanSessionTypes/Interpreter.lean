import Std.Sync.Channel

import LeanSessionTypes.BasicTypes
import LeanSessionTypes.ChannelAPI





def exec {T:MsgType} {App : Type} {S : SessionType} (cmd : Cmd App S) (applicationState : App) (channelAPI : Channel) {channel: channelAPI.ch}: IO App := do

  match cmd with
    | Cmd.CLOSE => do
      pure applicationState

    | (Cmd.SEND getMsgFromState nextCommand (T:=T)) => do
        let (applicationState, message) := getMsgFromState applicationState -- maps A -> A x MsgType
        channelAPI.primSend message channel
        exec nextCommand applicationState channelAPI (channel := channel)

    | (Cmd.RECV putMsgToState nextCommand) => do
        let message ← channelAPI.primRecv channel
        let applicationState := putMsgToState message applicationState -- maps MsgType x A -> A
        exec nextCommand applicationState channelAPI (channel := channel)
    /-
    | (Cmd.SELECT i nextCommand) => do -- i is a branch index, nextCommand is the command for branch i
        channelAPI.primSend i channel -- sends the branch label
        exec nextCommand applicationState channelAPI -- executes branch i
    | (Cmd.DSELECT getl getNextCommand) => do
        let (applicationState, label) := getl applicationState -- getl takes ApplicationState nimmt and returns the application state and the branch label
        channelAPI.primSend label channel -- sends the branch label
        let nextCommand := getNextCommand label -- getNextCommand returns the command for the branch with index label
        exec nextCommand applicationState channelAPI -- executes branch i
    | (Cmd.CHOICE k proof1 cont) => do
        let msg ← channelAPI.primRecv channel

        let num := match msg with
        | MsgType.int =>
            let intValue : Int := msg.denoteMsgType
            intValue.natAbs
        | MsgType.bool => 0 -- Default value for bool, as it cannot be used in a choice

        -- k ist jetzt garantiert > 0 durch {h : 0 < k} im Constructor
        let label : Fin k := if proof2 : num < k then
          ⟨num, proof2⟩
        else
          ⟨0, by apply proof1⟩  -- Wir können den Beweis h : 0 < k direkt verwenden

        exec (cont label) applicationState channelAPI
-/
