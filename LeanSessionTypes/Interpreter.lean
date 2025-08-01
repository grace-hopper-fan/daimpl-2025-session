import Std.Sync.Channel

import LeanSessionTypes.BasicTypes
import LeanSessionTypes.ChannelAPI





def exec {T:MsgType} {App : Type} {S : SessionType} (cmd : Cmd App S) (applicationState : App) (channel : Channel (T.denoteMsgType)) : IO App := do

  match cmd with
    | Cmd.CLOSE => do
      --primClose channel
      pure applicationState

    | (Cmd.SEND getMsgFromState nextCommand (S:=S)) => do
        let (applicationState, message) := getMsgFromState applicationState -- maps A -> A x MsgType
        channel.primSend message channel -- TODO: hier kann nicht das passende T gefunden werden
        exec nextCommand applicationState channel -- SEND does not modify the application state (in 2.1) but it is up to the user to do so

    | (Cmd.RECV putMsgToState nextCommand) => do
        let message ← channel.primRecv channel
        let applicationState := putMsgToState message applicationState -- maps MsgType x A -> A
        exec nextCommand applicationState channel
    | (Cmd.SELECT i nextCommand) => do -- i is a branch index, nextCommand is the command for branch i
        --primSend channel (toMsgType i) -- sends the branch label
        exec nextCommand applicationState channel -- executes branch i
    | (Cmd.DSELECT getl getNextCommand) => do
        let (applicationState, label) := getl applicationState -- getl takes ApplicationState nimmt and returns the application state and the branch label
        primSend channel (toMsgTypeInt label) -- sends the branch label
        let nextCommand := getNextCommand label -- getNextCommand returns the command for the branch with index label
        exec nextCommand applicationState channel -- executes branch i
    | (Cmd.CHOICE k proof1 cont) => do
        let msg ← primRecv channel
        let num := match msg with
          | MsgType.int => extractInt msg  -- Extract the absolute value of the integer from MsgType
          | _ => 0

        -- k ist jetzt garantiert > 0 durch {h : 0 < k} im Constructor
        let label : Fin k := if proof2 : num < k then
          ⟨num, proof2⟩
        else
          ⟨0, by apply proof1⟩  -- Wir können den Beweis h : 0 < k direkt verwenden

        exec (cont label) applicationState channel
