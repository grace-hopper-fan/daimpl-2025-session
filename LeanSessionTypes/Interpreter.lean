import Std.Sync.Channel

import LeanSessionTypes.BasicTypes
import LeanSessionTypes.ChannelAPI

open SessionType
open MsgType
open Cmd
open CmdStack

-- inductive Cmd (A: Type): Nat → SessionType n → Type where -- A is an ApplicationState
-- partial: tells Lean that the termination of the function depends on the input program not the structure itself, maybe we need CmdCont anyways
partial def exec {A : Type} {n : Nat} {S : SessionType n} (cmd : Cmd A n S) (cmdStack: CmdStack n A) (applicationState : A) (channel : Channel MsgType) : IO (A) := do
  match cmd with
    | CLOSE => do
      primClose channel
      pure applicationState
    | (SEND getMsgFromState nextCommand) => do
        let (applicationState, message) := getMsgFromState applicationState -- maps A -> A x MsgType
        primSend channel message
        exec nextCommand cmdStack applicationState channel -- SEND does not modify the application state (in 2.1) but it is up to the user to do so
    | (RECV putMsgToState nextCommand) => do
        let message ← primRecv channel
        let applicationState := putMsgToState message applicationState -- maps MsgType x A -> A
        exec nextCommand cmdStack applicationState channel
    | (SELECT i nextCommand) => do -- i is a branch index, nextCommand is the command for branch i
        primSend channel (MsgType.INT i.val) -- sends the branch label
        exec nextCommand cmdStack applicationState channel -- executes branch i
    | (DSELECT getl getNextCommand) => do
        let (applicationState, label) := getl applicationState -- getl takes ApplicationState nimmt and returns the application state and the branch label
        primSend channel (MsgType.INT label.val) -- sends the branch label
        let nextCommand := getNextCommand label -- getNextCommand returns the command for the branch with index label
        exec nextCommand cmdStack applicationState channel -- executes branch i
    | (CHOICE k proof1 cont) => do
        let msg ← primRecv channel
        let num := match msg with
          | MsgType.INT n => n.natAbs
          | _ => 0

        -- k ist jetzt garantiert > 0 durch {h : 0 < k} im Constructor
        let label : Fin k := if proof2 : num < k then
          ⟨num, proof2⟩
        else
          ⟨0, by apply proof1⟩  -- Wir können den Beweis h : 0 < k direkt verwenden

        exec (cont label) cmdStack applicationState channel
    | (LOOP nextCommand) => do
        exec nextCommand (push nextCommand cmdStack) applicationState channel
    | (UNROLL loopBody nextCommand) => do
        exec loopBody (push nextCommand cmdStack) applicationState channel
    | (CONTINUE i) => do
        match (pop i cmdStack) with
          | some (newCmdStack, ⟨stackSessionType, nextCommand⟩) =>
            exec nextCommand newCmdStack applicationState channel -- im Paper wird an dieser Stelle ein restart durchgeführt. Ich sehe aber nicht warum das nötig ist?
          | none =>
            throw (IO.userError "Invalid CONTINUE index") -- should never happen when program is correct
