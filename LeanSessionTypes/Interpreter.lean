import Std.Sync.Channel

import LeanSessionTypes.BasicTypes
import LeanSessionTypes.ChannelAPI

open SessionType
open MsgType
open Cmd

-- inductive Cmd (A: Type): Nat → SessionType n → Type where -- A is an ApplicationState

def exec {A : Type} {n : Nat} {S : SessionType n} (cmd : Cmd A n S) (applicationState : A) (channel : Channel MsgType) : IO A := do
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

        exec (cont label) applicationState channel
    | (LOOP nextCommand) => do
        sorry
    | (CONTINUE i) => do
        sorry
    | (UNROLL loopBody nextCommand) => do
        sorry
