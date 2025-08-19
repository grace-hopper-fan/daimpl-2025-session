import Std.Sync.Channel

import LeanSessionTypes.BasicTypes
import LeanSessionTypes.ChannelAPI
import LeanSessionTypes.Recursion.RecursionDefinitions
import LeanSessionTypes.Recursion.CmdStackPush
import LeanSessionTypes.Recursion.CmdStackPop1
import LeanSessionTypes.Recursion.CmdStackPop


open SessionType
open MsgType
open Cmd

-- inductive Cmd (A: Type): Nat → SessionType n → Type where -- A is an ApplicationState
-- partial: tells Lean that the termination of the function depends on the input program not the structure itself, maybe we need CmdCont anyways
noncomputable def exec {A : Type} {n : Nat} {S : SessionType n} (cmd : Cmd A n S) (cmdStack: CmdStack n A) (applicationState : A) (channel : Channel MsgType) : IO ((CmdCont A) ⊕ A) := do
  match cmd with
  | CLOSE => do
    primClose channel
    pure (.inr applicationState)
  | (SEND getMsgFromState nextCommand) => do
      let (applicationState, message) := getMsgFromState applicationState
      primSend channel message
      exec nextCommand cmdStack applicationState channel
  | (RECV putMsgToState nextCommand) => do
      let message ← primRecv channel
      let applicationState := putMsgToState message applicationState
      exec nextCommand cmdStack applicationState channel
  | (SELECT i nextCommand) => do
      primSend channel (MsgType.INT i.val)
      exec nextCommand cmdStack applicationState channel
  | (LOOP nextCommand) => do
      exec nextCommand (push cmdStack cmd) applicationState channel
  | (UNROLL loopBody nextCommand) => do
      exec loopBody (push cmdStack nextCommand) applicationState channel
  | (CONTINUE i) => do
      -- Dieser Fall existiert nur wenn n > 0
      match n with
      | 0 => -- Dieser Fall sollte nie auftreten, da CONTINUE für n=0 nicht konstruierbar ist
        panic! "CONTINUE with n=0 should be impossible"
      | Nat.succ k => do
        let poppedStack := pop cmdStack i
        let newStackSize := toN (opposite i)
        pure (.inl ⟨newStackSize, poppedStack, applicationState⟩)


-- Hier muss weitergearbeitet werden, das ist nur ein Zwischenstand
def restart (cmdCont: CmdCont A) (ch : Channel MsgType) : IO ((CmdCont A) ⊕ A) := do
  let ⟨n, cms, st⟩ := cmdCont
  match cms 0 with
  | ⟨s0, cmd0⟩ =>
    let result : IO ((CmdCont A) ⊕ A) := exec cmd0 (pop1 cms) st ch
    result
