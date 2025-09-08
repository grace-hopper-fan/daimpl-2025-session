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
-- n von cmd und SessionType entkoppeln?
def exec {A : Type} {n : Nat} {S : SessionType n} (cmd : Cmd A n S) (cmdStack: CmdStack n A) (applicationState : A) (channel : Channel MsgType) : IO ((CmdCont A) ⊕ A) := do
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
  | (CHOICE k proof1 cont) => do
      let msg ← primRecv channel
      --let test := MsgType.denoteMsgType msg
      let num := match msg with
      | Int => (denoteMsgType msg).natAbs

      -- TODO: vielleicht kann man das hier noch schöner machen
      -- k ist jetzt garantiert > 0 durch {h : 0 < k} im Constructor
      let label : Fin k := if proof2 : num < k then
        ⟨num, proof2⟩
      else
        ⟨0, by apply proof1⟩  -- Wir können den Beweis h : 0 < k direkt verwenden

      exec (cont label) cmdStack applicationState channel
  | (LOOP nextCommand) => do
      exec nextCommand (push cmdStack cmd) applicationState channel
  | (UNROLL loopBody nextCommand) => do
      exec loopBody (push cmdStack nextCommand) applicationState channel
  | (CONTINUE i) => do
      -- Dieser Fall existiert nur wenn n > 0
      match n with
      --| 0 => -- Dieser Fall sollte nie auftreten, da CONTINUE für n=0 nicht konstruierbar ist
      --  panic! "shouldn't be possible"
      | Nat.succ k => do
        let poppedStack := pop cmdStack i
        let newStackSize := toN (opposite i)
        pure (.inl ⟨newStackSize, poppedStack, applicationState⟩)


def restart (cmdCont: CmdCont A) (ch : Channel MsgType) : IO ((CmdCont A) ⊕ A) := do
  -- Dekonstruiere die Continuation in ihre Komponenten:
  -- n: Stack-Größe (eigentlich n+1, da CmdCont immer mindestens Größe 1 hat)
  -- cms: Command Stack mit Commands für verschiedene Rekursionsebenen
  -- st: Aktueller Application State
  let ⟨n, cms, st⟩ := cmdCont

  -- Hole das Command vom obersten Stack-Level (Index 0)
  -- cms 0 gibt ein Tupel (SessionType, Command) zurück
  match cms 0 with
  | ⟨sessiontype0, cmd0⟩ => do
    -- sessiontype0: Der Session Type für dieses Command (für Stack-Größe n+1)
    -- cmd0: Das Command mit Index (toN (opposite 0)) = n

    -- Erstelle einen neuen Stack durch Popping des obersten Elements
    -- pop1 reduziert die Stack-Größe von (n+1) auf n
    let poppedStack : CmdStack n A := pop1 cms

    -- Führe das Command mit dem gepoppten Stack aus
    -- Dies startet die eigentliche Ausführung des Programms neu
    let result : IO ((CmdCont A) ⊕ A) := exec cmd0 poppedStack st ch

    -- Gib das Ergebnis zurück
    -- Kann entweder eine neue Continuation (.inl) oder ein finales Ergebnis (.inr) sein
    result
