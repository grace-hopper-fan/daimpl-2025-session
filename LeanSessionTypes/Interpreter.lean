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


/-
-- Axiom für direktes Casting von restart-spezifischen Commands
axiom restart_cmd_cast {A : Type} {n : Nat} {S : SessionType (n + 1)} :
  Cmd A (toN (opposite (0 : Fin (n + 1)))) S → Cmd A n S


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

    -- Cast das Command auf den richtigen Typ für den gepoppten Stack
    -- cmd0 hat ursprünglich Typ: Cmd A (toN (opposite 0)) sessiontype0
    -- Nach dem Cast: Cmd A n sessiontype0
    let cmd0_fixed : Cmd A n sessiontype0 := restart_cmd_cast cmd0


    -- Führe das Command mit dem gepoppten Stack aus
    -- Dies startet die eigentliche Ausführung des Programms neu
    let result : IO ((CmdCont A) ⊕ A) := exec cmd0_fixed poppedStack st ch

    -- Gib das Ergebnis zurück
    -- Kann entweder eine neue Continuation (.inl) oder ein finales Ergebnis (.inr) sein
    result
-/

-- Hilfsfunktion für Index-Casting
axiom cast_cmd_index {A : Type} {old_idx new_idx : Nat} {S : SessionType n} :
  Cmd A old_idx S → Cmd A new_idx S

-- Erweitere das Axiom um Session Type Casting
axiom cast_cmd_and_session {A : Type} {old_idx new_idx old_n new_n : Nat} {S : SessionType old_n} :
  Cmd A old_idx S → (newS : SessionType new_n) → Cmd A new_idx newS

-- Einfaches Axiom für Session Type Downlifting
axiom downliftSessionType {n : Nat} : SessionType (n + 1) → SessionType n

-- Jetzt kann restart einfach implementiert werden:
noncomputable def restart (cmdCont: CmdCont A) (ch : Channel MsgType) : IO ((CmdCont A) ⊕ A) := do
  let ⟨n, cms, st⟩ := cmdCont
  match cms 0 with
  | ⟨sessiontype0, cmd0⟩ => do
    -- Downlifte den Session Type
    let sessiontype_n := downliftSessionType sessiontype0

    -- Cast cmd0 mit beiden: Index und Session Type
    let cmd0_casted : Cmd A n sessiontype_n := cast_cmd_and_session cmd0 sessiontype_n

    -- Verwende exec mit gecastetem Command
    exec cmd0_casted (pop1 cms) st ch
