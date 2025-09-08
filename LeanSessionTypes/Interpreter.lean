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

def toMsgTypeInt (x : Int) : MsgType.int.denoteMsgType := x
def fromMsgTypeIntToInt (x : MsgType.int.denoteMsgType) : Int := x

-- inductive Cmd (A: Type): Nat → SessionType n → Type where -- A is an ApplicationState
-- partial: tells Lean that the termination of the function depends on the input program not the structure itself, maybe we need CmdCont anyways
-- n von cmd und SessionType entkoppeln?
def exec {A : Type} {n : Nat} {S : SessionType n}
  (cmd : Cmd A n S)
  (cmdStack: CmdStack n A)
  (applicationState : A)
  (channelAPI : Channel) {channel: channelAPI.ch}
  : IO ((CmdCont A) ⊕ A) := do

  match cmd with
  | Cmd.CLOSE => do
    channelAPI.primClose channel
    pure (.inr applicationState)

  | (Cmd.SEND getMsgFromState nextCommand (T:=T)) => do
      let (applicationState, message) := getMsgFromState applicationState -- maps A -> A x MsgType
      channelAPI.primSend message channel
      exec nextCommand cmdStack applicationState channelAPI (channel := channel)

  | (Cmd.RECV putMsgToState nextCommand (T:=T)) => do
      let message ← channelAPI.primRecv channel
      let applicationState := putMsgToState message applicationState -- maps MsgType x A -> A
      exec nextCommand cmdStack applicationState channelAPI (channel := channel)
  | (Cmd.SELECT i nextCommand) => do -- i is a branch index, nextCommand is the command for branch i
      channelAPI.primSend (toMsgTypeInt i) channel -- sends the branch label -- TODO: stimmt das so?
      exec nextCommand cmdStack applicationState channelAPI (channel := channel) -- executes branch i
  | (Cmd.DSELECT getl getNextCommand) => do
      let (applicationState, label) := getl applicationState -- getl takes ApplicationState nimmt and returns the application state and the branch label
      channelAPI.primSend (toMsgTypeInt label) channel -- sends the branch label
      let nextCommand := getNextCommand label -- getNextCommand returns the command for the branch with index label
      exec nextCommand cmdStack applicationState channelAPI (channel := channel) -- executes branch i
  | (Cmd.CHOICE k proof1 cont) => do
      let msg ← channelAPI.primRecv channel
      --let test := MsgType.denoteMsgType msg
      let num := match msg with
      | Int => (fromMsgTypeIntToInt msg).natAbs

    -- TODO: vielleicht kann man das hier noch schöner machen
    -- k ist jetzt garantiert > 0 durch {h : 0 < k} im Constructor
      let label : Fin k := if proof2 : num < k then
        ⟨num, proof2⟩
      else
        ⟨0, by apply proof1⟩  -- Wir können den Beweis h : 0 < k direkt verwenden

      exec (cont label) cmdStack applicationState channelAPI (channel := channel)
  | (Cmd.LOOP nextCommand) => do
      exec nextCommand (push cmdStack cmd) applicationState channelAPI (channel := channel)
  | (Cmd.UNROLL loopBody nextCommand) => do
      exec loopBody (push cmdStack nextCommand) applicationState channelAPI (channel := channel)
  | (Cmd.CONTINUE i) => do
    -- Dieser Fall existiert nur wenn n > 0
    match n with
    --| 0 => -- Dieser Fall sollte nie auftreten, da CONTINUE für n=0 nicht konstruierbar ist
    --  panic! "shouldn't be possible"
    | Nat.succ k => do
      let poppedStack := pop cmdStack i
      let newStackSize := toN (opposite i)
      pure (.inl ⟨newStackSize, poppedStack, applicationState⟩)


def restart (cmdCont: CmdCont A) (channelAPI : Channel) {channel: channelAPI.ch}: IO ((CmdCont A) ⊕ A) := do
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
    let result : IO ((CmdCont A) ⊕ A) := exec cmd0 poppedStack st channelAPI (channel := channel)

    -- Gib das Ergebnis zurück
    -- Kann entweder eine neue Continuation (.inl) oder ein finales Ergebnis (.inr) sein
    result
