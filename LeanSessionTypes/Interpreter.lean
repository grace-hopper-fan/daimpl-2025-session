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

def getSessionTypeFromCmd {A : Type} {n : Nat} {S : SessionType n} (cmd : Cmd A n S) : SessionType n := S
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
      --dbg_trace "Cmd.SELECT: Selection"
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

      dbg_trace ("Cmd.CHOICE: Branch " ++ toString label ++ " selected")
      exec (cont label) cmdStack applicationState channelAPI (channel := channel)

  | (Cmd.LOOP nextCommand) => do
      dbg_trace s!"Cmd.LOOP: Stack before push: " ++ printCmdStack cmdStack ++ s!"\n pushing SessionType: \"{toString (getSessionTypeFromCmd cmd)}\""
      exec nextCommand (push cmdStack (Cmd.LOOP nextCommand)) applicationState channelAPI (channel := channel)

  | (Cmd.UNROLL loopBody nextCommand) => do
      dbg_trace s!"Cmd.UNROLL: Stack before push: " ++ printCmdStack cmdStack ++ "pushing SessionType: \"{toString (getSessionTypeFromCmd nextCommand)}\""
      exec loopBody (push cmdStack nextCommand) applicationState channelAPI (channel := channel)
  | (Cmd.CONTINUE i) => do
    match cmdStack i with
      | (tupel) =>
          let sess_i := tupel.1
          let cmd_i := tupel.2
          exec cmd_i (pop1 (pop cmdStack i)) applicationState channelAPI (channel := channel)

      /-
      dbg_trace s!"Cmd.CONTINUE: Stack before pop: " ++ printCmdStack cmdStack ++ "popping"
      let poppedStack := pop cmdStack i
      dbg_trace s!"Cmd.CONTINUE: Stack after pop: " ++ printCmdStack poppedStack
      let newStackSize := toN (opposite i)
      pure (.inl ⟨newStackSize, poppedStack, applicationState⟩)
      -/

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

-- partial da es nicht terminiert, vielleicht kann man es mit termination_by enforcen?
/-partial def restart' {A : Type} (k : CmdCont A) (channelAPI : Channel) {channel: channelAPI.ch} : IO A := do
  let r ← restart k channel
  match r with
  | .inl k' => restart' k' channelAPI
  | .inr x  => pure x


def exec' {S : SessionType n} (cmd : Cmd A n S)
  (cmdStack: CmdStack n A)
  (init : A)
  (channelAPI : Channel) {channel: channelAPI.ch}
  : IO A := do
  restart' ⟨ _ , (push cmdStack cmd, init : CmdStack (n + 1) A × A)⟩ channelAPI
 -/
