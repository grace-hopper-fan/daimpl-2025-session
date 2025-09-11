import Std.Sync.Channel

import LeanSessionTypes.BasicTypes
import LeanSessionTypes.ChannelAPI
import LeanSessionTypes.Recursion.RecursionDefinitions
import LeanSessionTypes.Recursion.CmdStackPush
import LeanSessionTypes.Recursion.CmdStackPop1
import LeanSessionTypes.Recursion.CmdStackPop

set_option linter.unusedVariables false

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

Parameter `fuel` is used to ensure termination of the interpreter and, therefore, must be greater than the number of recursive calls that will be made.
-/
def exec {A : Type} {n : Nat} {S : SessionType n}
  (fuel : Nat)
  (cmd : Cmd A n S)
  (cmdStack: CmdStack n A)
  (applicationState : A)
  (channelAPI : Channel) {channel: channelAPI.ch}
  : IO ((CmdCont A) ⊕ A) := do
  match fuel with
  | 0 => throw (IO.userError "exec: Out of fuel, possible non-terminating computation")
  | fuel' + 1 => do
    match cmd with
    | Cmd.CLOSE => do
        channelAPI.primClose channel
        pure (.inr applicationState)
    | (Cmd.SEND getMsgFromState nextCommand) => do
        let (applicationState, message) := getMsgFromState applicationState
        channelAPI.primSend message channel
        exec fuel' nextCommand cmdStack applicationState channelAPI (channel := channel)
    | (Cmd.RECV putMsgToState nextCommand) => do
        let message ← channelAPI.primRecv channel
        let applicationState := putMsgToState message applicationState
        exec fuel' nextCommand cmdStack applicationState channelAPI (channel := channel)
    | (Cmd.SELECT i nextCommand) => do
        channelAPI.primSend (toMsgTypeInt i) channel
        exec fuel' nextCommand cmdStack applicationState channelAPI (channel := channel)
    | (Cmd.DSELECT getLabel getNextCommand) => do
        let (applicationState, label) := getLabel applicationState
        channelAPI.primSend (toMsgTypeInt label) channel -- sends the branch label
        let nextCommand := getNextCommand label
        exec fuel' nextCommand cmdStack applicationState channelAPI (channel := channel)
    | (Cmd.CHOICE k proofKgt0 continuation) => do
        let msg ← channelAPI.primRecv channel
        let num := match msg with
        | Int => (fromMsgTypeIntToInt msg).natAbs
        let label : Fin k :=
          if h : num < k then
            ⟨num, h⟩
          else
            ⟨0, by apply proofKgt0⟩ -- Fallback case, impossible to reach see README
        exec fuel' (continuation label) cmdStack applicationState channelAPI (channel := channel)
    | (Cmd.LOOP nextCommand) => do
        dbg_trace s!"Cmd.LOOP: Stack before push: " ++ printCmdStack cmdStack ++ s!"\n"
        exec fuel' nextCommand (push cmdStack (Cmd.LOOP nextCommand)) applicationState channelAPI (channel := channel)

    | (Cmd.UNROLL loopBody nextCommand) => do
        dbg_trace s!"Cmd.UNROLL: Stack before push: " ++ printCmdStack cmdStack ++ s!"\n"
        exec fuel' loopBody (push cmdStack nextCommand) applicationState channelAPI (channel := channel)
    | (Cmd.CONTINUE i) => do
      match cmdStack i with
        | (tupel) =>
            let sess_i := tupel.1
            let cmd_i := tupel.2
            dbg_trace s!"Cmd.CONTINUE: Stack before pop: " ++ printCmdStack cmdStack ++ s!"\n"
            exec fuel' cmd_i (pop1 (pop cmdStack i)) applicationState channelAPI (channel := channel)
termination_by fuel

def restart (cmdCont: CmdCont A) (channelAPI : Channel) {channel: channelAPI.ch}: IO ((CmdCont A) ⊕ A) := do
  let ⟨n, cmdStack, state⟩ := cmdCont
  match cmdStack 0 with
  | ⟨sessiontype0, cmd0⟩ => do
    let poppedStack : CmdStack n A := pop1 cmdStack
    -- TODO: fix the fuel 1000 here
    let result : IO ((CmdCont A) ⊕ A) := exec 1000 cmd0 poppedStack state channelAPI (channel := channel)
    result

partial def restart' {A : Type} (k : CmdCont A) (channelAPI : Channel) {channel: channelAPI.ch} : IO A := do
  let r ← restart k channelAPI (channel := channel)
  match r with
  /-
    Wir matchen hier auf die Rückgabe von restart
    Wenn das Ergebnis der linke/erste Fall ist, dann ist es ein CmdCont A und wir können damit restart' erneut aufrufen
    Wenn das Ergebnis der rechte/zweite Fall ist, dann ist es ein A und wir können es zurückgeben
  -/
  | .inl k' =>
      let ⟨n, _⟩ := k
      let ⟨n', _⟩ := k'
      restart' k' channelAPI (channel := channel)

  | .inr x  => pure x


def restart'_iter {A : Type} (k : CmdCont A) (channelAPI : Channel) {channel: channelAPI.ch} : IO A := do
  let mut current := k
  let mut finished := false
  let mut result : Option A := none
  while !finished do
    let r ← restart current channelAPI (channel := channel)
    match r with
    | .inl k' =>
        current := k'
    | .inr x =>
        result := some x
        finished := true
  match result with
  | some x => pure x
  | none   => throw (IO.userError "restart'_iter: No result produced")


def exec' {S : SessionType n}
  (cmd : Cmd A n S)
  (cmdStack: CmdStack n A)
  (init : A)
  (channelAPI : Channel) {channel: channelAPI.ch}
  : IO A := do
  restart'_iter ⟨ _ , ⟨push cmdStack cmd, init⟩⟩ channelAPI (channel := channel)
