import Std.Sync.Channel

import LeanSessionTypes.BasicTypes
import LeanSessionTypes.ChannelAPI
import LeanSessionTypes.Recursion.RecursionDefinitions
import LeanSessionTypes.Recursion.CmdStackPush
import LeanSessionTypes.Recursion.CmdStackPop1
import LeanSessionTypes.Recursion.CmdStackPop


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
-/
def getSessionTypeFromCmd {A : Type} {n : Nat} {S : SessionType n} (cmd : Cmd A n S) : SessionType n := S
-- inductive Cmd (A: Type): Nat → SessionType n → Type where -- A is an ApplicationState
-- partial: tells Lean that the termination of the function depends on the input program not the structure itself, maybe we need CmdCont anyways
-- n von cmd und SessionType entkoppeln?
def exec {A : Type} {n : Nat} {S : SessionType n}
  (fuel : Nat) -- to avoid "non-structural recursion" error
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

    | (Cmd.SEND getMsgFromState nextCommand (T:=T)) => do
        let (applicationState, message) := getMsgFromState applicationState -- maps A -> A x MsgType
        channelAPI.primSend message channel
        exec fuel' nextCommand cmdStack applicationState channelAPI (channel := channel)

    | (Cmd.RECV putMsgToState nextCommand (T:=T)) => do
        let message ← channelAPI.primRecv channel
        let applicationState := putMsgToState message applicationState -- maps MsgType x A -> A
        exec fuel' nextCommand cmdStack applicationState channelAPI (channel := channel)
    | (Cmd.SELECT i nextCommand) => do -- i is a branch index, nextCommand is the command for branch i
        channelAPI.primSend (toMsgTypeInt i) channel -- sends the branch label -- TODO: stimmt das so?
        --dbg_trace "Cmd.SELECT: Selection"
        exec fuel' nextCommand cmdStack applicationState channelAPI (channel := channel) -- executes branch i
    | (Cmd.DSELECT getl getNextCommand) => do
        let (applicationState, label) := getl applicationState -- getl takes ApplicationState nimmt and returns the application state and the branch label
        channelAPI.primSend (toMsgTypeInt label) channel -- sends the branch label
        let nextCommand := getNextCommand label -- getNextCommand returns the command for the branch with index label
        exec fuel' nextCommand cmdStack applicationState channelAPI (channel := channel) -- executes branch i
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
        exec fuel' (cont label) cmdStack applicationState channelAPI (channel := channel)

    | (Cmd.LOOP nextCommand) => do
        dbg_trace s!"Cmd.LOOP: Stack before push: " ++ printCmdStack cmdStack ++ s!"\n pushing SessionType: \"{toString (getSessionTypeFromCmd cmd)}\""
        exec fuel' nextCommand (push cmdStack (Cmd.LOOP nextCommand)) applicationState channelAPI (channel := channel)

    | (Cmd.UNROLL loopBody nextCommand) => do
        dbg_trace s!"Cmd.UNROLL: Stack before push: " ++ printCmdStack cmdStack ++ "pushing SessionType: \"{toString (getSessionTypeFromCmd nextCommand)}\""
        exec fuel' loopBody (push cmdStack nextCommand) applicationState channelAPI (channel := channel)
    | (Cmd.CONTINUE i) => do
      match cmdStack i with
        | (tupel) =>
            let sess_i := tupel.1
            let cmd_i := tupel.2
            dbg_trace s!"Cmd.CONTINUE: Stack before pop: " ++ printCmdStack cmdStack ++ "popping"
            exec fuel' cmd_i (pop1 (pop cmdStack i)) applicationState channelAPI (channel := channel)

      /-
      dbg_trace s!"Cmd.CONTINUE: Stack before pop: " ++ printCmdStack cmdStack ++ "popping"
      let poppedStack := pop cmdStack i
      dbg_trace s!"Cmd.CONTINUE: Stack after pop: " ++ printCmdStack poppedStack
      let newStackSize := toN (opposite i)
      pure (.inl ⟨newStackSize, poppedStack, applicationState⟩)
      -/
termination_by fuel

def restart (cmdCont: CmdCont A) (channelAPI : Channel) {channel: channelAPI.ch}: IO ((CmdCont A) ⊕ A) := do
  let ⟨n, cmdStack, state⟩ := cmdCont
  match cmdStack 0 with
  | ⟨sessiontype0, cmd0⟩ => do
    let poppedStack : CmdStack n A := pop1 cmdStack
    -- TODO: fix the fuel 1000 here
    let result : IO ((CmdCont A) ⊕ A) := exec 1000 cmd0 poppedStack state channelAPI (channel := channel)
    result


/-partial def restart' {A : Type} (k : CmdCont A) (channelAPI : Channel) {channel: channelAPI.ch} : IO A := do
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
termination_by structural k
-/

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
