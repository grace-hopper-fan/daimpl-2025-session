import Std.Sync.Channel

import LeaST.BasicTypes
import LeaST.ChannelAPI
import LeaST.Recursion.RecursionDefinitions
import LeaST.Recursion.CmdStackPush
import LeaST.Recursion.CmdStackPop1
import LeaST.Recursion.CmdStackPop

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
Interpreter function that executes a given command with an application state, a command stack and a channel API.

Internally, it uses pattern matching to determine the type of command, perform the corresponding action, and recursively call itself with the updated state and command stack.
-/
private partial def exec {A : Type} {n : Nat} {S : SessionType n}
  (cmd : Cmd A n S)
  (cmdStack: CmdStack n A)
  (applicationState : A)
  (channelAPI : Channel) {channel: channelAPI.ch}
  : IO ((CmdCont A) ⊕ A) := do
    match cmd with
    | Cmd.CLOSE => do
        channelAPI.primClose channel
        pure (.inr applicationState)
    | (Cmd.SEND getMsgFromState nextCommand) => do
        let (applicationState, message) := getMsgFromState applicationState
        channelAPI.primSend message channel
        exec nextCommand cmdStack applicationState channelAPI (channel := channel)
    | (Cmd.RECV putMsgToState nextCommand) => do
        let message ← channelAPI.primRecv channel
        let applicationState := putMsgToState message applicationState
        exec nextCommand cmdStack applicationState channelAPI (channel := channel)
    | (Cmd.SELECT i nextCommand) => do
        channelAPI.primSend (toMsgTypeInt i) channel
        exec nextCommand cmdStack applicationState channelAPI (channel := channel)
    | (Cmd.DSELECT getLabel getNextCommand) => do
        let (applicationState, label) := getLabel applicationState
        channelAPI.primSend (toMsgTypeInt label) channel -- sends the branch label
        let nextCommand := getNextCommand label
        exec nextCommand cmdStack applicationState channelAPI (channel := channel)
    | (Cmd.CHOICE k proofKgt0 continuation) => do
        let msg ← channelAPI.primRecv channel
        let num := match msg with
        | Int => (fromMsgTypeIntToInt msg).natAbs
        let label : Fin k :=
          if h : num < k then
            ⟨num, h⟩
          else
            ⟨0, by apply proofKgt0⟩ -- Fallback case, impossible to reach, see README
        exec (continuation label) cmdStack applicationState channelAPI (channel := channel)
    | (Cmd.LOOP nextCommand) => do
        -- dbg_trace s!"Cmd.LOOP: Stack before push: " ++ printCmdStack cmdStack ++ s!""
        exec nextCommand (push cmdStack (Cmd.LOOP nextCommand)) applicationState channelAPI (channel := channel)
    | (Cmd.UNROLL loopBody nextCommand) => do
        --dbg_trace s!"Cmd.UNROLL: Stack before push: " ++ printCmdStack cmdStack ++ s!""
        exec loopBody (push cmdStack nextCommand) applicationState channelAPI (channel := channel)
    | (Cmd.CONTINUE i) => do
      match cmdStack i with
        | (tupel) =>
            let sess_i := tupel.1
            let cmd_i := tupel.2
            -- dbg_trace s!"Cmd.CONTINUE: Stack before pop: " ++ printCmdStack cmdStack ++ s!""
            exec cmd_i (pop1 (pop cmdStack i)) applicationState channelAPI (channel := channel)

/--
  Restarts the execution of a command continuation by popping the top command from the command stack and executing it.

  It returns either a new command continuation (if there are more commands to execute) or the final application state (if the session is closed).
-/
private def restart (cmdCont: CmdCont A) (channelAPI : Channel) {channel: channelAPI.ch}: IO ((CmdCont A) ⊕ A) := do
  let ⟨n, cmdStack, state⟩ := cmdCont
  match cmdStack 0 with
  | ⟨sessiontype0, cmd0⟩ => do
    let poppedStack : CmdStack n A := pop1 cmdStack
    let result : IO ((CmdCont A) ⊕ A) := exec cmd0 poppedStack state channelAPI (channel := channel)
    result

/--
  Recursively restarts the execution of a command continuation until the session is closed.

  It uses the `restart` function to execute the command continuation and checks the result.
  If the result is another command continuation, it calls itself recursively.
  If the result is the final application state, it returns that state.
-/
private partial def restart' {A : Type} (k : CmdCont A) (channelAPI : Channel) {channel: channelAPI.ch} : IO A := do
  let r ← restart k channelAPI (channel := channel)
  match r with
  /-
    Here the returned value of restart is matched to the corresponding case.
    If the first case is matched, then it is a CmdCont A and we can call restart' again with it.
    If the second case is matched, then it is an A and we can return it.
  -/
  | .inl k' =>
      let ⟨n, _⟩ := k
      let ⟨n', _⟩ := k'
      restart' k' channelAPI (channel := channel)

  | .inr x  => pure x

/--
  Executes a given command with an empty cmdStack, an initial application state and a channel API.

  The command must allready by checked for duality with the corresponding command, otherwise it might lead to a deadlock.
-/
def exec' {S : SessionType n}
  (cmd : Cmd A n S)
  (cmdStack: CmdStack n A)
  (init : A)
  (channelAPI : Channel) {channel: channelAPI.ch}
  : IO A := do
  restart' ⟨ _ , ⟨push cmdStack cmd, init⟩⟩ channelAPI (channel := channel)
