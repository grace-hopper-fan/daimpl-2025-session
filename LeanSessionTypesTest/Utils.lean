import LeanSessionTypes.BasicTypes
import LeanSessionTypes.ChannelAPI
import LeanSessionTypes.Interpreter

open SessionType
open MsgType
open Cmd

namespace Utils

/--
An empty default `ApplicationState Int`.

`appStateDefault` creates an application state without any set variables.
It can be used for programs that do not require initial variables.

### Example

```lean
def myState := Utils.appStateDefault
```
-/
def appStateDefault : ApplicationState Int := mkApplicationState Int [

]

/--
Runs two session type programs that communicate on the same channel.

`runBothParallel` takes two programs (e.g.. client and server) and executes them concurrently by starting two tasks.
The initial application states are set to `state1` and `state2`, respectively.
- `cmd1`: first session type program
- `cmd2`: second session type program
- `state1`: initial application state for the first program
- `state2`: initial application state for the second program

### Example

```lean
#eval Utils.runBothParallel NegationExample.negationServer NegationExample.negationClient Utils.appStateDefault appStateNegationClient
```
-/

def runBothParallel {n1 n2 : Nat} {A1 A2 : Type} {S1 : SessionType n1} {S2 : SessionType n2}
  (cmd1 : Cmd A1 n1 S1) (cmd2 : Cmd A2 n2 S2) (stack1: CmdStack n1 A1) (stack2: CmdStack n2 A2) (state1: A1) (state2: A2): IO Unit := do
  IO.println "Creating channel"
  let channel ← primAccept

  IO.println "Starting commands"
  let task1 ← IO.asTask (exec cmd1 stack1 state1 channel)
  let task2 ← IO.asTask (exec cmd2 stack2 state2 channel)


  IO.println "Waiting for commands to finish"
  _ ← IO.wait task1
  _ ← IO.wait task2

  IO.println s!"Finished"



end Utils
