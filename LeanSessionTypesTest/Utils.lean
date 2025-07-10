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
The initial application states are set by A1 and A2
- `cmd1`: first session type program
- `cmd2`: second session type program

### Example

```lean
#eval Utils.runBothParallel (arithmeticServer (A := appStateServer)) (arithmeticClient (A := appStateClient))
```
-/
def runBothParallel {A1 : ApplicationState Int} {A2 : ApplicationState Int} {S1 : SessionType} {S2 : SessionType} (cmd1 : Cmd A1 S1) (cmd2 : Cmd A2 S2) : IO Unit := do
  IO.println "X"
  IO.println "Creating channel"
  let channel ← primAccept

  let task1 ← IO.asTask (exec cmd1 A1 channel)
  let task2 ← IO.asTask (exec cmd2 A2 channel)

  _ ← IO.wait task1
  _ ← IO.wait task2

  IO.println s!"Finished"

end Utils
