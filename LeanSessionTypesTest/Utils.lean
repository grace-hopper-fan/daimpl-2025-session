import LeanSessionTypes.BasicTypes
import LeanSessionTypes.ChannelAPI
import LeanSessionTypes.Interpreter
import LeanSessionTypes.Duality

open SessionType
open MsgType
open Cmd

namespace Utils

/--
Runs two session type programs that communicate on the same channel.
The programs must be dual (e.g., Send <-> Recv) to each other.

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
private def runBothParallel (channelAPI : Channel) (cmd1 : Cmd A1 S1) (cmd2 : Cmd A2 S2) (state1: A1) (state2: A2): IO Unit := do


  IO.println "Creating channel"
  let channel ← channelAPI.primAccept

  let task1 ← IO.asTask (exec cmd1 state1 channelAPI (channel := channel))
  let task2 ← IO.asTask (exec cmd2 state2 channelAPI (channel := channel))

  _ ← IO.wait task1
  _ ← IO.wait task2

  IO.println s!"Finished"

-- verwendet in Programmen mit ints floats im ApplicationState

def runBothParallelIfDual (channelAPI : Channel) (cmd1 : Cmd A1 S1) (cmd2 : Cmd A2 S2) (state1: A1) (state2: A2): IO Unit := do
  let isDual ← checkDual S1 S2
  if isDual then
    runBothParallel channelAPI cmd1 cmd2 state1 state2
  else
    IO.eprintln "Session types are not dual! Aborting."

def runBothParallelWithPrints (channelAPI : Channel) (cmd1 : Cmd A1 S1) (cmd2 : Cmd A2 S2) (state1: A1) (state2: A2): IO Unit := do
  IO.println "Creating channel"
  runBothParallel channelAPI cmd1 cmd2 state1 state2

  IO.println "Finished"

end Utils

structure MyStruct where
  intSection : List Int
  floatSection : List Float
