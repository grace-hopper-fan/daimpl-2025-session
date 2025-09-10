import LeanSessionTypes.BasicTypes
import LeanSessionTypes.ChannelAPI
import LeanSessionTypes.Interpreter
import LeanSessionTypes.Duality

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


/--
Runs two session type programs that communicate on the same channel.

The function checks if both session types are dual before running the programs.
If they are not dual, the function panics and aborts execution.

`runBothParallelIfDual` takes two programs (e.g.. client and server) and executes them concurrently by starting two tasks.
-/
def runBothParallelIfDual (channelAPI : Channel) (cmd1 : Cmd A1 S1) (cmd2 : Cmd A2 S2) (state1: A1) (state2: A2): IO Unit := do
  let isDual ← checkDual S1 S2
  if isDual then
    runBothParallel channelAPI cmd1 cmd2 state1 state2
  else
    panic! "Session types are not dual! Aborting."
end Utils


/--
Custom structure for holding an arbitrary amount of ints and floats.

This is used in several examples throughout the library.
-/
structure MyStruct where
  intSection : List Int
  floatSection : List Float
