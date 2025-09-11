import LeanSessionTypes.BasicTypes
import LeanSessionTypes.ChannelAPI
import LeanSessionTypes.Interpreter
import LeanSessionTypes.Duality
set_option linter.unusedVariables false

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
private def runBothParallel {S1: SessionType n} {S2: SessionType n}
  (channelAPI : Channel)
  (cmd1 : Cmd A1 n S1)
  (cmd2 : Cmd A2 n S2)
  (state1: A1)
  (state2: A2)
  : IO Unit := do

  IO.println "Creating channel"
  let channel ← channelAPI.primAccept

  let fuel := 100 -- defines maximum recursion depth

  let task1 ← IO.asTask (exec fuel cmd1 defaultCmdStack state1 channelAPI (channel := channel))
  let task2 ← IO.asTask (exec fuel cmd2 defaultCmdStack state2 channelAPI (channel := channel))


  IO.println "Waiting for commands to finish"
  _ ← IO.wait task1
  _ ← IO.wait task2

  IO.println s!"Finished"


/--
Runs two session type programs that communicate on the same channel.

The function checks if both session types are dual before running the programs.
If they are not dual, the function panics and aborts execution.

`runBothParallelIfDual` takes two programs (e.g.. client and server) and executes them concurrently by starting two tasks.
-/
def runBothParallelIfDual {S1: SessionType n} {S2: SessionType n}
  (channelAPI : Channel)
  (cmd1 : Cmd A1 n S1)
  (cmd2 : Cmd A2 n S2)
  (state1: A1)
  (state2: A2)
  : IO Unit := do

  let isDual ← checkDual S1 S2
  if isDual then
    try
      runBothParallel channelAPI cmd1 cmd2 state1 state2
    catch e =>
      IO.println s!"Error during execution:"
  else
    IO.println s!"Aborting because the Session Types are not dual."

end Utils


/--
Custom structure for holding an arbitrary amount of ints and floats.

This is used in several examples throughout the library.
-/
structure MyStruct where
  intSection : List Int
  floatSection : List Float
