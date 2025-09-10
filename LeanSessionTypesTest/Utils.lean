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
def runBothParallel {S1: SessionType n1} {S2: SessionType n2}
  (channelAPI : Channel)
  (cmd1 : Cmd A1 n1 S1)
  (cmd2 : Cmd A2 n2 S2) /-(isdual: dual cmd1 cmd2)-/
  (stack1: CmdStack n1 A1)
  (stack2: CmdStack n2 A2)
  (state1: A1)
  (state2: A2)
  : IO Unit := do

  IO.println "Creating channel"
  let channel ← channelAPI.primAccept

  let fuel := 100 -- defines maximum recursion depth

  let task1 ← IO.asTask (exec fuel cmd1 stack1 state1 channelAPI (channel := channel))
  let task2 ← IO.asTask (exec fuel cmd2 stack2 state2 channelAPI (channel := channel))


  IO.println "Waiting for commands to finish"
  _ ← IO.wait task1
  _ ← IO.wait task2

  IO.println s!"Finished"

-- verwendet in Programmen mit ints floats im ApplicationState

end Utils

structure MyStruct where
  intSection : List Int
  floatSection : List Float
