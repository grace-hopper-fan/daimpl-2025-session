import LeanSessionTypes.BasicTypes
import LeanSessionTypes.ChannelAPI
import LeanSessionTypes.Interpreter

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
def runBothParallel (cmd1 : Cmd A1 S1) (cmd2 : Cmd A2 S2) (state1: A1) (state2: A2): IO Unit := do
  if(! dualSession S1 S2) then
    throw (IO.userError "Channels are not dual")

  IO.println "Creating channel"
  let channel <- primAccept

  let task1 ← IO.asTask (exec cmd1 state1 channel)
  let task2 ← IO.asTask (exec cmd2 state2 channel)

  _ ← IO.wait task1
  _ ← IO.wait task2

  IO.println s!"Finished"

end Utils
