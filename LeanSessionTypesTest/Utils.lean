import LeanSessionTypes.BasicTypes
import LeanSessionTypes.ChannelAPI
import LeanSessionTypes.Interpreter

open SessionType
open MsgType
open Cmd

namespace Utils

/--
Ein leerer Standardzustand für Programme mit `ApplicationState Int`.

`appStateDefault` erzeugt einen leeren Zustand, in dem noch keine Variablen gesetzt sind.
Er kann als Ausgangspunkt für Session-Programme verwendet werden, die keine speziellen Startwerte benötigen.

### Beispiel

```lean
def myState := Utils.appStateDefault
```
-/
def appStateDefault : ApplicationState Int := mkApplicationState Int [

]

/--
Startet zwei Session-Type-Kommandos parallel auf demselben Channel.

`runBothParallel` nimmt zwei Session-Programme (z.B. Client und Server) und führt sie gleichzeitig aus, indem für beide ein Task gestartet wird.
Die jeweiligen Startzustände werden durch die Typvariablen `A1` und `A2` festgelegt.

- `cmd1`: Das erste Session-Programm (z.B. der Server)
- `cmd2`: Das zweite Session-Programm (z.B. der Client)

### Beispiel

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
