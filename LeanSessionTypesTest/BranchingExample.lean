import LeanSessionTypesTest.NegationExample
import LeanSessionTypesTest.AdditionExample
import LeanSessionTypesTest.Utils

open SessionType
open MsgType
open Cmd

-- Beispiel-States für Client und Server
private def appStateClient : ApplicationState Int :=
  mkApplicationState Int [
    ("valueX", 42),
    ("valueY", 7),
    ("valueZ", 3)
  ]

def arithmeticClientOpt1 {A: ApplicationState Int} : Cmd A (Select (fun (i : Fin 2) =>
  match i with
  | ⟨0, _⟩   => Send INT (Send INT (Recv INT Eps))
  | ⟨1, _⟩   => Send INT (Recv INT Eps)
)) :=
  SELECT 0
    AdditionExample.additionClient



/--
Selects the second option in the protocol (index 0):
Sends one value (`"valueX"`) to the server and receives the negates value as an answer.
The result is stored in the app state in `"negated"`.

### Example:

```lean
#eval runBothParallel (arithmeticServer (A := appStateServer)) (arithmeticClientOpt2 (A := appStateClient))
-- The client sends 42, the server answers -42, the final result is accessible using the "negated" in the app state
```
-/
def arithmeticClientOpt2 {A: ApplicationState Int} : Cmd A (Select (fun (i : Fin 2) =>
  match i with
  | ⟨0, _⟩   => Send INT (Send INT (Send INT Eps))
  | ⟨1, _⟩   => Send INT (Recv INT Eps)
)) :=
  SELECT 1
    (SEND (fun applicationState => (applicationState, toMsgTypeInt (applicationState.values["valueX"]!)))
      (RECV (fun msg applicationState =>
        let applicationState := { applicationState with values := applicationState.values.insert "negated" (denoteMsgType msg) }
        applicationState)
      CLOSE))

def arithmeticServer {A: ApplicationState Int} : Cmd A (Choice (fun (i : Fin 2) =>
  match i with
  | ⟨0, _⟩   => Recv INT (Recv INT (Send INT Eps))
  | ⟨1, _⟩   => Recv INT (Send INT Eps)
)) :=
  CHOICE (fun (i : Fin 2) =>
    match i with
    | ⟨0, _⟩   => AdditionExample.additionServer
    | ⟨1, _⟩   => NegationExample.negationServer
  )



#eval Utils.runBothParallel (arithmeticServer (A := Utils.appStateDefault)) (arithmeticClientOpt1 (A := appStateClient))
--#eval runBothParallel (arithmeticServer (A := appStateServer)) (arithmeticClientOpt2 (A := appStateClient))
