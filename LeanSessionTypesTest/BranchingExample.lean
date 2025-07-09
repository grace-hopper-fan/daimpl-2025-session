import LeanSessionTypes.BasicTypes
import LeanSessionTypes.ChannelAPI
import LeanSessionTypes.Interpreter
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
Wählt im Protokoll die zweite Option (Index 1):
Sendet einen Wert (`"valueX"`) an den Server und empfängt anschließend die Negation dieses Werts als Antwort, die im lokalen Zustand unter `"negated"` gespeichert wird.

### Beispiel:

```lean
#eval runBothParallel (arithmeticServer (A := appStateServer)) (arithmeticClientOpt2 (A := appStateClient))
-- Der Client sendet 42, der Server antwortet mit -42, das Ergebnis steht unter "negated" im Client-State.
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
