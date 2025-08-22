import LeanSessionTypesTest.NegationExample
import LeanSessionTypesTest.AdditionExample
import LeanSessionTypesTest.Utils

open SessionType
open MsgType
open Cmd

namespace StaticBranchingExample

def arithmeticClientOpt0 : Cmd (List Int) (Select (fun (i : Fin 2) =>
  match i with
  | ⟨0, _⟩   => Send MsgType.int (Send MsgType.int (Recv MsgType.int Eps))
  | ⟨1, _⟩   => Send MsgType.int (Recv MsgType.int Eps)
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
def arithmeticClientOpt1 : Cmd (List Int) (Select (fun (i : Fin 2) =>
  match i with
  | ⟨0, _⟩   => Send MsgType.int (Send MsgType.int (Send MsgType.int Eps))
  | ⟨1, _⟩   => Send MsgType.int (Recv MsgType.int Eps)
)) :=
  SELECT 1 NegationExample.negationClientForLists

def staticArithmeticServer : Cmd (List Int) (Choice (fun (i : Fin 2) =>
  match i with
  | ⟨0, _⟩   => Recv MsgType.int (Recv MsgType.int (Send MsgType.int Eps))
  | ⟨1, _⟩   => Recv MsgType.int (Send MsgType.int Eps)
)) :=
  CHOICE 2 (by decide) (fun (i : Fin 2) =>
    match i with
    | ⟨0, _⟩   => AdditionExample.additionServer
    | ⟨1, _⟩   => NegationExample.negationServerForLists
  )

def appStateStaticBranchingClient : List Int := [42, 7, 3]
def appStateStaticBranchingServer : List Int := []

end StaticBranchingExample
