import LeanSessionTypesTest.NegationExample
import LeanSessionTypesTest.AdditionExample
import LeanSessionTypesTest.DivisionExample
import LeanSessionTypesTest.Utils
--import LeanSessionTypes.BasicTypes

open SessionType
open MsgType
open Cmd

namespace StaticBranchingExample

def arithmeticClientOpt0 : Cmd (MyStruct) (Select (fun (i : Fin 3) =>
  match i with
  | ⟨0, _⟩   => Send MsgType.int (Send MsgType.int (Recv MsgType.int Eps))
  | ⟨1, _⟩   => Send MsgType.int (Send MsgType.int (Recv MsgType.float Eps))
  | ⟨2, _⟩   => Send MsgType.int (Recv MsgType.int Eps)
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
def arithmeticClientOpt1 : Cmd (MyStruct) (Select (fun (i : Fin 3) =>
  match i with
  | ⟨0, _⟩   => Send MsgType.int (Send MsgType.int (Recv MsgType.int Eps))
  | ⟨1, _⟩   => Send MsgType.int (Send MsgType.int (Recv MsgType.float Eps))
  | ⟨2, _⟩   => Send MsgType.int (Recv MsgType.int Eps)
)) :=
  SELECT 1 DivisionExample.divisionClient

def staticArithmeticServer : Cmd (MyStruct) (Choice (fun (i : Fin 3) =>
  match i with
  | ⟨0, _⟩   => Recv MsgType.int (Recv MsgType.int (Send MsgType.int Eps))
  | ⟨1, _⟩   => Recv MsgType.int (Recv MsgType.int (Send MsgType.float Eps))
  | ⟨2, _⟩   => Recv MsgType.int (Send MsgType.int Eps)
)) :=
  CHOICE 3 (by decide) (fun (i : Fin 3) =>
    match i with
    | ⟨0, _⟩   => AdditionExample.additionServer
    | ⟨1, _⟩   => DivisionExample.divisionServer
    | ⟨2, _⟩   => NegationExample.negationServerForLists
  )


def appStateStaticBranchingClient : MyStruct := { intSection := [8, 2], floatSection := []}
def appStateStaticBranchingServer : MyStruct := { intSection := [], floatSection := [] }

end StaticBranchingExample
