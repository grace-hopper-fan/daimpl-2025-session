import LeanSessionTypesTest.NegationExample
import LeanSessionTypesTest.AdditionExample
import LeanSessionTypesTest.DivisionExample
import LeanSessionTypesTest.Utils

open SessionType
open MsgType
open Cmd

namespace DynamicBranchingExample

def toMsgTypeInt (x : Int) : MsgType.int.denoteMsgType := x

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
def arithmeticClient : Cmd (MyStruct) 0 (Select (fun (i : Fin 3) =>
  match i with
  | ⟨0, _⟩   => Send MsgType.int (Send MsgType.int (Recv MsgType.int eps0))
  | ⟨1, _⟩   => Send MsgType.int (Send MsgType.int (Recv MsgType.float eps0))
  | ⟨2, _⟩   => Send MsgType.int (Recv MsgType.int eps0)
)) :=
  DSELECT (fun applicationState =>
      let auswahl := applicationState.intSection.tail!.tail!.head!
      let index : Fin 3 := ⟨auswahl.natAbs % 3, by omega⟩
      (applicationState, index))
    (fun i =>
      match i with
      | ⟨0, _⟩ => AdditionExample.additionClient
      | ⟨1, _⟩ => DivisionExample.divisionClient
      | ⟨2, _⟩ => NegationExample.negationClientForLists
    )

def dynamicArithmeticServer : Cmd (MyStruct) 0 (Choice (fun (i : Fin 3) =>
  match i with
  | ⟨0, _⟩   => Recv MsgType.int (Recv MsgType.int (Send MsgType.int eps0))
  | ⟨1, _⟩   => Recv MsgType.int (Recv MsgType.int (Send MsgType.float eps0))
  | ⟨2, _⟩   => Recv MsgType.int (Send MsgType.int eps0)

)) :=
  CHOICE 3 (by decide) (fun (i : Fin 3) =>
    match i with
    | ⟨0, _⟩   => AdditionExample.additionServer
    | ⟨1, _⟩   => DivisionExample.divisionServer
    | ⟨2, _⟩   => NegationExample.negationServerForLists


  )

def appStateDynamicBranchingClient : MyStruct := { intSection := [8, 2, 1], floatSection := []}
def appStateDynamicBranchingServer : MyStruct := { intSection := [], floatSection := [] }

end DynamicBranchingExample
