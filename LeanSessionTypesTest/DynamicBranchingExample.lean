import LeanSessionTypesTest.NegationExample
import LeanSessionTypesTest.AdditionExample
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
def arithmeticClient : Cmd (List Int) (Select (fun (i : Fin 2) =>
  match i with
  | ⟨0, _⟩   => Send MsgType.int (Send MsgType.int (Recv MsgType.int Eps))
  | ⟨1, _⟩   => Send MsgType.int (Recv MsgType.int Eps)
)) :=
  DSELECT (fun applicationState =>
      let auswahl := applicationState.tail!.tail!.head!
      let index : Fin 2 := match auswahl with -- needed because Fin does not work with free variables
        | 1 => ⟨1, by decide⟩
        | _ => ⟨0, by decide⟩  -- default case
      (applicationState, index))
    (fun i =>
      match i with
      | ⟨0, _⟩ => AdditionExample.additionClient
      | ⟨1, _⟩ => NegationExample.negationClientForLists
      )

def dynamicArithmeticServer : Cmd (List Int) (Choice (fun (i : Fin 2) =>
  match i with
  | ⟨0, _⟩   => Recv MsgType.int (Recv MsgType.int (Send MsgType.int Eps))
  | ⟨1, _⟩   => Recv MsgType.int (Send MsgType.int Eps)
)) :=
  CHOICE 2 (by decide) (fun (i : Fin 2) =>
    match i with
    | ⟨0, _⟩   => AdditionExample.additionServer
    | ⟨1, _⟩   => NegationExample.negationServerForLists
  )

def appStateDynamicBranchingClient : List Int := [187, 187, 3, 1]
def appStateDynamicBranchingServer : List Int := []

end DynamicBranchingExample
