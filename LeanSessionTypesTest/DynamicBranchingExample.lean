import LeanSessionTypesTest.NegationExample
import LeanSessionTypesTest.AdditionExample
import LeanSessionTypesTest.Utils

open SessionType
open MsgType
open Cmd

namespace DynamicBranchingExample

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
def arithmeticClient : Cmd (ApplicationState Int) (Select (fun (i : Fin 2) =>
  match i with
  | ⟨0, _⟩   => Send INT (Send INT (Recv INT Eps))
  | ⟨1, _⟩   => Send INT (Recv INT Eps)
)) :=
  DSELECT (fun applicationState =>
      let auswahl := applicationState.values["selectOption"]!
      let index : Fin 2 := match auswahl with -- needed because Fin does not work with free variables
        | 1 => ⟨1, by decide⟩
        | _ => ⟨0, by decide⟩  -- default case
      (applicationState, index))
    (fun i =>
      match i with
      | ⟨0, _⟩ => AdditionExample.additionClient
      | ⟨1, _⟩ => NegationExample.negationClient)

def dynamicArithmeticServer : Cmd (ApplicationState Int) (Choice (fun (i : Fin 2) =>
  match i with
  | ⟨0, _⟩   => Recv INT (Recv INT (Send INT Eps))
  | ⟨1, _⟩   => Recv INT (Send INT Eps)
)) :=
  CHOICE 2 (by decide) (fun (i : Fin 2) =>
    match i with
    | ⟨0, _⟩   => AdditionExample.additionServer
    | ⟨1, _⟩   => NegationExample.negationServer
  )

end DynamicBranchingExample
