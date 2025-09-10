import LeanSessionTypesTest.NegationExample
import LeanSessionTypesTest.AdditionExample
import LeanSessionTypesTest.DivisionExample
import LeanSessionTypesTest.Utils

open SessionType
open Cmd

namespace DynamicBranchingExample

/--
Example of a client that can dynamically choose between addition, division, and negation operations.

The choice is determined by the third integer in the `intSection` of the `MyStruct` application state, as the values at position 1 and 2 are used for the operation.
It uses a `Select` construct to branch the communication based on the chosen operation, and then reuses the existing client implementations `additionClient`, `divisionClient`, and `negationClientForLists`.
-/
def arithmeticClient : Cmd (MyStruct) 0 (Select (fun (i : Fin 3) =>
  match i with
  | ⟨0, _⟩   => Send MsgType.int (Send MsgType.int (Recv MsgType.int eps0))
  | ⟨1, _⟩   => Send MsgType.int (Send MsgType.int (Recv MsgType.float eps0))
  | ⟨2, _⟩   => Send MsgType.int (Recv MsgType.int eps0)
)) :=
  DSELECT (
    fun applicationState =>
      let selection := applicationState.intSection.tail!.tail!.head!
      let index : Fin 3 := ⟨selection.natAbs % 3, by omega⟩
      (applicationState, index))
    (fun i =>
      match i with
      | ⟨0, _⟩ => AdditionExample.additionClient
      | ⟨1, _⟩ => DivisionExample.divisionClient
      | ⟨2, _⟩ => NegationExample.negationClientForLists
    )


/--
Example of a server that can dynamically execute arithmetic operations.

The choice is determined by the `dynamicArithmeticClient` via the `Select` construct.
-/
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


/--
Application state for the dynamic branching client.

It uses the `intSection` to determine the operation to perform.
The first two values are used as the operands for the selected operation.
The third value is used to select the operation.
-/
def appStateDynamicBranchingClient : MyStruct := { intSection := [8, 2, 1], floatSection := []}


/--
Application state for the dynamic branching server.

The `intSection` is used to temporarily store the operands received from the client.
-/
def appStateDynamicBranchingServer : MyStruct := { intSection := [], floatSection := [] }


end DynamicBranchingExample
