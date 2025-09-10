import LeanSessionTypesTest.NegationExample
import LeanSessionTypesTest.AdditionExample
import LeanSessionTypesTest.DivisionExample
import LeanSessionTypesTest.Utils

open SessionType
open Cmd

namespace StaticBranchingExample

/--
Example of a client that performs arithmetic operations.

It statically selects the first option in the protocol (index 0):
Sends two integer values to the server and receives an integer value as an answer.
The result is stored in the app state in `"result"`.
-/
def arithmeticClientOpt0 : Cmd (MyStruct) 0 (Select (fun (i : Fin 3) =>
  match i with
  | ⟨0, _⟩ => Send MsgType.int (Send MsgType.int (Recv MsgType.int eps0))
  | ⟨1, _⟩ => Send MsgType.int (Send MsgType.int (Recv MsgType.float Eps))
  | ⟨2, _⟩ => Send MsgType.int (Recv MsgType.int eps0)
)) :=
  SELECT 0 AdditionExample.additionClient


/--
Example of a client that performs arithmetic operations.

It statically always selects the second option in the protocol (index 1):
Sends two integer values to the server and receives a float value as an answer.
The result is stored in the app state in `"result"`.
-/
def arithmeticClientOpt1 : Cmd (MyStruct) 0 (Select (fun (i : Fin 3) =>
  match i with
  | ⟨0, _⟩ => Send MsgType.int (Send MsgType.int (Recv MsgType.int eps0))
  | ⟨1, _⟩ => Send MsgType.int (Send MsgType.int (Recv MsgType.float eps0))
  | ⟨2, _⟩ => Send MsgType.int (Recv MsgType.int eps0)
)) :=
  SELECT 1 DivisionExample.divisionClient


/--
Example of a server that performs arithmetic operations.

Depending on the selected option, it either performs addition, division, or negation.
-/
def staticArithmeticServer : Cmd (MyStruct) 0 (Choice (fun (i : Fin 3) =>
  match i with
  | ⟨0, _⟩ => Recv MsgType.int (Recv MsgType.int (Send MsgType.int eps0))
  | ⟨1, _⟩ => Recv MsgType.int (Recv MsgType.int (Send MsgType.float eps0))
  | ⟨2, _⟩ => Recv MsgType.int (Send MsgType.int eps0)
)) :=
  CHOICE 3 (by decide) (fun (i : Fin 3) =>
    match i with
    | ⟨0, _⟩ => AdditionExample.additionServer
    | ⟨1, _⟩ => DivisionExample.divisionServer
    | ⟨2, _⟩ => NegationExample.negationServerForLists
  )


/--
Application state for the static arithmetic client.
-/
def appStateStaticBranchingClient : MyStruct := { intSection := [8, 2], floatSection := []}


/--
Application state for the static arithmetic server.
-/
def appStateStaticBranchingServer : MyStruct := { intSection := [], floatSection := [] }

end StaticBranchingExample
