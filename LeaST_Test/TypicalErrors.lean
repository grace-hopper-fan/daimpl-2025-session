import LeaST.Utils

open SessionType
open Cmd

namespace TypicalErrors

/--
Application state for the not dual client.
-/
def appStateNotDualClient : MyStruct := { intSection := [21, 21], floatSection := [] }

/--
Application state for the not dual server.
-/
def appStateNotDualServer : MyStruct := { intSection := [0, 0], floatSection := [] }

/- ------------------------------------------------------------------------------------------------------
  Correct client and server for reference and to prevent the tests from failing
------------------------------------------------------------------------------------------------------- -/
/--
Correct not dual client.

This is a correct implementation of the not dual client to prevent the tests from failing.
To use any other client, comment this out, and comment the respective client in.
-/
def notDualClient : Cmd (MyStruct) 0 (Send MsgType.int (Send MsgType.int (Recv MsgType.int (Select (fun (i : Fin 2) =>
  match i with
  | ⟨0, _⟩   => Send MsgType.int eps0
  | ⟨1, _⟩   => Send MsgType.float eps0
))))) :=
  SEND (fun applicationState => (applicationState, applicationState.intSection.head!))
    (SEND (fun applicationState => (applicationState, (applicationState.intSection.tail!.head!)))
      (RECV (fun msg applicationState => ({ applicationState with intSection := msg :: applicationState.intSection }))
          (SELECT 0
            (SEND (fun applicationState => (applicationState, applicationState.intSection.head!))
              CLOSE))))

/--
Example of a server that is used to show several error cases.
-/

def notDualServer : Cmd (MyStruct) 0 (Recv MsgType.int (Recv MsgType.int (Send MsgType.int (Choice (fun (i : Fin 2) =>
  match i with
  | ⟨0, _⟩   => Recv MsgType.int eps0
  | ⟨1, _⟩   => Recv MsgType.float eps0
))))) :=
  RECV (fun msg applicationState =>
          ({ applicationState with intSection := msg :: applicationState.intSection }))
    (RECV (fun msg applicationState =>
          ({ applicationState with intSection := msg :: applicationState.intSection }))
      (SEND (fun applicationState => (applicationState, (applicationState.intSection.head! + applicationState.intSection.tail!.head!)))
        (CHOICE 2 (by decide) (fun (i : Fin 2) =>
          match i with
          | ⟨0, _⟩   => RECV (fun msg applicationState => ({ applicationState with intSection := msg :: applicationState.intSection })) CLOSE
          | ⟨1, _⟩   => RECV (fun msg applicationState => ({ applicationState with floatSection := msg :: applicationState.floatSection })) CLOSE
        ))))

/- ------------------------------------------------------------------------------------------------------
  1. SessionTypes are not dual
------------------------------------------------------------------------------------------------------- -/

/- ------------------------------------------------------------------------------------------------------
  1.1 Operation of server and client do not match
------------------------------------------------------------------------------------------------------- -/

/-
def notDualServer : Cmd (MyStruct) 0 (Recv MsgType.int (Recv MsgType.int (Recv MsgType.int (Choice (fun (i : Fin 2) =>
  match i with
  | ⟨0, _⟩   => Recv MsgType.int eps0
  | ⟨1, _⟩   => Recv MsgType.float eps0
))))) :=
  RECV (fun msg applicationState =>
          ({ applicationState with intSection := msg :: applicationState.intSection }))
    (RECV (fun msg applicationState =>
          ({ applicationState with intSection := msg :: applicationState.intSection }))
      (RECV (fun msg applicationState =>
        ({ applicationState with intSection := msg :: applicationState.intSection }))
        (CHOICE 2 (by decide) (fun (i : Fin 2) =>
          match i with
          | ⟨0, _⟩   => RECV (fun msg applicationState => ({ applicationState with intSection := msg :: applicationState.intSection })) CLOSE
          | ⟨1, _⟩   => RECV (fun msg applicationState => ({ applicationState with floatSection := msg :: applicationState.floatSection })) CLOSE
        ))))
-/

/- ------------------------------------------------------------------------------------------------------
  1.2 MsgType mismatch between server and client
------------------------------------------------------------------------------------------------------- -/

/-
def notDualServer : Cmd (MyStruct) 0 (Recv MsgType.float (Recv MsgType.int (Send MsgType.int (Choice (fun (i : Fin 2) =>
  match i with
  | ⟨0, _⟩   => Recv MsgType.int eps0
  | ⟨1, _⟩   => Recv MsgType.float eps0
))))) :=
  RECV (fun msg applicationState =>
          ({ applicationState with floatSection := msg :: applicationState.floatSection }))
    (RECV (fun msg applicationState =>
          ({ applicationState with intSection := msg :: applicationState.intSection }))
      (SEND (fun applicationState => (applicationState, (applicationState.intSection.head! + applicationState.intSection.tail!.head!)))
        (CHOICE 2 (by decide) (fun (i : Fin 2) =>
          match i with
          | ⟨0, _⟩   => RECV (fun msg applicationState => ({ applicationState with intSection := msg :: applicationState.intSection })) CLOSE
          | ⟨1, _⟩   => RECV (fun msg applicationState => ({ applicationState with floatSection := msg :: applicationState.floatSection })) CLOSE
        ))))
-/

/- ------------------------------------------------------------------------------------------------------
  1.3 Number of branches mismatch between server and client
------------------------------------------------------------------------------------------------------- -/

/-
def notDualServer : Cmd (MyStruct) 0 (Recv MsgType.int (Recv MsgType.int (Send MsgType.int (Choice (fun (i : Fin 1) =>
  match i with
  | ⟨0, _⟩   => Recv MsgType.int eps0
))))) :=
  RECV (fun msg applicationState =>
          ({ applicationState with intSection := msg :: applicationState.intSection }))
    (RECV (fun msg applicationState =>
          ({ applicationState with intSection := msg :: applicationState.intSection }))
      (SEND (fun applicationState => (applicationState, (applicationState.intSection.head! + applicationState.intSection.tail!.head!)))
        (CHOICE 1 (by decide) (fun (i : Fin 1) =>
          match i with
          | ⟨0, _⟩   => RECV (fun msg applicationState => ({ applicationState with intSection := msg :: applicationState.intSection })) CLOSE
        ))))
-/

/- ------------------------------------------------------------------------------------------------------
  2. Session type definition does not fit to its implementation
------------------------------------------------------------------------------------------------------- -/

/- ------------------------------------------------------------------------------------------------------
  2.1 Branch is missing in the implementation
------------------------------------------------------------------------------------------------------- -/

/-
def notDualServer : Cmd (MyStruct) 0 (Recv MsgType.int (Recv MsgType.int (Send MsgType.int (Choice (fun (i : Fin 2) =>
  match i with
  | ⟨0, _⟩   => Recv MsgType.int eps0
  | ⟨1, _⟩   => Recv MsgType.float eps0
))))) :=
  RECV (fun msg applicationState =>
          ({ applicationState with intSection := msg :: applicationState.intSection }))
    (RECV (fun msg applicationState =>
          ({ applicationState with intSection := msg :: applicationState.intSection }))
      (SEND (fun applicationState => (applicationState, (applicationState.intSection.head! + applicationState.intSection.tail!.head!)))
        (CHOICE 1 (by decide) (fun (i : Fin 2) =>
          match i with
          | ⟨0, _⟩   => RECV (fun msg applicationState => ({ applicationState with intSection := msg :: applicationState.intSection })) CLOSE
        ))))
-/

/- ------------------------------------------------------------------------------------------------------
  2.2 Operations of the implementation do not fit to the defined session type
------------------------------------------------------------------------------------------------------- -/

/-
def notDualServer : Cmd (MyStruct) 0 (Recv MsgType.int (Recv MsgType.int (Send MsgType.int (Choice (fun (i : Fin 2) =>
  match i with
  | ⟨0, _⟩   => Recv MsgType.int eps0
  | ⟨1, _⟩   => Recv MsgType.float eps0
))))) :=
  RECV (fun msg applicationState =>
          ({ applicationState with intSection := msg :: applicationState.intSection }))
    (RECV (fun msg applicationState =>
          ({ applicationState with intSection := msg :: applicationState.intSection }))
      (RECV (fun msg applicationState =>
        ({ applicationState with intSection := msg :: applicationState.intSection }))
        (CHOICE 2 (by decide) (fun (i : Fin 2) =>
          match i with
          | ⟨0, _⟩   => RECV (fun msg applicationState => ({ applicationState with intSection := msg :: applicationState.intSection })) CLOSE
          | ⟨1, _⟩   => RECV (fun msg applicationState => ({ applicationState with floatSection := msg :: applicationState.floatSection })) CLOSE
        ))))
-/

end TypicalErrors
