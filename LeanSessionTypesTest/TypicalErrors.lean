import LeanSessionTypesTest.Utils

open SessionType
open MsgType
open Cmd

namespace TypicalErrors


/- Applicationstates for the examples -/

def appStateNotDualClient : MyStruct := { intSection := [21, 21], floatSection := [] }

def appStateNotDualServer : MyStruct := { intSection := [], floatSection := [] }


/-------------------------------------------------------------------------------------------------------
  1.1 Used Commands are not dual
--------------------------------------------------------------------------------------------------------/

def notDualClient : Cmd (MyStruct) (Send MsgType.int (Send MsgType.int (Recv MsgType.int (Select (fun (i : Fin 2) =>
  match i with
  | ⟨0, _⟩   => Send MsgType.int Eps
  | ⟨1, _⟩   => Send MsgType.float Eps
))))) :=
  SEND (fun applicationState => (applicationState, toMsgTypeInt applicationState.intSection.head!))
    (SEND (fun applicationState => (applicationState, toMsgTypeInt (applicationState.intSection.tail!.head!)))
      (RECV (fun msg applicationState => ({ applicationState with intSection := msg :: applicationState.intSection }))
          (SELECT 0
            (SEND (fun applicationState => (applicationState, toMsgTypeInt applicationState.intSection.head!))
              CLOSE))))


/-
def notDualServer : Cmd (MyStruct) (Recv MsgType.int (Recv MsgType.int (Recv MsgType.int (Choice (fun (i : Fin 2) =>
  match i with
  | ⟨0, _⟩   => Recv MsgType.int Eps
  | ⟨1, _⟩   => Recv MsgType.float Eps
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
  1.2 Type mismatch between Server and Client
------------------------------------------------------------------------------------------------------- -/

/-
def notDualServer : Cmd (MyStruct) (Recv MsgType.float (Recv MsgType.int (Send MsgType.int (Choice (fun (i : Fin 2) =>
  match i with
  | ⟨0, _⟩   => Recv MsgType.int Eps
  | ⟨1, _⟩   => Recv MsgType.float Eps
))))) :=
  RECV (fun msg applicationState =>
          ({ applicationState with floatSection := msg :: applicationState.floatSection }))
    (RECV (fun msg applicationState =>
          ({ applicationState with intSection := msg :: applicationState.intSection }))
      (SEND (fun applicationState => (applicationState, toMsgTypeInt (applicationState.intSection.head! + applicationState.intSection.tail!.head!)))
        (CHOICE 2 (by decide) (fun (i : Fin 2) =>
          match i with
          | ⟨0, _⟩   => RECV (fun msg applicationState => ({ applicationState with intSection := msg :: applicationState.intSection })) CLOSE
          | ⟨1, _⟩   => RECV (fun msg applicationState => ({ applicationState with floatSection := msg :: applicationState.floatSection })) CLOSE
        ))))
-/



/- ------------------------------------------------------------------------------------------------------
  1.3 Number of branches mismatch between Server and Client
------------------------------------------------------------------------------------------------------- -/


/-
def notDualServer : Cmd (MyStruct) (Recv MsgType.int (Recv MsgType.int (Send MsgType.int (Choice (fun (i : Fin 1) =>
  match i with
  | ⟨0, _⟩   => Recv MsgType.int Eps
))))) :=
  RECV (fun msg applicationState =>
          ({ applicationState with intSection := msg :: applicationState.intSection }))
    (RECV (fun msg applicationState =>
          ({ applicationState with intSection := msg :: applicationState.intSection }))
      (SEND (fun applicationState => (applicationState, toMsgTypeInt (applicationState.intSection.head! + applicationState.intSection.tail!.head!)))
        (CHOICE 1 (by decide) (fun (i : Fin 1) =>
          match i with
          | ⟨0, _⟩   => RECV (fun msg applicationState => ({ applicationState with intSection := msg :: applicationState.intSection })) CLOSE
        ))))

-/


/- ------------------------------------------------------------------------------------------------------
  Defined Type of the SessionType does not fit to its implementation
------------------------------------------------------------------------------------------------------- -/

/-
def notDualServer : Cmd (MyStruct) (Recv MsgType.int (Recv MsgType.int (Send MsgType.int (Choice (fun (i : Fin 2) =>
  match i with
  | ⟨0, _⟩   => Recv MsgType.int Eps
  | ⟨1, _⟩   => Recv MsgType.float Eps
))))) :=
  RECV (fun msg applicationState =>
          ({ applicationState with intSection := msg :: applicationState.intSection }))
    (RECV (fun msg applicationState =>
          ({ applicationState with intSection := msg :: applicationState.intSection }))
      (SEND (fun applicationState => (applicationState, toMsgTypeInt (applicationState.intSection.head! + applicationState.intSection.tail!.head!)))
        (CHOICE 1 (by decide) (fun (i : Fin 2) =>
          match i with
          | ⟨0, _⟩   => RECV (fun msg applicationState => ({ applicationState with intSection := msg :: applicationState.intSection })) CLOSE
        ))))
-/

/-
def notDualServer : Cmd (MyStruct) (Recv MsgType.int (Recv MsgType.int (Send MsgType.int (Choice (fun (i : Fin 2) =>
  match i with
  | ⟨0, _⟩   => Recv MsgType.int Eps
  | ⟨1, _⟩   => Recv MsgType.float Eps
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
