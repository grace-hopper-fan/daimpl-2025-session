import LeanSessionTypes.BasicTypes
import LeanSessionTypes.ChannelAPI
import LeanSessionTypes.Interpreter
import LeanSessionTypesTest.NegationExample

open SessionType
open MsgType
open Cmd


def negationClientImplementation {A: ApplicationState Int} : Cmd A (Send INT (Recv INT Eps)) :=
  SEND (fun applicationState => (applicationState, toMsgTypeInt applicationState.values["valueX"]!))
    (RECV (fun msg applicationState =>
            let applicationState := { applicationState with values := applicationState.values.insert "valueX" (denoteMsgType msg) }
            (applicationState))
      CLOSE)  -- Empfange die Antwort und gebe sie aus

def negationServerImplementation {A: ApplicationState Int} : Cmd A (Recv INT (Send INT Eps)) :=
    RECV (fun msg applicationState =>
          let applicationState := { applicationState with values := applicationState.values.insert "valueX" (denoteMsgType msg) }
          (applicationState))
    (SEND (fun applicationState =>
            let x := applicationState.values["valueX"]!
            let negated := -x
            (applicationState, toMsgTypeInt negated))
      CLOSE)  -- Empfange ein Int, sende negierten Wert, dann schließe die Session


def arithmeticClient {A: ApplicationState Int} : Cmd A (Select (fun (i : Fin 2) =>
  match i with
  | ⟨0, _⟩   => Send INT (Send INT (Send INT Eps))
  | ⟨1, _⟩   => Send INT (Recv INT Eps)
)) :=
  SELECT 0
      (SEND (fun applicationState => (applicationState, toMsgTypeInt applicationState.values["valueX"]!))
        (SEND (fun applicationState => (applicationState, toMsgTypeInt applicationState.values["valueX"]!))
          (SEND (fun applicationState => (applicationState, toMsgTypeInt applicationState.values["valueX"]!))
            CLOSE)))  -- Empfange die Antwort und gebe sie aus

def arithmeticServer {A: ApplicationState Int} : Cmd A (Choice (fun (i : Fin 2) =>
  match i with
  | ⟨0, _⟩   => Recv INT (Recv INT (Recv INT Eps))
  | ⟨1, _⟩   => Recv INT (Send INT Eps)
)) :=
  CHOICE (fun (i : Fin 2) =>
    match i with
    | ⟨0, _⟩   =>
        RECV (fun msg applicationState =>
          let applicationState := { applicationState with values := applicationState.values.insert "valueX" (denoteMsgType msg) }
          (applicationState))
            (RECV (fun msg applicationState =>
            let applicationState := { applicationState with values := applicationState.values.insert "valueX" (denoteMsgType msg) }
            (applicationState))
              (RECV (fun msg applicationState =>
                let applicationState := { applicationState with values := applicationState.values.insert "valueX" (denoteMsgType msg) }
                (applicationState))
                  CLOSE))
    | ⟨1, _⟩   => negationServerImplementation
  )

#eval runBothParallel (arithmeticServer (A := appState)) (arithmeticClient (A := appState)) appState
