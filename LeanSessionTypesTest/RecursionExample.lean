import LeanSessionTypesTest.Utils

open SessionType
open MsgType
open Cmd

namespace RecursionExample

def St : SessionType 3 := Send INT (Recv INT Eps)


-- negation client: send Int, receive -x, close
def negationClient : Cmd (ApplicationState Int) 3 St :=
  SEND (fun applicationState => (applicationState, toMsgTypeInt applicationState.values["valueX"]!))
    (RECV (fun msg applicationState =>
      let applicationState := { applicationState with values := applicationState.values.insert "valueX" (denoteMsgType msg) }
      (applicationState))
    CLOSE)  -- Empfange die Antwort und gebe sie aus


-- unaryp: Session n → Session n
-- unaryp S = ? int · ! int · S
def unaryp (S : SessionType n) : SessionType n :=
  Recv INT (Send INT S)

-- manyUnaryp: SessionType 0
-- manyUnaryp = μ (& [unaryp (' zero), end]
-- Die Syntax mit dem `unaryp 1 (Var 0)` verstehe ich noch nicht ganz
def manyUnaryp : SessionType 0 :=
  Mu (
    Choice (fun (i : Fin 2) =>
      match i with
      | ⟨0, _⟩ => unaryp (Var 0)
      | ⟨1, _⟩ => Eps
    )
  )

--def addupCommand {n : Nat} {S : SessionType n} : Cmd (ApplicationState Int) n S → Cmd (ApplicationState Int) n (unaryp S) :=
def addupCommand {n : Nat} {S : SessionType n} (cmd : Cmd (ApplicationState Int) n S) : Cmd (ApplicationState Int) n (unaryp S) :=
  RECV (fun msg state =>
      let newValue := (denoteMsgType msg) + state.values["sum"]!
      { state with values := state.values.insert "sum" newValue })
    (SEND (fun state =>
      let currentSum := state.values["sum"]!
      (state, toMsgTypeInt currentSum))
    cmd)

def runningSumCommand : Cmd (ApplicationState Int) 0 manyUnaryp :=
  LOOP (
    CHOICE 2 (by decide) (fun i =>
      match i with
      | ⟨0, _⟩ => addupCommand (CONTINUE 0)
      | ⟨1, _⟩ => CLOSE
    )
  )

/- TODO: UNROLL Client -/

end RecursionExample
