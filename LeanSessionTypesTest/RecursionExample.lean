/-import LeanSessionTypesTest.Utils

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


def unarypClient (S : SessionType n) : SessionType n :=
  Send INT (Recv INT S)

-- unarypServer S = ? int · ! int · S
def unarypServer (S : SessionType n) : SessionType n :=
  Recv INT (Send INT S)

-- manyUnaryp: SessionType 0
-- manyUnaryp = μ (& [unaryp (' zero), end]
-- Die Syntax mit dem `unaryp 1 (Var 0)` verstehe ich noch nicht ganz
def manyUnarypServer : SessionType 0 :=
  Mu (
    Choice (fun (i : Fin 2) =>
      match i with
      | ⟨0, _⟩ => unarypClient (Var 0)
      | ⟨1, _⟩ => Eps
    )
  )

--def addupCommand {n : Nat} {S : SessionType n} : Cmd (ApplicationState Int) n S → Cmd (ApplicationState Int) n (unaryp S) :=
def addupCommand {n : Nat} {S : SessionType n} (continuation : Cmd (ApplicationState Int) n S) : Cmd (ApplicationState Int) n (unaryp S) :=
  RECV (fun msg state =>
      let newValue := (denoteMsgType msg) + state.values["sum"]!
      { state with values := state.values.insert "sum" newValue })
    (SEND (fun state =>
      let currentSum := state.values["sum"]!
      (state, toMsgTypeInt currentSum))
    continuation)

def runningSumCommand : Cmd (ApplicationState Int) 0 manyUnarypServer :=
  LOOP (
    CHOICE 2 (by decide) (fun i =>
      match i with
      | ⟨0, _⟩ => addupCommand (CONTINUE 0)
      | ⟨1, _⟩ => CLOSE
    )
  )

def manyUnarypClient : SessionType 0 :=
  Mu (
    Select (fun (i : Fin 2) =>
      match i with
      | ⟨0, _⟩ => unarypServer (Var 0)
      | ⟨1, _⟩ => Eps
    )
  )


/- TODO: UNROLL Client -/
def running-sum-client : Cmd 0 (ApplicationState Int) manyUnarypClient :=
    (LOOP
        (SELECT (0.succ)
           CLOSE
        )
      )



end RecursionExample
-/
