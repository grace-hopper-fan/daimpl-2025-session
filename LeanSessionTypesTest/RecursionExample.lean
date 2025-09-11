import LeanSessionTypesTest.Utils

open SessionType
open Cmd

namespace RecursionExample

def appStateRecursionClient : Int := 0
def appStateRecursionServer : Int := 5

-- SessionType
def unarypClient (S : SessionType n) : SessionType n :=
  Send MsgType.int (Recv MsgType.int S)

-- Implementierung von ↑
def unarypClientImplementation {n : Nat} {S : SessionType n} (continuation : Cmd Int n S) : Cmd Int n (unarypClient S) :=
  SEND (fun applicationState => (applicationState, applicationState))
    (RECV (fun msg applicationState =>
      (applicationState)) continuation)

-- SessionType
def unarypServer (S : SessionType n) : SessionType n :=
  Recv MsgType.int (Send MsgType.int S)

-- Implementierung von ↑
def addupCommand {n : Nat} {S : SessionType n}
  (continuation : Cmd Int n S)
  : Cmd Int n (unarypServer S) :=

  RECV (fun msg applicationState =>
      let sum1 : Int := msg
      let sum2 : Int := applicationState
      let sum3 : Int := sum1 + sum2
      ((sum3)))
    (SEND (fun applicationState =>
      (applicationState, applicationState))
    continuation)


-- SessionType
def manyUnarypServer : SessionType 0 :=
  Mu (
    Choice (fun (i : Fin 2) =>
      match i with
      | ⟨0, _⟩ => unarypServer (Var 0)
      | ⟨1, _⟩ => Eps
    )
  )

-- Implementierung von ↑
def runningSumCommand : Cmd Int 0 manyUnarypServer :=
  LOOP (
    CHOICE 2 (by decide) (fun i =>
      match i with
      | ⟨0, _⟩ => addupCommand (CONTINUE 0)
      | ⟨1, _⟩ => CLOSE
    )
  )

-- SessionType
def manyUnarypClient : SessionType 0 :=
  Mu (
    Select (fun (i : Fin 2) =>
      match i with
      | ⟨0, _⟩ => unarypClient (Var 0)
      | ⟨1, _⟩ => Eps
    )
  )


-- Implementierung von ↑
def runningSumClient : Cmd Int 0 manyUnarypClient :=
  UNROLL (
    SELECT 0
      (SEND (fun x => (x, (x + 17)))
        (RECV (fun msg x => x)
          (CONTINUE 0)))
  )
  (UNROLL (
    SELECT 0
      (SEND (fun x => (x, (x + 4)))
        (RECV (fun msg x => x)
          (CONTINUE 0)))
  )
  (LOOP (
    SELECT 1 CLOSE
  )))

end RecursionExample
