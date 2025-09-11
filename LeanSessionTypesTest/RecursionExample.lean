import LeanSessionTypesTest.Utils
set_option linter.unusedVariables false

open SessionType
open Cmd

namespace RecursionExample

def appStateRecursionClient : Int := 0
def appStateRecursionServer : Int := 0

-- SessionType zu addupCommand
def unaryp (S : SessionType n) : SessionType n :=
  Recv MsgType.int (Send MsgType.int S)

-- Implementierung von unaryp
def addupCommand {n : Nat} {S : SessionType n} (continuation : Cmd Int n S) : Cmd Int n (unaryp S) :=
  RECV (fun msg applicationState =>
      let sum1 : Int := msg
      let sum2 : Int := applicationState
      let sum3 : Int := sum1 + sum2
      ((sum3)))
    (SEND (fun applicationState =>
      (applicationState, applicationState))
    continuation)

-- Implementierung vom Dual von unaryp
def addupCommandDual {n : Nat} {S : SessionType n} (continuation : Cmd Int n (generateDual S)) : Cmd Int n (generateDual (unaryp S)) :=
  SEND (fun applicationState => (applicationState, applicationState))
    (RECV (fun msg applicationState =>
      (applicationState)) continuation)


-- SessionType zu runningSumCommand
def manyunaryp : SessionType 0 :=
  Mu (
    Choice (fun (i : Fin 2) =>
      match i with
      | ⟨0, _⟩ => unaryp (Var 0)
      | ⟨1, _⟩ => Eps
    )
  )

-- Implementierung von manyunaryp
def runningSumCommand : Cmd Int 0 manyunaryp :=
  LOOP (
    CHOICE 2 (by decide) (fun i =>
      match i with
      | ⟨0, _⟩ => addupCommand (CONTINUE 0)
      | ⟨1, _⟩ => CLOSE
    )
  )


-- Implementierung vom Dual von manyunaryp
def runningSumClient : Cmd Int 0 (generateDual manyunaryp) :=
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
