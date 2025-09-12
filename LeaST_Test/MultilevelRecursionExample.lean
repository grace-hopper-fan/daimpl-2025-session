import LeaST.Utils
set_option linter.unusedVariables false

open SessionType
open Cmd

namespace RecursionExample

def appStatePostProtocolClient : Int := 0
def appStatePostProtocolServer : Int := 0

def toMsgTypeBool (x : Bool) : MsgType.bool.denoteMsgType := x

-- SessionType for postClient
def post (S : SessionType n) : SessionType n := Send MsgType.int S

-- implementation of post
def postClient {n : Nat} {S : SessionType n} (continuation : Cmd Int n S) : Cmd Int n (post S) :=
  (SEND (fun applicationState =>
    (applicationState, applicationState))
  continuation)

-- implementation of the dual session of post
def postServer {n : Nat} {S : SessionType n} (continuation : Cmd Int n (generateDual S)) : Cmd Int n (generateDual (post S)) :=
  (RECV (fun msg applicationState =>
    (applicationState)) continuation)

-- SessionType of postProtocol
def postProtocol : SessionType 0 := Mu (
  Select (fun (i : Fin 2) =>
    match i with
    | ⟨0, _⟩ =>
        Mu (
            Select (fun (i : Fin 2) =>
              match i with
              | ⟨0, _⟩ => post (Var 0)
              | ⟨1, _⟩ => Send MsgType.string (Var 1)
            )
          )
      | ⟨1, _⟩ => Send MsgType.string Eps
    )
  )

-- implementation of the dual session of postProtocol
def postProtocolClient : Cmd Int 0 postProtocol :=
  UNROLL
    (SELECT 0
      (UNROLL (SELECT 0 (SEND (fun x => (x, (x + 1))) (CONTINUE 0)))
      (UNROLL (SELECT 0 (SEND (fun x => (x, (x + 2))) (CONTINUE 0)))
      (LOOP (SELECT 1 (SEND (fun x => (
        let y : MsgType.string.denoteMsgType := s!"End of inner loop"
        (x, y))) (CONTINUE 1) ))))))
  (UNROLL
    (SELECT 0
      (UNROLL (SELECT 0 (SEND (fun x => (x, (x + 3))) (CONTINUE 0)))
      (UNROLL (SELECT 0 (SEND (fun x => (x, (x + 4))) (CONTINUE 0)))
      (LOOP (SELECT 1 (SEND (fun x => (
        let y : MsgType.string.denoteMsgType := s!"End of inner loop"
        (x, y))) (CONTINUE 1) ))))))
  (LOOP (SELECT 1 (SEND (fun x => (
    let s : MsgType.string.denoteMsgType := "End of outer loop"
    (x, s)))
   CLOSE))))


-- implementation of the dual session of postProtocol
def postProtocolServer : Cmd Int 0 (generateDual postProtocol) :=
  LOOP (
    CHOICE 2 (by decide) (fun i =>
      match i with
      | ⟨0, _⟩ =>
          LOOP (
            CHOICE 2 (by decide) (fun i =>
              match i with
              | ⟨0, _⟩ => postServer (CONTINUE 0)
              | ⟨1, _⟩ => (RECV (fun msg applicationState =>
          let s : MsgType.string.denoteMsgType := msg
          applicationState) (CONTINUE 1))
          ))
      | ⟨1, _⟩ => (RECV (fun msg applicationState =>
          let s : MsgType.string.denoteMsgType := msg
          applicationState) CLOSE
      )
    )
  )

end RecursionExample
