import LeanSessionTypes.BasicTypes
import LeanSessionTypes.ChannelAPI
import LeanSessionTypes.Interpreter

open SessionType
open MsgType
open Cmd


def runServer {A : Type} {S : SessionType} (cmd : Cmd A S) (initialState : A) : IO A := do
  let channel ← primAccept
  exec cmd initialState channel


-- Negation-Client: sende Int, empfange -x, schließe
def negationClient : Cmd Int (Send INT (Recv INT Eps)) :=
  SEND (fun x => (x, toMsgTypeInt x))
       (RECV (fun msg applicationState =>
         let negated := denoteMsgType msg
         (applicationState)
       ) CLOSE)  -- Empfange die Antwort und gebe sie aus

-- Negation-Server: empfange Int, sende -x, schließe
def negationServer : Cmd Int (Recv INT (Send INT Eps)) :=
  RECV  (fun msg applicationState => (denoteMsgType msg))
        (SEND (fun x =>
          let negated := -x
          (42, toMsgTypeInt negated)
        ) CLOSE)  -- Empfange ein Int, sende -x, dann schließe die Session

#eval runServer negationServer 23 -- 23 sollte der Application State sein

def runBoth {A : Type} {S : SessionType} (cmd1 : Cmd A S) (cmd2 : Cmd A S) (initialState : A) : IO A := do
  let channel ← primAccept
  let state1 ← exec cmd1 initialState channel
  let state2 ← exec cmd2 state1 channel
  return ()

#eval runBoth negationServer negationClient 23 -- sollte -23 senden und dann die Session schließen

/-!
/-!
  Wir definieren ein Protokoll, bei dem zuerst ein `Int` gesendet und dann ein `Bool` empfangen wird.
-/

def simpleSession : SessionType := SessionType.Send Int (SessionType.Recv Bool SessionType.Eps)  -- Session Type: Sende ein Int, empfange ein Bool, dann beende die Session

def dualSession : SessionType := SessionType.Recv Int (SessionType.Send Bool SessionType.Eps)  -- Duales Protokoll: Empfange ein Int, sende ein Bool, dann beende die Session


example : Dual (SessionType.Recv Nat (SessionType.Send Bool SessionType.Eps)) (SessionType.Send Nat (SessionType.Recv Bool SessionType.Eps)) := by infer_instance


def session1 : SessionType := SessionType.Send Int (SessionType.Recv Bool SessionType.Eps)
def session2 : SessionType := SessionType.Recv Int (SessionType.Send Bool SessionType.Eps)

-- Automatische Typenauflösung für Dual
-- instance dual_unfold {r s : Type} [Dual r s] : Dual r s := ⟨⟩

example : Dual session1 session2 := by
  unfold session1 session2  -- Explizit auflösen der Definitionen
  infer_instance            -- Jetzt findet Lean die Instanz

example : Dual (SessionType.Send Int (SessionType.Recv Bool SessionType.Eps)) (SessionType.Recv Int (SessionType.Send Bool SessionType.Eps)) := by infer_instance


/-!

def mySession : SessionType := Send Int (Recv Bool Eps)
def myDual : SessionType := dual mySession

example : Dual mySession myDual := by
  unfold mySession myDual   -- Explizit auflösen der Definitionen
  infer_instance            -- Jetzt findet Lean die Instanz

-/
-/
