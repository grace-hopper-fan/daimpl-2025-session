import Std.Sync.Channel
import LeanSessionTypes.BasicTypes
#check Std.CloseableChannel


structure Channel where
  A:Type
  ch : Type
  primSend: A -> ch -> IO Unit

def LeanChannel (A:Type): Channel := { A:=A, ch := Std.CloseableChannel A, primSend := fun msg ch => do
  let _ <- ch.send msg }

/------- Old version: ------------
structure Channel (ct : Type) where
  ch : Std.CloseableChannel ct
-/

-- Akzeptiere eine neue Verbindung (hier als Platzhalter, da Lean keine echten Sockets hat)
def primAccept : IO (Channel MsgType) := do
  let ch ← Std.CloseableChannel.new (some 0)
  pure { ch := ch }

-- Schließe einen Channel
def primClose (ch : Channel MsgType) : IO Unit := do
  try
    ch.ch.close
    IO.println "Channel closed"
  catch _ =>
    IO.println "Channel already closed"

def createMsgType : MsgType :=
  MsgType.int -- Hier wird angenommen, dass MsgType.int ein Int repräsentiert

-- ich glaube, hier fehlt noch der Application State bei primSend und primRecv
def primSend (ch : Channel MsgType) (msg : MsgType) : IO Unit := do
  -- Hier wird angenommen, dass msg ein MsgType ist, in der Realität würdest du serialisieren
  let task ← ch.ch.send msg
  let _ ← IO.wait task
  --IO.println s!"Sent message: {denoteMsgType msg}"
  pure ()

def primRecv (ch : Channel MsgType) : IO MsgType := do
  let task ← ch.ch.recv
  let optMsg ← IO.wait task
  match optMsg with
  | some msg =>
      -- IO.println s!"Received message: {msg}"
      pure msg
  | none => throw $ IO.userError "Received no message"
