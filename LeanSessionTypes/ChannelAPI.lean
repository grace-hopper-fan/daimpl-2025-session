import Std.Sync.Channel
import LeanSessionTypes.BasicTypes

def primAccept (A: Type) :IO (Std.CloseableChannel A) := do
  Std.CloseableChannel.new

def primClose {A : Type} (ch : Std.CloseableChannel A) : IO Unit :=
  ch.close

def primSend {A : Type} (value : A) (ch : Std.CloseableChannel A) : IO Unit := do
  let task <- ch.send value
  let result <- IO.wait task
  match result with
  | Except.ok _ => IO.println s!"Sent successfully"
  | Except.error e => throw (IO.userError s!"Channel send error: {e}")

def primRecv {A : Type} (ch : Std.CloseableChannel A) : IO A := do
  let task <- ch.recv
  let result <- IO.wait task
  match result with
  | some value => return value
  | none => throw (IO.userError "Channel recv error: channel closed")
