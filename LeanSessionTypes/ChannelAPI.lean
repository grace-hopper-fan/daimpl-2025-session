import Std.Sync.Channel
import LeanSessionTypes.BasicTypes

def primAccept :IO (Std.CloseableChannel MsgType) := do
  Std.CloseableChannel.new

def primClose (ch : Std.CloseableChannel MsgType) : IO Unit :=
  ch.close

def primSend (value : MsgType) (ch : Std.CloseableChannel MsgType) : IO Unit := do
  let task <- ch.send value
  let result <- IO.wait task
  match result with
  | Except.ok _ => IO.println s!"Sent successfully"
  | Except.error e => throw (IO.userError s!"Channel send error: {e}")

def primRecv (ch : Std.CloseableChannel MsgType) : IO MsgType := do
  let task <- ch.recv
  let result <- IO.wait task
  match result with
  | some value => return value
  | none => throw (IO.userError "Channel recv error: channel closed")
