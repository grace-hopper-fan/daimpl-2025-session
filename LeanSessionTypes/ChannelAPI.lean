import Std.Sync.Channel
import LeanSessionTypes.BasicTypes
--#check Std.CloseableChannel.Sync


structure Channel where
  --A:Type -- Verwendung, wenn A kein Parameter sondern ein "Attribut" ist
  ch : Type
  primSend {T: MsgType} : T.denoteMsgType -> ch -> IO Unit
  primRecv {T: MsgType}: ch -> IO T.denoteMsgType
  primAccept: IO ch
  primClose: ch -> IO Unit

def LeanChannel: Channel := {
  ch := (Std.CloseableChannel.Sync Int) × (Std.CloseableChannel.Sync Bool), -- zwei Channels: einen für Int und einen für Bool
  primSend := fun {T} msg channel => do
    match T with
    | MsgType.int => do
        let (intChannel, _) := channel
        let _ ← intChannel.send msg
    | MsgType.bool =>
        let (_, boolChannel) := channel
        let _ ← boolChannel.send msg
  primRecv := fun {T} channel => do
    let (intChannel, boolChannel) := channel

    match T with
    | MsgType.int => do
      let optMsg ← intChannel.recv
      match optMsg with
      | some intVal => do
        IO.println s!"Received int: {intVal}"
        pure (intVal)
      | none => throw $ IO.userError "Int channel closed"
    | MsgType.bool => do
      let optMsg ← boolChannel.recv
      match optMsg with
      | some boolVal => do
        IO.println s!"Received bool: {boolVal}"
        pure (boolVal)
      | none => throw $ IO.userError "bool channel closed"

  primAccept := do
    let intCh ← Std.CloseableChannel.Sync.new (some 0)
    let boolCh ← Std.CloseableChannel.Sync.new (some 0)
    pure (intCh, boolCh)
  primClose := fun channel => do
    let (intChannel, boolChannel) := channel
    try
      let _ ← intChannel.close
      let _ ← boolChannel.close
      IO.println "Channels closed"
    catch _ =>
      IO.println "Channels already closed"
}
