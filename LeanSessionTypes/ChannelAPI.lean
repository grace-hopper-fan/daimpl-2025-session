import Std.Sync.Channel
import LeanSessionTypes.BasicTypes

/--
Channel API for session types
It provides a way to send MessageTypes

- `primSend`: Sends a message of a given type over the channel
- `primRecv`: Receives a message of a given type from the channel
- `primAccept`: Creates a new channel
- `primClose`: Closes the channel
-/
structure Channel where
  --A:Type -- Verwendung, wenn A kein Parameter sondern ein "Attribut" ist
  ch : Type
  primSend {T: MsgType} : T.denoteMsgType -> ch -> IO Unit
  primRecv {T: MsgType}: ch -> IO T.denoteMsgType
  primAccept: IO ch
  primClose: ch -> IO Unit


/-- Concrete implementation of the Channel API

It contains channels for every possible message type, and implements the required functions for managing, sending, and receiving messages.
-/
def LeanChannel: Channel := {
  ch := (Std.CloseableChannel.Sync Int) × (Std.CloseableChannel.Sync Bool) × (Std.CloseableChannel.Sync String) × (Std.CloseableChannel.Sync Float) × (Std.CloseableChannel.Sync CustomType), -- Channels for every possible type
  primSend := fun {T} msg channel => do
    match T with
    | MsgType.int => do
        let (intChannel, _, _, _, _) := channel
        let _ ← intChannel.send msg
    | MsgType.bool =>
        let (_, boolChannel, _, _, _) := channel
        let _ ← boolChannel.send msg
    | MsgType.string =>
        let (_, _, stringChannel, _, _) := channel
        let _ ← stringChannel.send msg
    | MsgType.float =>
        let (_, _, _, floatChannel, _) := channel
        let _ ← floatChannel.send msg
    | MsgType.customType =>
        let (_, _, _, _, customChannel) := channel
        let _ ← customChannel.send msg

  primRecv := fun {T} channel => do
    let (intChannel, boolChannel, stringChannel, floatChannel, customChannel) := channel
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
    | MsgType.string => do
      let optMsg ← stringChannel.recv
      match optMsg with
      | some stringVal => do
        IO.println s!"Received string: {stringVal}"
        pure (stringVal)
      | none => throw $ IO.userError "string channel closed"
    | MsgType.float => do
      let optMsg ← floatChannel.recv
      match optMsg with
      | some floatVal => do
        IO.println s!"Received float: {floatVal}"
        pure (floatVal)
      | none => throw $ IO.userError "float channel closed"
    | MsgType.customType =>
        let optMsg ← customChannel.recv
        match optMsg with
        | some customVal => do
          IO.println s!"Received customType: {customVal}"
          pure (customVal)
        | none => throw $ IO.userError "customType channel closed"

  primAccept := do
    let intCh ← Std.CloseableChannel.Sync.new (some 0)
    let boolCh ← Std.CloseableChannel.Sync.new (some 0)
    let stringCh ← Std.CloseableChannel.Sync.new (some 0)
    let floatCh ← Std.CloseableChannel.Sync.new (some 0)
    let customCh ← Std.CloseableChannel.Sync.new (some 0)
    pure (intCh, boolCh, stringCh, floatCh, customCh)

  primClose := fun channel => do
    let (intChannel, boolChannel, stringChannel, floatChannel, customChannel) := channel
    try
      let _ ← intChannel.close
      let _ ← boolChannel.close
      let _ ← stringChannel.close
      let _ ← floatChannel.close
      let _ ← customChannel.close
      IO.println "Channels closed"
    catch _ =>
      IO.println "Channels already closed"
}
