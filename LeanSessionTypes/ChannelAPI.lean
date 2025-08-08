import Std.Sync.Channel
import LeanSessionTypes.BasicTypes
#check Std.CloseableChannel

--namespace ChannelAPI

structure Channel where
  --A:Type -- Verwendung, wenn A kein Parameter sondern ein "Attribut" ist
  ch : Type
  primSend {T: MsgType} : T.denoteMsgType -> ch -> IO Unit
  primRecv {T: MsgType}: ch -> IO T.denoteMsgType
  primAccept: IO ch
  primClose: ch -> IO Unit

def LeanChannel: Channel := {
  ch := (Std.CloseableChannel Int) × (Std.CloseableChannel Bool), -- zwei Channels: einen für Int und einen für Bool
  primSend := fun {T} msg channel => do -- hier hatte er noch gesagt, dass man das T auch als Parameter vom primSend machen kann
    match T with
    | MsgType.int => do
        let (intChannel, _) := channel
        let _ ← intChannel.send msg
    | MsgType.bool =>
        let (_, boolChannel) := channel
        let _ ← boolChannel.send msg
  primRecv := fun {T} channel => do                 -- PROBLEM: hier müssen wir an beiden Channels zuhören um herauszufinden, wo die Nachricht geschickt wird, da wir hier keine Information über den Typ verfügbar ist.
    let (intChannel, boolChannel) := channel

    match T with
    | MsgType.int => do

      let task ← intChannel.recv
      let optMsg ← IO.wait task
      match optMsg with
      | some intVal => pure (intVal)
      | none => throw $ IO.userError "Int channel closed"
    | MsgType.bool => do
      let task ← boolChannel.recv
      let optMsg ← IO.wait task
      match optMsg with
      | some boolVal => pure (boolVal)
      | none => throw $ IO.userError "bool channel closed"

  primAccept := do
    let intCh ← Std.CloseableChannel.new (some 0)
    let boolCh ← Std.CloseableChannel.new (some 0)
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

--end ChannelAPI
