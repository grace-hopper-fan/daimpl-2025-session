import Std.Sync.Channel
import LeanSessionTypes.BasicTypes
#check Std.CloseableChannel

/- Neuer Wrapper-Typ für unsere Nachricht, da wir nicht mit den primitven Typen Pattern matchen können.
    Auf dem main-Branch umgehen wir dies, da wir die Nachricht im MsgType wrappen. -/
inductive MyType
| asInt : Int → MyType
| asBool : Bool → MyType

structure Channel where
  --A:Type -- Verwendung, wenn A kein Parameter sondern ein "Attribut" ist
  ch : Type
  primSend : MyType -> ch -> IO Unit
  primRecv: ch -> IO MyType
  primAccept: IO ch
  primClose: ch -> IO Unit

def LeanChannel: Channel := {
  ch := (Std.CloseableChannel Int) × (Std.CloseableChannel Bool), -- zwei Channels: einen für Int und einen für Bool
  primSend := fun msg channel => do
    match msg with
    | MyType.asInt n => do
        let (intChannel, boolChannel) := channel
        let _ ← intChannel.send n
    | MyType.asBool n =>
        let (intChannel, boolChannel) := channel
        let _ ← boolChannel.send n,
  primRecv := fun channel => do                 -- PROBLEM: hier müssen wir an beiden Channels zuhören um herauszufinden, wo die Nachricht geschickt wird, da wir hier keine Information über den Typ verfügbar ist.
    let (intChannel, boolChannel) := channel

    let intTask ← IO.asTask (do
      let task ← intChannel.recv
      let optMsg ← IO.wait task
      match optMsg with
      | some intVal => pure (MyType.asInt intVal)
      | none => throw $ IO.userError "Int channel closed")

    let boolTask ← IO.asTask (do
      let task ← boolChannel.recv
      let optMsg ← IO.wait task
      match optMsg with
      | some boolVal => pure (MyType.asBool boolVal)
      | none => throw $ IO.userError "Bool channel closed")

    -- Poll both tasks in a loop until one completes
    let rec pollTasks (maxIterations : Nat) : IO MyType := do
      if maxIterations = 0 then
        throw $ IO.userError "Timeout waiting for channels"
      else do
        -- Check if int task is finished
        let intFinished ← IO.hasFinished intTask
        if intFinished then do
          let result ← IO.wait intTask
          match result with
          | Except.ok msg => pure msg
          | Except.error _ =>
            -- Int task failed, try bool task
            let boolFinished ← IO.hasFinished boolTask
            if boolFinished then do
              let boolResult ← IO.wait boolTask
              match boolResult with
              | Except.ok msg => pure msg
              | Except.error e => throw e
            else
              throw $ IO.userError "Int channel failed and bool channel not ready"
        else do
          -- Check if bool task is finished
          let boolFinished ← IO.hasFinished boolTask
          if boolFinished then do
            let result ← IO.wait boolTask
            match result with
            | Except.ok msg => pure msg
            | Except.error _ =>
              -- Bool task failed, continue polling for int task
              pollTasks (maxIterations - 1)
          else do
            -- Neither finished yet, yield and try again
            IO.sleep 1  -- Small sleep to avoid busy waiting
            pollTasks (maxIterations - 1)

    pollTasks 10000  -- Max 10000 iterations with 1ms sleep = 10 second timeout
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
