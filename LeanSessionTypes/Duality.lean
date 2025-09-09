import LeanSessionTypes.BasicTypes

open SessionType
open MsgType

/- Todo: Equality-Check über MsgType? -/
def checkType : MsgType -> MsgType -> Bool
| MsgType.int, MsgType.int => true
| MsgType.bool, MsgType.bool => true
| MsgType.string, MsgType.string => true
| MsgType.float, MsgType.float => true
| MsgType.customType, MsgType.customType => true
| _, _ => false

def getk {k : Nat} (r: Fin k → SessionType) : Nat := k

def printDualError (msg : String) : IO Unit :=
  IO.eprintln s!"[Duality Error] {msg}"

mutual
  def checkDual : SessionType → SessionType → IO Bool
    --| SessionType.Send T1 r, SessionType.Recv T2 s => checkType T1 T2 && checkDual r s
    | SessionType.Send T1 r, SessionType.Recv T2 s =>
    if checkType T1 T2 then
      checkDual r s
    else
      printDualError s!"Send/Recv types not matching: `{T1}` vs `{T2}`" *> pure false
    | SessionType.Recv T1 r, SessionType.Send T2 s =>
    if checkType T1 T2
      then checkDual r s
    else
      printDualError s!"Recv/Send types not matching: `{T1}` vs `{T2}`" *> pure false
    | SessionType.Eps, SessionType.Eps => pure true
    | SessionType.Select r, SessionType.Choice s =>
        -- mit k als explizitem Parameter würde es auch funktionieren, dann kann man das einfach im Pattern Match abgreifen
        let kr := getk r
        let ks := getk s
        if h : kr = ks then
          let hFin : Fin kr = Fin ks := by rw [h] -- wir machen aus h einen Typbeweis und casten mit dem Wissen
          (List.finRange kr).allM fun i =>
            checkDual (r i) (s (Eq.mp hFin i))
        else
          printDualError s!"Select/Choice number of branches not matching: `{kr}` vs `{ks}`" *> pure false
    | SessionType.Choice r, SessionType.Select s =>
        let kr := getk r
        let ks := getk s
        if h : kr = ks then
          let hFin : Fin kr = Fin ks := by rw [h]
          (List.finRange kr).allM fun i => checkDual (r i) (s (Eq.mp hFin i))
        else
          printDualError s!"Choice/Select number of branches not matching: `{kr}` vs `{ks}`" *> pure false
    | s1, s2 =>
      let head1 := match s1 with
        | SessionType.Send _ _   => "Send"
        | SessionType.Recv _ _   => "Recv"
        | SessionType.Eps        => "Eps"
        | SessionType.Select _   => "Select"
        | SessionType.Choice _   => "Choice"
      let head2 := match s2 with
        | SessionType.Send _ _   => "Send"
        | SessionType.Recv _ _   => "Recv"
        | SessionType.Eps        => "Eps"
        | SessionType.Select _   => "Select"
        | SessionType.Choice _   => "Choice"
      printDualError s!"Session Type Command `{head1}` is not dual to `{head2}`" *> pure false
    end


-- Funktion, die den dualen Session Type zu einem gegebenen Session Type generiert
/-def generateDual : SessionType → SessionType
| Send a r   => Recv a (generateDual r)
| Recv a r   => Send a (generateDual r)
| Eps        => Eps
| Choice r   => Select (fun i => generateDual (r i))
| Select s   => Choice (fun i => generateDual (s i))
-/
