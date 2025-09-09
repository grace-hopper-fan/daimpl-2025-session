import LeanSessionTypes.BasicTypes

open SessionType
open MsgType


def checkType : MsgType -> MsgType -> Bool
| MsgType.int, MsgType.int => true
| MsgType.bool, MsgType.bool => true
| MsgType.string, MsgType.string => true
| MsgType.float, MsgType.float => true
| MsgType.customType, MsgType.customType => true
| _, _ => false

def getk {k : Nat} (r: Fin k → SessionType) : Nat := k


mutual
  def checkDual : SessionType → SessionType → Bool
    | SessionType.Send T1 r, SessionType.Recv T2 s => checkType T1 T2 && checkDual r s
    | SessionType.Recv T1 r, SessionType.Send T2 s => checkType T1 T2 && checkDual r s
    | SessionType.Eps, SessionType.Eps => true
    | SessionType.Select r, SessionType.Choice s =>
        -- mit k als explizitem Parameter würde es auch funktionieren, dann kann man das einfach im Pattern Match abgreifen
        let kr := getk r
        let ks := getk s
        if h : kr = ks then
          let hFin : Fin kr = Fin ks := by rw [h] -- wir machen aus h einen Typbeweis und casten mit dem Wissen
          (List.finRange kr).all fun i =>
            checkDual (r i) (s (Eq.mp hFin i))
        else
            false
    | SessionType.Choice r, SessionType.Select s =>
        let kr := getk r
        let ks := getk s
        if h : kr = ks then
          let hFin : Fin kr = Fin ks := by rw [h]
          (List.finRange kr).all fun i => checkDual (r i) (s (Eq.mp hFin i))
        else
          false
    | _, _ => false
end


-- Funktion, die den dualen Session Type zu einem gegebenen Session Type generiert
/-def generateDual : SessionType → SessionType
| Send a r   => Recv a (generateDual r)
| Recv a r   => Send a (generateDual r)
| Eps        => Eps
| Choice r   => Select (fun i => generateDual (r i))
| Select s   => Choice (fun i => generateDual (s i))
-/
