import Lean
import Lean.Elab.Tactic
import Std.Data.HashMap

-- set_option diagnostics true
/-!
  Defines the basic types for communication required by session types
-/

-- Supported types for session types
inductive MsgType : Type
| int : MsgType
| bool : MsgType
| string : MsgType
| float : MsgType
| customType: MsgType
deriving Repr

-- um MsgType in Fehlermeldungen ausgeben zu können
instance : ToString MsgType where
  toString
    | MsgType.int        => "int"
    | MsgType.bool       => "bool"
    | MsgType.string     => "string"
    | MsgType.float      => "float"
    | MsgType.customType => "customType"


structure CustomType where
  a : Int
  b : Bool
  c : String

-- The bracket function from the paper
--@[reducible]
def MsgType.denoteMsgType : MsgType → Type
| MsgType.int  => Int
| MsgType.bool => Bool
| MsgType.string => String
| MsgType.float => Float
| MsgType.customType => CustomType

inductive SessionType : Nat -> Type where
| Send {n}   : MsgType → SessionType n → SessionType n
| Recv {n}   : MsgType → SessionType n → SessionType n
| Eps {n}    : SessionType n
| Select {n} : {k : Nat} → (Fin k → SessionType n) → SessionType n
| Choice {n} : {k : Nat} → (Fin k → SessionType n) → SessionType n
| Mu {n}     : SessionType (Nat.succ n) → SessionType n -- öffnet einen neuen Scope
| Var {n}    : Fin n → SessionType n -- Var i referenziert die i-te Typvariable im Scope

def getk {n k : Nat} (r: Fin k → SessionType n) : Nat := k

instance toStringSessionType (n : Nat) : ToString (SessionType n) where
  toString t :=
    let rec aux {m : Nat} (t : SessionType m) : String :=
      match t with
      | SessionType.Send t s   => s!"Send({t}, {aux s})"
      | SessionType.Recv t s   => s!"Recv({t}, {aux s})"
      | SessionType.Eps        => "Eps"
      | SessionType.Select f   =>
          let k := getk f
          let elems := List.finRange k |>.map (fun i => aux (f i))
          s!"Select [{String.intercalate ", " elems}]"
      | SessionType.Choice f   =>
          let k := getk f
          let elems := List.finRange k |>.map (fun i => aux (f i))
          s!"Choice [{String.intercalate ", " elems}]"
      | SessionType.Mu s       => s!"Mu({aux s})"
      | SessionType.Var i      => s!"Var({i.val})"
    aux t



def eps0 : SessionType 0 := SessionType.Eps -- benötigt, siehe Kommentar Z. 14 im NegationExample

-- Cmd describes a program for a session type that works with a local application state.
inductive Cmd (A: Type): Nat → SessionType n → Type where -- A is an ApplicationState
| CLOSE : Cmd A n SessionType.Eps
| SEND {T: MsgType} {S : SessionType n} : (A → (A × T.denoteMsgType)) → Cmd A n S → Cmd A n (SessionType.Send T S)  -- nimmt den application state, extrahiert den  Nachrichtenwert (modifiziert ggf) und schickt das über einen Channel
| RECV {T: MsgType} {S : SessionType n} : (T.denoteMsgType → A → A) → Cmd A n S → Cmd A n (SessionType.Recv T S) -- empfängt Nachricht, speichert Wert in ApplicationState und gibt den neuen ApplicationState zurück
-- Branching constructs

| SELECT {k : Nat} {Si : Fin k → SessionType n} : (i : Fin k) → Cmd A n (Si i) → Cmd A n (SessionType.Select Si) -- wählt Branch i und führt entsprechendes Kommando aus
| DSELECT {k : Nat} {Si : Fin k → SessionType n} : (getl: A → A × Fin k) → ((i : Fin k) → Cmd A n (Si i)) → Cmd A n (SessionType.Select Si) -- select branch i dynamically
-- TODO: schöner umsetzen, dass k > 0 sein muss
| CHOICE (k : Nat) (h : 0 < k) {Si : Fin k → SessionType n} : ((i : Fin k) → Cmd A n (Si i)) → Cmd A n (SessionType.Choice Si) -- bietet alle Branches an, andere Seite wählt
| LOOP {n: Nat} {S : SessionType n.succ} : Cmd A (Nat.succ n) S → Cmd A n (SessionType.Mu S) -- führt ein Kommando solange aus, bis der Client schließt
| CONTINUE {n: Nat} : (i : Fin (n+1)) → Cmd A (n+1) (SessionType.Var i) -- laut Paper eigentlich Fin(n) und Cmd A n, aber wir glauben Fin(n+1) wegen {n = suc n}
| UNROLL {n: Nat} {S: SessionType n.succ} : Cmd A (Nat.succ n) S → Cmd A n (SessionType.Mu S) → Cmd A n (SessionType.Mu S)
