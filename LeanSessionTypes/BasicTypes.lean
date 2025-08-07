import Lean
import Lean.Elab.Tactic
import Std.Data.HashMap

/-!
  Defines the basic types for communication required by session types
-/

-- Wrapper for the current state of the application
structure ApplicationState (α : Type) where
  values : Std.HashMap String α
  -- all variables of the application sttate, currently we only support string, so the user has to handle wrapping and unwrapping by himself

def mkApplicationState (α : Type) (values: List (String × α)) : ApplicationState (α) :=
  ApplicationState.mk (
    values.foldl (init := Std.HashMap.emptyWithCapacity) (fun acc (name, value) => acc.insert name value) -- holds a default of 8 mappings
  )

-- Supported types for session types
inductive MsgType
| INT : Int → MsgType
| BOOL : Bool → MsgType
deriving BEq, Repr

-- Mapping from MsgType to Lean types
def denoteMsgType : MsgType → Int
| MsgType.INT x    => x
| MsgType.BOOL b   => if b then 1 else 0

-- Helper functions for converting to MsgType
def toMsgTypeInt (x : Int) : MsgType := MsgType.INT x
def toMsgTypeBool (b : Bool) : MsgType := MsgType.BOOL b

/--
  Hilfsfunktion, die den Nachfolger von `n` berechnet.
-/
def suc (n : Nat) : Nat := n + 1

/--
  `n` gibt die Anzahl der Typvariablen im Scope an
-/
inductive SessionType : Nat -> Type where
| Send {n}   : (Int → MsgType) → SessionType n → SessionType n
| Recv {n}   : (Int → MsgType) → SessionType n → SessionType n
| Eps {n}    : SessionType n
| Select {n} : {k : Nat} → (Fin k → SessionType n) → SessionType n
| Choice {n} : {k : Nat} → (Fin k → SessionType n) → SessionType n
| Mu {n}     : SessionType (Nat.succ n) → SessionType n -- öffnet einen neuen Scope
| Var {n}    : Fin n → SessionType n -- Var i referenziert die i-te Typvariable im Scope


-- Cmd describes a program for a session type that works with a local application state.
inductive Cmd (A: Type): Nat → SessionType n → Type where -- A is an ApplicationState
| CLOSE : Cmd A n SessionType.Eps
| SEND {S : SessionType n} : (A → (A × MsgType)) → Cmd A n S → Cmd A n (SessionType.Send M S)  -- nimmt den application state, extrahiert den  Nachrichtenwert (modifiziert ggf) und schickt das über einen Channel
| RECV {S : SessionType n} : (MsgType → A → A) → Cmd A n S → Cmd A n (SessionType.Recv T S) -- empfängt Nachricht, speichert Wert in ApplicationState und gibt den neuen ApplicationState zurück
-- Branching constructs
| SELECT {k : Nat} {Si : Fin k → SessionType n} : (i : Fin k) → Cmd A n (Si i) → Cmd A n (SessionType.Select Si) -- wählt Branch i und führt entsprechendes Kommando aus
| DSELECT {k : Nat} {Si : Fin k → SessionType n} : (getl: A → A × Fin k) → ((i : Fin k) → Cmd A n (Si i)) → Cmd A n (SessionType.Select Si) -- select branch i dynamically
-- TODO: schöner umsetzen, dass k > 0 sein muss
| CHOICE (k : Nat) (h : 0 < k) {Si : Fin k → SessionType n} : ((i : Fin k) → Cmd A n (Si i)) → Cmd A n (SessionType.Choice Si) -- bietet alle Branches an, andere Seite wählt
| LOOP {S : SessionType (Nat.succ n)} : Cmd A (Nat.succ n) S → Cmd A n (SessionType.Mu S) -- führt ein Kommando solange aus, bis der Client schließt
| CONTINUE {n: Nat} : (i : Fin n) → Cmd A n (SessionType.Var i)
| UNROLL {n: Nat} : Cmd A (Nat.succ n) S → Cmd A n (SessionType.Mu S) → Cmd A n (SessionType.Mu S)

def toNat {m : Nat} (i : Fin m) : Nat := i.val

/-def opposite {n : Nat} : Fin n → Fin n
  | i =>
    match n with
    | 0 => (fun _ => by
               -- impossible: Fin 0 has no inhabitants
               match i with
               | _ => by admit) i
    | _ =>
      let m := n - 1 - i.val
      -- we must show `m < n` to build `Fin.mk m _`.
      -- This is routine since m ≤ n - 1 < n.
      have h : m < n := by
        calc
          m = n - 1 - i.val := by rfl
          _ ≤ n - 1 := Nat.sub_le _ _
          _ < n := Nat.lt_succ_self (n - 1)
      Fin.mk m h

def CmdStack (n : Nat) (A : Type) : Type :=
  (i : Fin n) → Sigma fun (S : SessionType (toNat (opposite i))) => Cmd (toNat (opposite i)) A S
  -/

/-

import Lean
import Lean.Elab.Tactic
import Std.Data.HashMap

/-!
  Defines the basic types for communication required by session types
-/

-- Wrapper for the current state of the application
structure ApplicationState (α : Type) where
  values : Std.HashMap String α
  -- all variables of the application sttate, currently we only support string, so the user has to handle wrapping and unwrapping by himself

def mkApplicationState (α : Type) (values: List (String × α)) : ApplicationState (α) :=
  ApplicationState.mk (
    values.foldl (init := Std.HashMap.emptyWithCapacity) (fun acc (name, value) => acc.insert name value) -- holds a default of 8 mappings
  )

-- Supported types for session types
inductive MsgType
| INT : Int -> MsgType
| BOOL : Bool → MsgType

--| INT : MsgType
--| BOOL : MsgType
deriving BEq, Repr

def denoteMsgType : MsgType → Int
| MsgType.INT x    => x
| MsgType.BOOL b   => if b then 1 else 0

-- Helper functions for converting to MsgType
def toMsgTypeInt (x : Int) : MsgType := MsgType.INT x
def toMsgTypeBool (b : Bool) : MsgType := MsgType.BOOL b

-- Mapping from MsgType to Lean types
/-def denoteMsgType : MsgType -> Type
| MsgType.INT   => Int
| MsgType.BOOL   => Bool
-/

inductive SessionType
| Send   : (Int → MsgType) → SessionType → SessionType
| Recv   : (Int → MsgType) → SessionType → SessionType
| Eps    : SessionType
| Select  : {k : Nat} → (Fin k → SessionType) → SessionType -- es gibt k Alternativen, die gewählt werden können
| Choice  : {k : Nat} → (Fin k → SessionType) → SessionType


-- Cmd describes a program for a session type that works with a local application state.
inductive Cmd (A: Type): SessionType → Type where -- A is an ApplicationState
| CLOSE : Cmd A SessionType.Eps
| SEND {S : SessionType} : (A → (A × MsgType)) → Cmd A S → Cmd A (SessionType.Send M S)  -- nimmt den application state, extrahiert den  Nachrichtenwert (modifiziert ggf) und schickt das über einen Channel
| RECV {S : SessionType} : (MsgType → A → A) → Cmd A S → Cmd A (SessionType.Recv T S) -- empfängt Nachricht, speichert Wert in ApplicationState und gibt den neuen ApplicationState zurück
-- Branching constructs
| SELECT {k : Nat} {Si : Fin k → SessionType} : (i : Fin k) → Cmd A (Si i) → Cmd A (SessionType.Select Si) -- wählt Branch i und führt entsprechendes Kommando aus
| DSELECT {k : Nat} {Si : Fin k → SessionType} : (getl: A → A × Fin k) → ((i : Fin k) → Cmd A (Si i)) → Cmd A (SessionType.Select Si) -- select branch i dynamically
-- TODO: schöner umsetzen, dass k > 0 sein muss
| CHOICE (k : Nat) (h : 0 < k) {Si : Fin k → SessionType} : ((i : Fin k) → Cmd A (Si i)) → Cmd A (SessionType.Choice Si) -- bietet alle Branches an, andere Seite wählt

-/
