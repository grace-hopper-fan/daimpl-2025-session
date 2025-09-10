/-!
  Defines the basic types for communication required by session types
-/


/--
`MsgType` describes the possible types of messages that can be exchanged in a session type
-/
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



/--
Provides a `ToString` instance for `MsgType`, allowing message types to be converted to human-readable strings for debugging and output.
-/
instance : ToString MsgType where
  toString
    | MsgType.int        => "int"
    | MsgType.bool       => "bool"
    | MsgType.string     => "string"
    | MsgType.float      => "float"
    | MsgType.customType => "customType"


/--
`CustomType` is an example structure used as a custom message type in session type protocols.
It contains an integer, a boolean, and a string field.
-/
structure CustomType where
  a : Int
  b : Bool
  c : String


/--
Provides a `ToString` instance for `CustomType`, allowing values of this structure to be converted to a readable string for debugging and output.
-/
instance : ToString CustomType where
  toString ct := s!"CustomType(a: {ct.a}, b: {ct.b}, c: {ct.c})"


/--
`denoteMsgType` maps a `MsgType` to its corresponding Lean type.

The supported types are:
- `int`: `Int`
- `bool`: `Bool`
- `string`: `String`
- `float`: `Float`
- `customType`: A custom structure `CustomType` to demonstrate extensibility.
This allows session types to be parameterized by concrete message types for type-safe communication.
-/
def MsgType.denoteMsgType : MsgType → Type
| MsgType.int  => Int
| MsgType.bool => Bool
| MsgType.string => String
| MsgType.float => Float
| MsgType.customType => CustomType


/--
  Definition of a session type.

  This project implements the basic session type constructs:
  - Send: send a message of a given type and continue with another session type
  - Recv: receive a message of a given type and continue with another session type
  - Eps: end of communication
  - Select: select one of k branches to continue the session
  - Choice: offer k branches to the other party
-/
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


/--
Cmd is used to describe a program for a session type.

The Command can be run by the interpreter and uses a local application state `A` to store values.

Each command corresponds to one session type.
- `Cmd.CLOSE`: Closes the session
- `Cmd.SEND getMsgFromState nextCommand`: Sends the value returned by `getMsgFromState` and continues with `nextCommand`
- `Cmd.RECV putMsgToState nextCommand`: Receives a value and handles it with `putMsgToState`, then continues with `nextCommand`
- `Cmd.SELECT i nextCommand`: Statically selects branch `i` and continues with `nextCommand`
- `Cmd.DSELECT getLabel nextCommand`: Dynamically selects the branch that is returned from `getLabel`, then continues with `nextCommand`
- `Cmd.CHOICE (i : Fin k) nextCommand`: Executes the branch `i` that is chosen via a `Cmd.SELECT`/`Cmd.DSELECT` on the other side
-/

inductive Cmd (A: Type): Nat → SessionType n → Type where -- A is an ApplicationState
| CLOSE : Cmd A n SessionType.Eps
| SEND {T: MsgType} {S : SessionType n} : (A → (A × T.denoteMsgType)) → Cmd A n S → Cmd A n (SessionType.Send T S)  -- nimmt den application state, extrahiert den  Nachrichtenwert (modifiziert ggf) und schickt das über einen Channel
| RECV {T: MsgType} {S : SessionType n} : (T.denoteMsgType → A → A) → Cmd A n S → Cmd A n (SessionType.Recv T S) -- empfängt Nachricht, speichert Wert in ApplicationState und gibt den neuen ApplicationState zurück
-- Branching constructs

| SELECT {k : Nat} {Si : Fin k → SessionType n} : (i : Fin k) → Cmd A n (Si i) → Cmd A n (SessionType.Select Si) -- wählt Branch i und führt entsprechendes Kommando aus
| DSELECT {k : Nat} {Si : Fin k → SessionType n} : (getl: A → A × Fin k) → ((i : Fin k) → Cmd A n (Si i)) → Cmd A n (SessionType.Select Si) -- select branch i dynamically
-- TODO: schöner umsetzen, dass k > 0 sein muss
| CHOICE (k : Nat) (h : 0 < k) {Si : Fin k → SessionType n} : ((i : Fin k) → Cmd A n (Si i)) → Cmd A n (SessionType.Choice Si) -- bietet alle Branches an, andere Seite wählt
| LOOP {S : SessionType n.succ} : Cmd A (Nat.succ n) S → Cmd A n (SessionType.Mu S) -- führt ein Kommando solange aus, bis der Client schließt
| CONTINUE {n: Nat} : (i : Fin (n+1)) → Cmd A (n+1) (SessionType.Var i) -- laut Paper eigentlich Fin(n) und Cmd A n, aber wir glauben Fin(n+1) wegen {n = suc n}
| UNROLL {n: Nat} {S: SessionType n.succ} : Cmd A (Nat.succ n) S → Cmd A n (SessionType.Mu S) → Cmd A n (SessionType.Mu S)
