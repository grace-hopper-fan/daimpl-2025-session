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
inductive SessionType where
| Send   : MsgType → SessionType → SessionType
| Recv   : MsgType → SessionType → SessionType
| Eps    : SessionType
| Select  : {k : Nat} → (Fin k → SessionType) → SessionType
| Choice  : {k : Nat} → (Fin k → SessionType) → SessionType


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
inductive Cmd (A: Type): SessionType → Type where
| CLOSE : Cmd A SessionType.Eps
| SEND {T: MsgType} {S : SessionType} : (A → (A × T.denoteMsgType)) → Cmd A S → Cmd A (SessionType.Send T S)
| RECV {T: MsgType} {S : SessionType} : (T.denoteMsgType → A → A) → Cmd A S → Cmd A (SessionType.Recv T S)
-- Branching constructs
| SELECT {k : Nat} {Si : Fin k → SessionType} : (i : Fin k) → Cmd A (Si i) → Cmd A (SessionType.Select Si)
| DSELECT {k : Nat} {Si : Fin k → SessionType} : (getl: A → A × Fin k) → ((i : Fin k) → Cmd A (Si i)) → Cmd A (SessionType.Select Si)
| CHOICE (k : Nat) (h : 0 < k) {Si : Fin k → SessionType} : ((i : Fin k) → Cmd A (Si i)) → Cmd A (SessionType.Choice Si)
