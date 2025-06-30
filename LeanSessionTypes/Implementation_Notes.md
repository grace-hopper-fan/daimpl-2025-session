## BasicTypes.lean

## ChannelAPI.lean

### inductive SessionType
Das mussten wir von MsgType ... auf (Int → MsgType) ändern wegen dem Fehler, den wir auf Discord besprochen haben
````lean
| Send   : (Int → MsgType) → SessionType → SessionType
````
### inductive Cmd
So würde es theoretisch 1:1 dem Paper entsprechen, damit hat aber der Aufruf von primSend beispielsweise im exec in ````Interpreter.lean```` nicht funktioniert
````lean
| SEND {T : MsgType} {S : SessionType} : (A → (A × MsgTypeDenote T)) → Cmd A S → Cmd A (SessionType.Send T S)
| RECV {T : MsgType} {S : SessionType} : (MsgTypeDenote T → A → A) → Cmd A S → Cmd A (SessionType.Recv T S)
````

### SELECT Konstruktor in Cmd Definition
in Agda:
````agda
SELECT : ∀ {S𝑖} → (i : Fin k) → Cmd A (S𝑖 i) → Cmd A (⊕′ S𝑖)
````

**Syntax-Aufschlüsselung:**
- `∀ {S𝑖}` = impliziter Parameter, automatisch von Agda abgeleitet
  - `S𝑖` ist eine Funktion vom Typ `Fin k → SessionType` (mappt Branch-Indices zu SessionTypes)
- `(i : Fin k)` = expliziter Parameter, der gewählte Branch-Index
  - `Fin k` = endliche Menge {0, 1, 2, ..., k-1}
- `Cmd A (S𝑖 i)` = Input-Kommando für den spezifischen Branch `i`
  - `S𝑖 i` wendet die Branch-Funktion auf Index `i` an
- `Cmd A (⊕′ S𝑖)` = Return-Typ, Kommando für das gesamte External-Choice-Protokoll

**Semantik:** "Um ein SELECT-Kommando zu erstellen, gib mir einen Branch-Index `i` und ein Kommando für genau diesen Branch. Ich gebe dir ein Kommando zurück, das mit dem gesamten External-Choice-Protokoll arbeitet."

**Lean-Entsprechung:**
````lean
SELECT {k : Nat} {Si : Fin k → SessionType} : (i : Fin k) → Cmd A (Si i) → Cmd A (SessionType.Choice Si)
````
Der `∀` Operator aus Agda entspricht der Pfeil-Syntax `→` in Lean. Implizite Parameter `{S𝑖}` werden in Lean als `{Si : Fin k → SessionType}` geschrieben.


## Duality.lean

## Examples.lean

## Interpreter.lean

### exec Case CHOICE
````lean
| (@CHOICE _ k _ continuation) => do
````
Das `@` Symbol erlaubt es, auf alle Parameter eines Konstruktors zuzugreifen, einschließlich der normalerweise impliziten Parameter

- @CHOICE : expliziter Zugriff auf alle Parameter des Konstruktors
- _ : der erste implizite Parameter (ApplicationState typ)
- k : der zweite implizite Parameter (Anzahl der Branches)
- _ : der dritte implizite Parameter (Si : Fin k → SessionType)
- continuation : der explizite Parameter

## OneShotChannel.lean

## SessionMonad.lean


