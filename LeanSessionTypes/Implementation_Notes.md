## BasicTypes.lean

### Probleme bei der Umsetzung der Rekursion
```lean
| Mu     : SessionType (suc n) → SessionType n
```
Ist nicht erlaubt, denn man darf in einem Konstruktor nicht erwarten, dass die Indizes sich rückwärts verändern, denn das verletzt das sogenannte positivity check und die konsistente Indexierung.

Irgendwie haben wir es im Meeting gelöst, ich weiß aber nicht mehr genau wie, außer dass da jetzt 
```lean
| Mu {n}     : SessionType (Nat.succ n) → SessionType n
```
steht.

Wenn wir den Cmd so definieren,
```lean
| LOOP : Cmd n A S → Cmd n A (SessionType.Mu S)
```
dann meckert er mit `argument S has type SessionType n : Type but is expected to have type SessionType n.succ : Type`, das ist ja schonmal gut.

Die Commands können wir scheinbar nicht so wie im Paper umsetzen. Wenn wir nämlich
```lean
inductive Cmd (n : Nat) (A: Type): SessionType n → Type where -- A is an ApplicationState
...
| LOOP : Cmd (Nat.succ n) A S → Cmd n A (SessionType.Mu S) -- führt ein Kommando solange aus, bis der Client schließt
```
machen, dann kommt `inductive datatype parameter mismatch n.succ expected nLean 4` und das konnte ich nicht lösen.

Ich habe stattdessen jetzt Cmd als ``indexed inductive`` deklariert (also mit ``Cmd : Nat → Type`` statt ``Cmd (n : Nat) : Type``).
Dadurch kann man ``n`` nun flexibel in den Konstruktoren variieren.

Das `runBothParallel` musste entsprechend der neuen SessionType Definition mit dem `n` von
```lean
def runBothParallel (cmd1 : Cmd A1 S1) (cmd2 : Cmd A2 S2) (state1: A1) (state2: A2): IO Unit := do
```
zu
```lean
def runBothParallel {n1 n2 : Nat} {A1 A2 : Type} {S1 : SessionType n1} {S2 : SessionType n2}
  (cmd1 : Cmd A1 n1 S1) (cmd2 : Cmd A2 n2 S2) (state1: A1) (state2: A2): IO Unit := do
```
geändert werden.

`NegationExample` musste auch angepasst werden von
```lean
def negationClient : Cmd (ApplicationState Int) (Send INT (Recv INT Eps)) :=
```
zu
```lean
def St : SessionType 3 := Send INT (Recv INT Eps)
def negationClient : Cmd (ApplicationState Int) 3 S :=
```
Mit
```lean
def negationClient : Cmd (ApplicationState Int) 3 (Send INT (Recv INT Eps)) :=
```
hat es nicht geklappt, weil Lean so nicht sicherstellen kann, dass `Send INT (Recv INT Eps)` wirklich vom Typ SessionType 3 ist.

#### AddUp Command Beispiel
Agda/Haskell mit $:
```lean
addup-command cmd = RECV (λ x a → x + a) $ SEND (λ a → ⟨ a , a ⟩) $ cmd
```

Äquivalent mit Klammern:
```lean
addup-command cmd = RECV (λ x a → x + a) (SEND (λ a → ⟨ a , a ⟩) (cmd))
```

Verschiedene Zwischenstände
```lean
def addupCommand {n : Nat} {S : SessionType n} : Cmd (ApplicationState Int) n S → Cmd (ApplicationState Int) n (unaryp n S) :=
def addupCommand {n : Nat} {S : SessionType n} (cmd : Cmd (ApplicationState Int) n S) : Cmd (ApplicationState Int) n (unaryp n S) :=

```

```lean
def runningSumCommand : Cmd (ApplicationState Int) 0 manyUnaryp :=
  LOOP (
    CHOICE 2 (by decide) (fun i =>
      match i with
      | ⟨0, _⟩ => addupCommand (CONTINUE 0)
      | ⟨1, _⟩ => CLOSE
    )
  )
```

#### Lösungsidee: Implementiere `instantiate` (Substitution)
1. `lift` : hebt de Bruijn-Variablen um 1 Stufe an (für Mu).
2. `subst` : ersetzt eine Variable (z. B. var 0) durch einen gegebenen Typ.


### Push Funktion von CMD Stack
Die push Operation ist schwierig, weil:

- Typ-Level Index-Verschiebung: Alle SessionType-Variablen müssen um 1 erhöht werden
- Command Lifting: Alle Commands müssen an die neue Rekursionstiefe angepasst werden
- Opposite Mapping: Die opposite Funktion muss konsistent mit der neuen Indexierung sein

## ChannelAPI.lean

### Problem mit den generischen Channels
Wie in Simons Nachricht vom 04.08. sind wir jetzt wieder davon weg, den `Channel` generisch vom Typen A zu machen.
Die Idee war gewesen, statt `A` einfach `Type` zu erwarten und dann im `LeanChannel` ein Tupel aus einem `Int` Channel und einem `Bool` Channel zu haben und je nach Eingabe auf die Typen `Int` oder `Bool` zu matchen. 
Da ein Pattern Matching in Lean auf Built-In Inductive-Typen nicht möglich zu sein scheint und er in dem Fall dann `Int` als vom Typ `A✝` erkannt hat ☹ , haben wir jetzt einen neuen Typen `MyType` erstellt. Das ist quasi das Selbe, wie wir es in der alten Version von `MsgType` auch schon hatten, damit scheint es aber wenigstens zu funktionieren, zumindest für das `primSend`. Beim `primRecv` müssen wir jetzt aber irgendwie rausfinden, auf welchem der beiden Channels wir empfangen sollen. Die Info, welcher Typ gesendet wird, müsste dem Empfänger ja durch den SessionType eigentlich bekannt sein, allerdings kriegen wir die im Interpreter nicht extrahiert, weil wir die `message`, die wir zum Beispiel im `SEND` Case beim Pattern Matching aus `getMsgFromState` bekommen, aus dem selben Grund wie oben nicht auf die primitven Typen `Int` oder `Bool` Pattern matchen können. Theoretisch könnten wir dieser `exec` Methode im Interpreter jetzt noch einen weiteren Parameter hinzufügen, um das zu umgehen indem wir den Typen explizit mitgeben, dann weichen wir aber noch mehr vom Paper ab.
Wir würden vorschlagen, doch mit der Version weiterzumachen, die wir vor dem Meeting hatten, welche im `MsgType` selbst noch den Wert speichert und nicht nur den Typen. Die liegt aktuell noch auf dem Main Branch, falls du dir das nochmal anschauen willst.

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

### Das CHOICE Pattern Matching Problem
Nach der Änderung mit dem Application Stat als Type hat diese Lösung nicht mehr funktioniert
```lean
| (@CHOICE _ _ k _ continuation) => do -- continuation maps
  let labelNat := (denoteMsgType (← primRecv channel)).natAbs
  if h : labelNat < k then
    let label : Fin k := ⟨labelNat, h⟩
    exec (continuation label) applicationState channel
  else
    throw (IO.userError s!"Invalid branch index: {labelNat} >= {k}")
```
Er wollte generell diesen `@`-Modus nicht mehr. Das ist schlecht, weil wir sonst keinen Zugriff auf `k` haben.
Eine Implementierung wie im Paper (Seite 7) würde so aussehen
```lean
| (CHOICE cont) => do
    let labelNat := primRecv channel
    exec (cont labelNat) applicationState channel
```
, da meckert er aber logischerweise, dass `labelNat` nicht vom Typ `Fin k` ist.
Da `@` ja nicht funktioniert, müssen wir also irgendwie `k` lernen.
Deshalb haben wir `k` zum expliziten Parameter gemacht, also`| CHOICE {k : Nat}` zu `| CHOICE (k : Nat)` geändert.
Es sah dann so aus, aber da brauchte es für den Default Fall noch einen Beweis, dass `0<k` gilt.

#### Info
- Fin k repräsentiert die Zahlen {0, 1, ..., k-1}
- Nat sind die Zahlen {0, 1, 2, ...}
  
#### Betrachtete Lösungen

1. **Explizite Beweis-Anforderung**
```lean
| CHOICE (k : Nat) (h : k > 0) {Si : Fin k → SessionType} : 
    ((i : Fin k) → Cmd A (Si i)) → Cmd A (SessionType.Choice Si)
```
**Problem:** Benutzer müssten explizite Beweise (z.B. `by decide`) beim Verwenden von CHOICE angeben
- das ist aber doof für den User, deshalb wollen wir das anders garantieren

2. **Verwendung von k+1 in der Typdefinition**
```lean
| CHOICE (k : Nat) {Si : Fin (k+1) → SessionType} : 
    ((i : Fin (k+1)) → Cmd A (Si i)) → Cmd A (SessionType.Choice Si)
```
**Vorteile:**
- Garantiert strukturell k+1 > 0
- Keine expliziten Beweise vom Benutzer nötig
- Standardfall (0) ist immer gültig

#### Finale Implementierung
```lean
| (CHOICE k cont) => do
    let msg ← primRecv channel
    let num := match msg with
      | MsgType.INT n => n.natAbs
      | _ => 0

    let label : Fin (k+1) := if h : num < k+1 then
      ⟨num, h⟩        -- Laufzeit-Beweis wenn num < k+1
    else
      ⟨0, by simp⟩   -- Compile-Zeit-Beweis dass 0 < k+1
```

#### Beweis-Handhabung
1. **Laufzeit-Beweise**:
   - `h : num < k+1` wird während der Ausführung generiert
   - Wird verwendet, wenn die empfangene Zahl gültig ist

2. **Compile-Zeit-Beweise**:
   - `by simp` beweist 0 < k+1 automatisch
   - Funktioniert, weil k ein Nat (≥ 0) ist, daher ist k+1 > 0
   - Kein manueller Beweis nötig durch strukturelle Garantie

3. **Typsicherheit**:
   - `Fin (k+1)` garantiert gültige Indizes
   - Standardfall ist immer gültig
   - Keine Laufzeitfehler durch ungültige Indizes möglich

Im Endeffekt muss der Nutzer jetzt bei der Verwendung von `CHOICE` zusätzlich noch die Anzahl Branches mit angeben.

#### Edit:
Es ist aufgefallen, dass der Nutzer jetzt immer `#Branches - 1` hätte schreiben müssen, was sehr kontraintuitiv ist, z.B.
````lean
  CHOICE 2 (by decide) (fun (i : Fin 2) =>
    match i with
    | ⟨0, _⟩   => AdditionExample.additionServer
    | ⟨1, _⟩   => NegationExample.negationServer
  )
````
Wir hatten noch keine Idee, wie man das schöner requiren kann, deshalb jetzt doch erstmal so:
````lean
| CHOICE {k : Nat} (h : 0 < k) {Si : Fin k → SessionType} : ((i : Fin k) → Cmd A (Si i)) → Cmd A (SessionType.Choice Si) -- bietet alle Branches an, andere Seite wählt
````
Das kann wie folgt verwendet werden:
```lean
CHOICE 2 (by decide) (fun (i : Fin 2) =>
```
