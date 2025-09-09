import LeanSessionTypes.BasicTypes

open SessionType

/- An example of an ATM interaction using session types
The customer first sends their pin.
The ATM then checks, and responds either with a success or failure message.
If the pin was correct, the customer can choose if he wants to withdraw or deposit money
If they choose to deposit, the customer sends the deposit amount.
The ATM then adds this amount to their balance.
If the customer wants to withdraw money, the customer sends the withdrawal amount.
The ATM then checks if the amount is available, and either responds with the amount or a failure message.
Finally, both sides close the communication
-/

namespace ATMExample

structure CustomerState where
  pin : Int
  desiredAmount : Int
  cash : Int
deriving Repr

def CustomerState.ToString := fun (state : CustomerState) =>
  s!"CustomerState(pin: {state.pin}, desiredAmount: {state.desiredAmount}, cash: {state.cash})"

structure ATMState where
  validPin : Int
  balance : Int
  requestedAmount : Int
  receivedPin : Int

def ATMState.ToString := fun (state : ATMState) =>
  s!"ATMState(validPin: {state.validPin}, balance: {state.balance}, requestedAmount: {state.requestedAmount}, receivedPin: {state.receivedPin})"

def customerState : CustomerState := {
  pin := 1234,
  desiredAmount := 30,
  cash := 0
}

def atmState : ATMState := {
  validPin := 1234,
  balance := 100,
  requestedAmount := 0,
  receivedPin := 0
}

def customer : Cmd (CustomerState) (
  Send MsgType.int (
    Choice (fun (i : Fin 2) =>
      match i with
      | ⟨0, _⟩   => Send MsgType.int (Recv MsgType.int Eps)
      | ⟨1, _⟩   => Eps
    )
  )
) := Cmd.SEND (
  fun customerState =>
    dbg_trace s!"[Customer] Sending PIN: {customerState.pin}"
    (customerState, customerState.pin)
  ) (Cmd.CHOICE 2 (by decide) (fun (i : Fin 2) =>
    match i with
    | ⟨0, _⟩ =>  -- correct pin branch
      (Cmd.SEND (
        fun customerState =>
          dbg_trace s!"[Customer] Sending withdrawal amount: {customerState.desiredAmount}"
          (customerState, customerState.desiredAmount)
      ) (Cmd.RECV (
        fun input customerState =>
          let amountReceived : Int := input
          let newCash := amountReceived + customerState.cash
          dbg_trace s!"[Customer] Got {amountReceived}"
          ({ customerState with cash := newCash })
      ) (Cmd.CLOSE)))
    | ⟨1, _⟩ =>  -- wrong pin branch
      dbg_trace s!"[Customer] Wrong PIN entered {CustomerState.ToString customerState}"
      Cmd.CLOSE
  )
)


def atm : Cmd (ATMState) (
  Recv MsgType.int (
    Select (fun (i : Fin 2) =>
      match i with
      | ⟨0, _⟩   => Recv MsgType.int (Send MsgType.int Eps)  -- success branch
      | ⟨1, _⟩   => Eps -- cancel because of wrong pin
    )
  )
) := Cmd.RECV (
  fun input atmState =>
    let pinReceived : Int := input
    dbg_trace s!"[ATM] Received PIN: {pinReceived}"
    ({ atmState with receivedPin := pinReceived })
) (Cmd.DSELECT
  (fun atmState =>
    let selection := atmState.receivedPin
    let index : Fin 2 := if selection == atmState.validPin then
      dbg_trace s!"[ATM] PIN correct"
      ⟨0, by omega⟩
    else
      dbg_trace s!"[ATM] PIN incorrect"
      ⟨1, by omega⟩
    (atmState, index)
  )
  (fun i =>
    match i with
    | ⟨0, _⟩ =>  -- correct pin branch
      (Cmd.RECV (
      fun input atmState =>
        let amountRequested : Int := input
        dbg_trace s!"[ATM] Received withdrawal amount: {amountRequested}"
        ({ atmState with requestedAmount := amountRequested })
      ) (Cmd.SEND (
        fun atmState =>
          let newBalance := atmState.balance - atmState.requestedAmount
          dbg_trace s!"[ATM] Dispensing amount: {atmState.requestedAmount}, new balance: {newBalance}"
          ({ atmState with balance := newBalance }, atmState.requestedAmount)
      ) (Cmd.CLOSE)))
    | ⟨1, _⟩ =>  -- wrong pin branch
      dbg_trace s!"[ATM] Wrong PIN entered {ATMState.ToString atmState}"
      Cmd.CLOSE
  )
)

end ATMExample
