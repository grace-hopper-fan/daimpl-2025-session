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
  choice : Fin 2
deriving Repr

def CustomerState.ToString := fun (state : CustomerState) =>
  let choiceStr := if state.choice == ⟨0, by omega⟩ then "withdraw" else "deposit"
  s!"CustomerState(pin: {state.pin}, desiredAmount: {state.desiredAmount}, cash: {state.cash}, choice: {choiceStr})"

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
  cash := 0,
  -- Customer selects the desired operation (0: withdraw, 1: deposit)
  choice := ⟨0, by omega⟩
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
      | ⟨0, _⟩ => Select (fun (j : Fin 2) =>
        match j with
        | ⟨0, _⟩ => Send MsgType.int (
          Recv MsgType.int Eps
        )
        | ⟨1, _⟩ => Send MsgType.int Eps
      )
      | ⟨1, _⟩ => Eps
    )
  )
) := Cmd.SEND (
  fun customerState =>
    dbg_trace s!"[Customer] Sending PIN: {customerState.pin}"
    (customerState, customerState.pin)
  ) (Cmd.CHOICE 2 (by decide) (fun (i : Fin 2) =>
    match i with
    | ⟨0, _⟩ =>  -- correct pin branch
      (Cmd.DSELECT
        (fun customerState =>
          let index : Fin 2 := customerState.choice
          (customerState, index)
        ) (fun j =>
          match j with
          | ⟨0, _⟩ =>  -- withdrawal branch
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
          | ⟨1, _⟩ =>  -- deposit branch
            (Cmd.SEND (
              fun customerState =>
                dbg_trace s!"[Customer] Sending deposit amount: {customerState.desiredAmount}"
                (customerState, customerState.desiredAmount)
            ) (Cmd.CLOSE))
        )
      )
    | ⟨1, _⟩ =>  -- wrong pin branch
      dbg_trace s!"[Customer] Wrong PIN entered {CustomerState.ToString customerState}"
      Cmd.CLOSE
  )
)

def atm : Cmd (ATMState) (
  Recv MsgType.int (
    Select (fun (i : Fin 2) =>
      match i with
      | ⟨0, _⟩ => Choice (fun (j : Fin 2) =>
        match j with
        | ⟨0, _⟩ => Recv MsgType.int (
          Send MsgType.int Eps -- Withdrawal
        )
        | ⟨1, _⟩ => Recv MsgType.int Eps -- Deposit
      )
      | ⟨1, _⟩ => Eps -- cancel because of wrong pin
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
      (Cmd.CHOICE 2 (by decide) (fun (j : Fin 2) =>
        match j with
        | ⟨0, _⟩ =>  -- withdrawal branch
          (Cmd.RECV (
            fun input atmState =>
              let amountRequested : Int := input
              let amountToDispense : Int := if amountRequested > atmState.balance then
                0
              else
                input
              dbg_trace s!"[ATM] Received requested amount: {amountRequested}, dispensing: {amountToDispense}"
              ({ atmState with requestedAmount := amountToDispense })
          ) (Cmd.SEND (
            fun atmState =>
              dbg_trace s!"[ATM] Sending withdrawal amount: {atmState.requestedAmount}"
              let newBalance := atmState.balance - atmState.requestedAmount
              ({atmState with balance := newBalance}, atmState.requestedAmount)
          ) (Cmd.CLOSE)))
        | ⟨1, _⟩ =>  -- deposit branch
          (Cmd.RECV (
            fun input atmState =>
              let amountRequested : Int := input
              dbg_trace s!"[ATM] Received deposit amount: {amountRequested}"
              let newBalance := atmState.balance + amountRequested
              ({ atmState with balance := newBalance })
          ) (Cmd.CLOSE))
        )
      )
    | ⟨1, _⟩ =>  -- wrong pin branch
      dbg_trace s!"[ATM] Wrong PIN entered {ATMState.ToString atmState}"
      Cmd.CLOSE
  )
)

end ATMExample
