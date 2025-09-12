import LeaST.BasicTypes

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

/--
Application state of the customer.

It contains:
- `pin`: The pin code the customer wants to use
- `desiredAmount`: The amount the customer wants to withdraw or deposit
- `cash`: The amount of cash the customer has
- `choice`: The customer's choice of operation (withdraw or deposit)
-/
structure CustomerState where
  pin : Int
  desiredAmount : Int
  cash : Int
deriving Repr


/--
Instance to convert `CustomerState` to a string representation for debugging purposes.
-/
instance : ToString CustomerState where
  toString state :=
    s!"CustomerState(pin: {state.pin}, desiredAmount: {state.desiredAmount}, cash: {state.cash}"


/--
Application state for the ATM.

It contains:
- `validPin`: The valid pin code for the ATM
- `balance`: The current balance of the customer on his account
- `requestedAmount`: The amount requested by the customer
- `receivedPin`: The pin code received from the customer
-/
structure ATMState where
  validPin : Int
  balance : Int
  requestedAmount : Int
  receivedPin : Int


/--
Instance to convert `ATMState` to a string representation for debugging purposes.
-/
instance : ToString ATMState where
  toString state :=
    s!"ATMState(validPin: {state.validPin}, balance: {state.balance}, requestedAmount: {state.requestedAmount}, receivedPin: {state.receivedPin})"


/--
Concrete initialisation of the customer state.

To change the behaviour of this example, modify the initial values of the customer state.

- `pin`: Changing this will lead the ATM to either accept or reject the customer's request.
- `desiredAmount`: Changing this will change the amount that the customer will receive in the case of a withdrawal.
- `cash`: Temporary cash amount the customer has
- `choice`: Set to `0` for withdrawal or `1` for deposit.
-/
def customerState : CustomerState := {
  pin := 1234,
  desiredAmount := 30,
  cash := 0,
}


/--
Concrete initialisation of the ATM state.

To change the behaviour of this example, modify the initial values of the ATM state.

- `validPin`: Changing this will lead the ATM to either accept or reject the customer's request.
- `balance`: Changing this will change the amount that the customer will receive in the case of a withdrawal.
- `requestedAmount`: Temporary variable to store the amount requested by the customer between messages.
- `receivedPin`: Temporary variable to store the pin received from the customer between messages.
-/
def atmState : ATMState := {
  validPin := 1234,
  balance := 100,
  requestedAmount := 0,
  receivedPin := 0
}


/--
Example of a customer interaction with the ATM.

The customer first sends his pin. They then wait for the ATM to accept his request.
If it is accepted, the customer sends the desired action (withdraw or deposit).
If they choose to withdraw, they send the amount to withdraw, and wait for the ATM to respond with the amount dispensed.
Then, the session is closed.
In the case of a deposit, they send the amount to deposit, and the session is closed.
-/
def customerSessionType : SessionType 0 :=
  Mu (
    Send MsgType.int ( -- Send PIN
      Choice (fun (i : Fin 2) => -- Wait for atm to accept or reject
        match i with
        | ⟨0, _⟩ => Mu (
            Select (fun (j : Fin 3) => -- Select withdraw or deposit
            match j with
            | ⟨0, _⟩ => Send MsgType.int (
              Recv MsgType.int (Var 1) -- Withdrawal
            )
            | ⟨1, _⟩ => Send MsgType.int (Var 1) -- Deposit
            | ⟨2, _⟩ => Var 0 -- customer cancels
          )
        )
        | ⟨1, _⟩ => Eps -- Pin wrong
      )
    )
  )

/--
Session Type for customer withdrawal.
-/
def customerWithdrawal : SessionType 2 := (
  Send MsgType.int (
    Recv MsgType.int (
      Var 1
    ) -- Withdrawal
  )
)

/--
Implementation of the customer withdrawal session.
-/
def customerWithdrawalImpl : Cmd CustomerState 2 customerWithdrawal := (
  Cmd.SEND (
    fun customerState =>
      dbg_trace s!"[Customer] Sending withdrawal amount: {customerState.desiredAmount}"
      (customerState, customerState.desiredAmount)
  ) (Cmd.RECV (
    fun input customerState =>
      let amountReceived : Int := input
      let newCash := amountReceived + customerState.cash
      dbg_trace s!"[Customer] Got {amountReceived}"
      ({ customerState with cash := newCash })
  ) (Cmd.CONTINUE 1)))

/-
Session Type for customer deposit.
-/
def customerDeposit : SessionType 2 := (
  Send MsgType.int (
    Var 1
  ) -- Deposit
)

/--
Implementation of the customer deposit session.
-/
def customerDepositImpl : Cmd CustomerState 2 customerDeposit := (
  Cmd.SEND (
    fun customerState =>
      dbg_trace s!"[Customer] Sending deposit amount: {customerState.desiredAmount}"
      (customerState, customerState.desiredAmount)
  ) (Cmd.CONTINUE 1)
)

/--
Session Type for customer interaction.
-/
def customer : Cmd CustomerState 0 customerSessionType :=
  Cmd.UNROLL (
    Cmd.SEND (
    fun customerState =>
      dbg_trace s!"[Customer] Sending PIN: {customerState.pin}"
      (customerState, customerState.pin)
    ) (Cmd.CHOICE 2 (by decide) (fun (i : Fin 2) =>
      match i with
      | ⟨0, _⟩ =>  -- correct pin branch
        Cmd.UNROLL (
          (Cmd.SELECT 0 customerWithdrawalImpl))
          (Cmd.UNROLL (Cmd.SELECT 1 customerDepositImpl)
          (Cmd.LOOP (
            (Cmd.SELECT 2 (Cmd.CONTINUE 0))
          )
        )
      )
      | ⟨1, _⟩ =>  -- wrong pin branch
        dbg_trace s!"[Customer] Wrong PIN entered"
        Cmd.CLOSE
      )
    )
  )
  (Cmd.LOOP (
    Cmd.SEND (
    fun customerState =>
      let wrongPin := customerState.pin + 1
      dbg_trace s!"[Customer] Sending PIN: {wrongPin}"
      (customerState, wrongPin)
    ) (Cmd.CHOICE 2 (by decide) (fun (i : Fin 2) =>
      match i with
      | ⟨0, _⟩ =>  -- correct pin branch
        (Cmd.LOOP (
          (Cmd.SELECT 0 customerWithdrawalImpl)
        )
      )
      | ⟨1, _⟩ =>  -- wrong pin branch
        dbg_trace s!"[Customer] Wrong PIN entered"
        Cmd.CLOSE
    )
    )
  )
)


/--
Example of an ATM interaction.

The ATM first receives a PIN. If it is invalid, the session is closed.
Otherwise the ATM checks the requested action (withdraw or deposit).
For a withdrawal, it checks if the requested amount is available.
It either returns the amount or 0, if the balance is insufficient.
For a deposit, it simply adds the amount to the balance.
-/
def atmSessionType: SessionType 0 :=
  Mu (
    Recv MsgType.int ( -- Receive PIN
      Select (fun (i : Fin 2) => -- Accept or reject pin
        match i with
        | ⟨0, _⟩ => Mu (
          Choice (fun (j : Fin 3) => -- Wait for customer to choose withdraw or deposit
          match j with
          | ⟨0, _⟩ => Recv MsgType.int (
            Send MsgType.int (Var 1) -- Withdrawal
          )
          | ⟨1, _⟩ => Recv MsgType.int (Var 1) -- Deposit
          | ⟨2, _⟩ => Var 0 -- cancel because customer said so
          )
        )
        | ⟨1, _⟩ => Eps -- cancel because of wrong pin
      )
    )
  )

/--
Session Type for ATM withdrawal.
-/
def atmWithdrawal : SessionType 2 := (
  Recv MsgType.int (
    Send MsgType.int (
      Var 1
    ) -- Withdrawal
  )
)

/--
Implementation of the ATM withdrawal session.
-/
def atmWithdrawalImpl : Cmd ATMState 2 atmWithdrawal :=
  Cmd.RECV (
    fun input atmState =>
      let amountRequested : Int := input
      dbg_trace s!"[ATM] Received withdrawal amount: {amountRequested}"
      ({ atmState with requestedAmount := amountRequested })
  ) (Cmd.SEND (
    fun atmState =>
      let amountToSend := atmState.requestedAmount
      let actualAmountToSend := if atmState.balance >= amountToSend then amountToSend else 0
      let newBalance := atmState.balance - actualAmountToSend
      dbg_trace s!"[ATM] Sending withdrawal amount: {actualAmountToSend}"
      ({ atmState with balance := newBalance }, actualAmountToSend)
  ) (Cmd.CONTINUE 1))

/--
Session Type for ATM deposit.
-/
def atmDeposit : SessionType 2 := (
  Recv MsgType.int (
    Var 1
  ) -- Deposit
)

/--
Implementation of the ATM deposit session.
-/
def atmDepositImpl : Cmd ATMState 2 atmDeposit :=
  Cmd.RECV (
    fun input atmState =>
      let amountRequested : Int := input
      dbg_trace s!"[ATM] Received deposit amount: {amountRequested}"
      let newBalance := atmState.balance + amountRequested
      ({ atmState with balance := newBalance })
  ) (Cmd.CONTINUE 1)

/--
Full ATM session implementation.
-/
def atm : Cmd ATMState 0 atmSessionType :=
  Cmd.LOOP (
    Cmd.RECV (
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
      | ⟨0, _⟩ => Cmd.LOOP (
        (Cmd.CHOICE 3 (by decide) (fun (j : Fin 3) =>
          match j with
          | ⟨0, _⟩ => atmWithdrawalImpl
          | ⟨1, _⟩ => atmDepositImpl
          | ⟨2, _⟩ => (
            dbg_trace s!"[ATM] Cancelling session"
            Cmd.CONTINUE 0
          )
        ))
      )
      | ⟨1, _⟩ =>  -- wrong pin branch
        dbg_trace s!"[ATM] Wrong PIN entered"
        Cmd.CLOSE
    )
  )
)

#eval atmSessionType
#eval customerSessionType

end ATMExample
