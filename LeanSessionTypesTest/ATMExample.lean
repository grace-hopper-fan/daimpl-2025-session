import LeanSessionTypes.BasicTypes
<<<<<<< HEAD
import LeanSessionTypes.Interpreter

def customer : Cmd


def
=======

open SessionType

/- An example of an ATM interaction using session types
The customer first sends their pin.
The ATM then checks, and responds either with a success or failure message.
If the pin was correct, the customer sends the desired withdrawal amount.
The ATM checks if the amount is available, and either responds with the amount or a failure message.
Finally, both sides close the communication
-/

namespace ATMExample

-- TODO use customType

structure CustomerState where
  pin : Int
  desiredAmount : Int
  cash : Int

structure ATMState where
  validPin : Int
  balance : Int
  pinAttempts : Int

def customerState : CustomerState := {
  pin := 1234,
  desiredAmount := 50,
  cash := 0
}

def atmState : ATMState := {
  validPin := 1234,
  balance := 100,
  pinAttempts := 0
}

def customer : Cmd (CustomerState) (
  Send MsgType.int (
    Send MsgType.int (
      Recv MsgType.int Eps))) :=
  Cmd.SEND (
    fun _ => (customerState, customerState.pin)
  ) (Cmd.SEND (
    fun _ => (customerState, customerState.desiredAmount)
  ) (Cmd.RECV (
    fun input customerState =>
      let amountReceived := input
      let newCash := amountReceived
      (customerState)
  ) (Cmd.CLOSE)))

/-
def atm : Cmd (ATMState) (
  Recv MsgType.int (
    Recv MsgType.int (
      Send MsgType.int Eps))
) :=
  Cmd.RECV (
    fun input atmState =>
      let pinReceived := input
      atmState
  ) (Cmd.RECV (
    fun input _ =>
      let amountRequested := input
      atmState
  ) (Cmd.SEND (
    fun _ => (atmState, atmState.balance)
  (Cmd.CLOSE))))
-/

end ATMExample
>>>>>>> main
