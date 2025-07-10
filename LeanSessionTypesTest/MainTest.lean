import LeanSessionTypesTest.Utils
import LeanSessionTypesTest.NegationExample
import LeanSessionTypesTest.AdditionExample
import LeanSessionTypesTest.StaticBranchingExample
import LeanSessionTypesTest.DynamicBranchingExample


/--
-- Appplication states for the tests
-/
private def appStateNegationClient : ApplicationState Int :=  mkApplicationState Int [
  ("valueX", 5),
]

private def appStateAdditionClient : ApplicationState Int := mkApplicationState Int [
  ("valueX", 5),
  ("valueY", 10),
]

private def appStateStaticBranchingClient : ApplicationState Int :=
  mkApplicationState Int [
    ("valueX", 42),
    ("valueY", 7),
    ("valueZ", 3)
  ]

-- Exemplary application state for the client
private def appStateDynamicBranchingClient : ApplicationState Int :=
  mkApplicationState Int [
    ("valueX", 187),
    ("valueY", 187),
    ("valueZ", 3),
    ("selectOption", 1)
  ]


/--
Demonstrates different session type protocols:
- Negation (sends number, receives negation)
- Addition (sends two numbers, receives sum)
- Static Branching (two fixed protocol options)
- Dynamic Branching (protocol chosen at runtime)
-/
def main (args: List String) : IO Unit := do
  if args.contains "negation" then
    IO.println " ----- Starting NegationExample. -----"
    Utils.runBothParallel (NegationExample.negationServer (A := Utils.appStateDefault)) (NegationExample.negationClient (A := appStateNegationClient))
    IO.println " ----- NegationExample completed. ----- \n"

  else if args.contains "addition" then
    IO.println " ----- Starting AdditionExample. -----"
    Utils.runBothParallel (AdditionExample.additionServer (A := Utils.appStateDefault)) (AdditionExample.additionClient (A := appStateAdditionClient))
    IO.println " ----- AdditionExample completed. ----- \n"

  else if args.contains "static" then
    IO.println " ----- Starting StaticBranchingExample. -----"
    Utils.runBothParallel (StaticBranchingExample.staticArithmeticServer (A := Utils.appStateDefault)) (StaticBranchingExample.arithmeticClientOpt0 (A := appStateStaticBranchingClient))
    Utils.runBothParallel (StaticBranchingExample.staticArithmeticServer (A := Utils.appStateDefault)) (StaticBranchingExample.arithmeticClientOpt1 (A := appStateNegationClient))
    IO.println " ----- StaticBranchingExample completed. ----- \n"

  else
    IO.println " ----- Starting DynamicBranchingExample. -----"
    Utils.runBothParallel (DynamicBranchingExample.dynamicArithmeticServer (A := Utils.appStateDefault)) (DynamicBranchingExample.arithmeticClient (A := appStateDynamicBranchingClient))
    IO.println " ----- DynamicArithmeticServer completed. -----\n"

  IO.println " ----- All tests completed. -----"
