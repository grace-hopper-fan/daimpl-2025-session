import LeanSessionTypesTest.Utils
import LeanSessionTypesTest.NegationExample
import LeanSessionTypesTest.AdditionExample
import LeanSessionTypesTest.StaticBranchingExample
import LeanSessionTypesTest.DynamicBranchingExample

/--
# Test
Can be used to define new test cases
`name`: The name of the test
`action`: The function that is called for a test
-/
structure Test where
  name : String
  action : IO Unit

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
All test cases that can be executed
-/
def allTests : List Test :=
  [ {
      name := "negation",
      action := Utils.runBothParallel (NegationExample.negationServer (A := Utils.appStateDefault)) (NegationExample.negationClient (A := appStateNegationClient))
    },
    {
      name := "addition",
      action := Utils.runBothParallel (AdditionExample.additionServer (A := Utils.appStateDefault)) (AdditionExample.additionClient (A := appStateAdditionClient))
    },
    {
      name := "static_branching",
      action := do
        Utils.runBothParallel (StaticBranchingExample.staticArithmeticServer (A := Utils.appStateDefault)) (StaticBranchingExample.arithmeticClientOpt0 (A := appStateStaticBranchingClient))
        Utils.runBothParallel (StaticBranchingExample.staticArithmeticServer (A := Utils.appStateDefault)) (StaticBranchingExample.arithmeticClientOpt1 (A := appStateNegationClient))
    },
    {
      name := "dynamic_branching",
      action := Utils.runBothParallel (DynamicBranchingExample.dynamicArithmeticServer (A := Utils.appStateDefault)) (DynamicBranchingExample.arithmeticClient (A := appStateDynamicBranchingClient))
    }
  ]

/--
Demonstrates different session type protocols:
- Negation (sends number, receives negation)
- Addition (sends two numbers, receives sum)
- Static Branching (two fixed protocol options)
- Dynamic Branching (protocol chosen at runtime)
-/
def main (args: List String) : IO Unit := do
  let testCases :=
    if args.isEmpty then
      allTests
    else
      allTests.filter (fun t => args.contains t.name)

  for t in testCases do
    IO.println "—————————————————————"
    IO.println s!"Running {t.name}"
    t.action

  IO.println "—————————————————————"
  IO.println "Execution completed."
