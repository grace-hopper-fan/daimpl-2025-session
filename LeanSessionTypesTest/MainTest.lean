import LeanSessionTypesTest.Utils
--import LeanSessionTypesTest.NegationExample
--import LeanSessionTypesTest.AdditionExample
--import LeanSessionTypesTest.StaticBranchingExample
--import LeanSessionTypesTest.DynamicBranchingExample
import LeanSessionTypesTest.RecursionExample

open SessionType
open MsgType
open Cmd

/--
# Test
Can be used to define new test cases
`name`: The name of the test
`action`: The function that is called for a test
-/
structure Test where
  name : String
  action : IO Unit

/-- CmdStacks für die Tests -/
private def cmdStackRecursionClient : CmdStack 0 (ApplicationState Int) := CmdStack
private def cmdStackRecursionServer : CmdStack 0 (ApplicationState Int) := CmdStack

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
  [ /-{
      name := "negation",
      action := Utils.runBothParallel NegationExample.negationServer NegationExample.negationClient Utils.appStateDefault appStateNegationClient
    },
    {
      name := "addition",
      action := Utils.runBothParallel AdditionExample.additionServer AdditionExample.additionClient appStateAdditionClient appStateAdditionClient
    },-/
    {
      name := "recursion",
      action := Utils.runBothParallel (RecursionExample.addupCommand (CONTINUE (0 : Fin 1))) RecursionExample.runningSumCommand cmdStackRecursionClient cmdStackRecursionServer appStateAdditionClient appStateAdditionClient
    }
    /- {
      name := "staticBranching",
      action := Utils.runBothParallel StaticBranchingExample.staticArithmeticServer StaticBranchingExample.arithmeticClientOpt0 appStateStaticBranchingClient appStateStaticBranchingClient
    },
    {
      name := "staticBranchingOpt1",
      action := Utils.runBothParallel StaticBranchingExample.staticArithmeticServer StaticBranchingExample.arithmeticClientOpt1 appStateStaticBranchingClient appStateStaticBranchingClient
    },
    {
      name := "dynamicBranching",
      action := Utils.runBothParallel DynamicBranchingExample.dynamicArithmeticServer DynamicBranchingExample.arithmeticClient appStateDynamicBranchingClient appStateDynamicBranchingClient
    }-/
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
