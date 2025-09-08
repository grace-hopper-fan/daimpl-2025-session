import LeanSessionTypes.ChannelAPI
import LeanSessionTypesTest.Utils
import LeanSessionTypesTest.NegationExample
import LeanSessionTypesTest.AdditionExample
import LeanSessionTypesTest.StaticBranchingExample
import LeanSessionTypesTest.DynamicBranchingExample
import LeanSessionTypesTest.CustomTypeExample
import LeanSessionTypesTest.ATMExample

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
All test cases that can be executed
-/
def allTests : List Test :=
  [ {
      name := "negation",
      action := Utils.runBothParallel LeanChannel NegationExample.negationServer NegationExample.negationClient NegationExample.appStateNegationServer NegationExample.appStateNegationClient
    },
    {
      name := "addition",
      action := Utils.runBothParallel LeanChannel AdditionExample.additionServer AdditionExample.additionClient AdditionExample.appStateAdditionServer AdditionExample.appStateAdditionClient
    },
    {
      name := "staticBranching",
      action := Utils.runBothParallel LeanChannel StaticBranchingExample.staticArithmeticServer StaticBranchingExample.arithmeticClientOpt0 StaticBranchingExample.appStateStaticBranchingServer StaticBranchingExample.appStateStaticBranchingClient
    },
    {
      name := "staticBranchingOpt1",
      action := Utils.runBothParallel LeanChannel StaticBranchingExample.staticArithmeticServer StaticBranchingExample.arithmeticClientOpt1 StaticBranchingExample.appStateStaticBranchingServer StaticBranchingExample.appStateStaticBranchingClient
    },
    {
      name := "dynamicBranching",
      action := Utils.runBothParallel LeanChannel DynamicBranchingExample.dynamicArithmeticServer DynamicBranchingExample.arithmeticClient DynamicBranchingExample.appStateDynamicBranchingServer DynamicBranchingExample.appStateDynamicBranchingClient
    },
    {
      name := "customtype",
      action := Utils.runBothParallel LeanChannel CustomTypeExample.customServer CustomTypeExample.customClient CustomTypeExample.appStateCustomTypeServer CustomTypeExample.appStateCustomTypeClient
    }
    /-
    {
      name := "atm",
      action := Utils.runBothParallel LeanChannel ATMExample.atm ATMExample.customer ATMExample.atmState ATMExample.customerState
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
