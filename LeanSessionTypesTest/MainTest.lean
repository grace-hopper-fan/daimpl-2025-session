import LeanSessionTypes.ChannelAPI
import LeanSessionTypesTest.Utils
import LeanSessionTypesTest.NegationExample
import LeanSessionTypesTest.AdditionExample
import LeanSessionTypesTest.StaticBranchingExample
import LeanSessionTypesTest.DynamicBranchingExample
import LeanSessionTypesTest.RecursionExample
import LeanSessionTypesTest.CustomTypeExample
import LeanSessionTypesTest.ATMExample
import LeanSessionTypesTest.TypicalErrors
import LeanSessionTypes.Recursion.RecursionDefinitions

/--
Structure representing a test case.
`name`: The name of the test
`action`: The function that is called for a test
-/
structure Test where
  name : String
  action : IO Unit


/--
List of the test cases.

To add a new test case, simply append a new entry to the `allTests` list with the appropriate `name` and `action`.
The `action` should be a function that executes the test case, e.g. a call to `Utils.runBothParallelIfDual` with the appropriate parameters.
-/

--private def cmdStackNegation : CmdStack 1 Int := fun i => ⟨SessionType.Eps, Cmd.CLOSE⟩

def allTests : List Test :=
  [ {
      name := "negation",
      action := Utils.runBothParallelIfDual
        LeanChannel                             -- channel between client and server
        NegationExample.negationServer          -- Implementation of the server
        NegationExample.negationClient          -- Implementation of the client
        NegationExample.appStateNegationServer  -- application state for the server
        NegationExample.appStateNegationClient  -- application state for the client
    },
    {
      name := "addition",
      action := Utils.runBothParallelIfDual
        LeanChannel
        AdditionExample.additionServer
        AdditionExample.additionClient
        AdditionExample.appStateAdditionServer
        AdditionExample.appStateAdditionClient
    },
    {
      name := "staticBranching",
      action := Utils.runBothParallelIfDual
        LeanChannel
        StaticBranchingExample.staticArithmeticServer
        StaticBranchingExample.arithmeticClientOpt0
        StaticBranchingExample.appStateStaticBranchingServer
        StaticBranchingExample.appStateStaticBranchingClient
    },
    {
      name := "staticBranchingOpt1",
      action := Utils.runBothParallelIfDual
        LeanChannel
        StaticBranchingExample.staticArithmeticServer
        StaticBranchingExample.arithmeticClientOpt1
        StaticBranchingExample.appStateStaticBranchingServer
        StaticBranchingExample.appStateStaticBranchingClient
    },
    {
      name := "dynamicBranching",
      action := Utils.runBothParallelIfDual
        LeanChannel
        DynamicBranchingExample.dynamicArithmeticServer
        DynamicBranchingExample.arithmeticClient
        DynamicBranchingExample.appStateDynamicBranchingServer
        DynamicBranchingExample.appStateDynamicBranchingClient
    },
    {
      name := "customtype",
      action := Utils.runBothParallelIfDual
        LeanChannel
        CustomTypeExample.customServer
        CustomTypeExample.customClient
        CustomTypeExample.appStateCustomTypeServer
        CustomTypeExample.appStateCustomTypeClient
    },
        {
      name := "recursion",
      action := Utils.runBothParallelIfDual
        LeanChannel
        RecursionExample.runningSumCommand
        RecursionExample.runningSumClient
        RecursionExample.appStateRecursionServer
        RecursionExample.appStateRecursionClient
    },
            {
      name := "infiniteRecursion",
      action := Utils.runBothParallelIfDual
        LeanChannel
        RecursionExample.runningSumCommand
        RecursionExample.infiniteRunningSumClient
        RecursionExample.appStateRecursionServer
        RecursionExample.appStateRecursionClient
    },
    {
      name := "typicalErrors"
      action := Utils.runBothParallelIfDual
        LeanChannel
        TypicalErrors.notDualServer
        TypicalErrors.notDualClient
        TypicalErrors.appStateNotDualServer
        TypicalErrors.appStateNotDualClient
    }/-,
    {
      name := "atm",
      action := Utils.runBothParallelIfDual
        LeanChannel
        ATMExample.atm
        ATMExample.customer
        ATMExample.atmState
        ATMExample.customerState
    }
    -/
  ]


def asciiBanner : String :=
  "\u001b[92m" ++
  "\n" ++
  " /$$                            /$$$$$$  /$$$$$$$$\n" ++
  "| $$                           /$$__  $$|__  $$__/\n" ++
  "| $$        /$$$$$$   /$$$$$$ | $$  \\__/   | $$   \n" ++
  "| $$       /$$__  $$ |____  $$|  $$$$$$    | $$   \n" ++
  "| $$      | $$$$$$$$  /$$$$$$$ \\____  $$   | $$   \n" ++
  "| $$      | $$_____/ /$$__  $$ /$$  \\ $$   | $$   \n" ++
  "| $$$$$$$$|  $$$$$$$|  $$$$$$$|  $$$$$$/   | $$   \n" ++
  "|________/ \\_______/ \\_______/ \\______/    |__/   \n" ++
  "                                                  \n" ++
  "          A Lean Session Types Library            \n" ++
  "                                                  \n" ++
  "\u001b[0m"

/--
Demonstrates different session type protocols:
- Negation (sends number, receives negation)
- Addition (sends two numbers, receives sum)
- Static Branching (two fixed protocol options)
- Dynamic Branching (protocol chosen at runtime)
-/
def main (args: List String) : IO Unit := do
  IO.println asciiBanner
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
