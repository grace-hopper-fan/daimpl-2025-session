import LeanSessionTypes.ChannelAPI
import LeanSessionTypesTest.Utils
import LeanSessionTypesTest.NegationExample
import LeanSessionTypesTest.AdditionExample
import LeanSessionTypesTest.StaticBranchingExample
import LeanSessionTypesTest.DynamicBranchingExample
import LeanSessionTypesTest.RecursionExample
import LeanSessionTypesTest.CustomTypeExample
import LeanSessionTypesTest.ATMExample
import LeanSessionTypes.Recursion.RecursionDefinitions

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

--private def cmdStackNegation : CmdStack 1 Int := fun i => ⟨SessionType.Eps, Cmd.CLOSE⟩

def allTests : List Test :=
  [ {
      name := "negation",
      action := Utils.runBothParallel
        LeanChannel -- channel between client and server
        NegationExample.negationServer -- Implementation of the server
        NegationExample.negationClient -- Implementation of the client
        defaultCmdStack -- initial command stack for the server
        defaultCmdStack -- initial command stack for the client
        NegationExample.appStateNegationServer -- application state for the server
        NegationExample.appStateNegationClient -- application state for the client
    },
    {
      name := "addition",
      action := Utils.runBothParallel
        LeanChannel
        AdditionExample.additionServer
        AdditionExample.additionClient
        defaultCmdStack
        defaultCmdStack
        AdditionExample.appStateAdditionServer
        AdditionExample.appStateAdditionClient
    },
    /-{
      name := "recursion",
      action := Utils.runBothParallel
        (RecursionExample.addupCommand (CONTINUE (0 : Fin 1))) RecursionExample.runningSumCommand
        cmdStackRecursionClient
        cmdStackRecursionServer appStateAdditionClient appStateAdditionClient
    },-/
    /-{
      name := "staticBranching",
      action := Utils.runBothParallel
        LeanChannel
        StaticBranchingExample.staticArithmeticServer
        StaticBranchingExample.arithmeticClientOpt0
        defaultCmdStack
        defaultCmdStack
        StaticBranchingExample.appStateStaticBranchingServer
        StaticBranchingExample.appStateStaticBranchingClient
    },
    {
      name := "staticBranchingOpt1",
      action := Utils.runBothParallel
        LeanChannel
        StaticBranchingExample.staticArithmeticServer
        StaticBranchingExample.arithmeticClientOpt1
        defaultCmdStack
        defaultCmdStack
        StaticBranchingExample.appStateStaticBranchingServer
        StaticBranchingExample.appStateStaticBranchingClient
    },
    {
      name := "dynamicBranching",
      action := Utils.runBothParallel
        LeanChannel
        DynamicBranchingExample.dynamicArithmeticServer
        DynamicBranchingExample.arithmeticClient
        defaultCmdStack
        defaultCmdStack
        DynamicBranchingExample.appStateDynamicBranchingServer
        DynamicBranchingExample.appStateDynamicBranchingClient
    },
    {
      name := "customtype",
      action := Utils.runBothParallel
        LeanChannel CustomTypeExample.customServer
        CustomTypeExample.customClient
        defaultCmdStack
        defaultCmdStack
        CustomTypeExample.appStateCustomTypeServer
        CustomTypeExample.appStateCustomTypeClient
    },-/
    {
      name := "recursion"
      action := Utils.runBothParallel
        LeanChannel
        RecursionExample.runningSumCommand
        RecursionExample.runningSumClient
        defaultCmdStack
        defaultCmdStack
        RecursionExample.appStateRecursionServer
        RecursionExample.appStateRecursionClient
    },
    /-{
      name := "atm",
      action := Utils.runBothParallel LeanChannel ATMExample.atm ATMExample.customer ATMExample.atmState ATMExample.customerState
    }
    -/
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
