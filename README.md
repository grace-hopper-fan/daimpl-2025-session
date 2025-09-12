# LeaST - A Lean Session Types Library
SoSe 2025 DAIMPL Project on Session Types in Lean

## Getting Started

### Installation and Usage
All you need is a running installation of Lean 4. For more on this, see [the offical Lean installation guide](https://lean-lang.org/install/).<br>
Then you may add `import LeaST` to your file and now you are ready to start!

### Building the Project
To build the project, you can use `lake build` in the main project folder.

### Running the Tests
The tests can be run using `lake exe test`.<br>
If only selected tests should be executed, those can be passed as command line arguments like:
```bash
# Execute the negation and addition examples
lake exe test negation addition
```
For further reference, see the Examples section below.

### Session Type Overview
| SessionType Keyword   | Function  | Command Equivalent | 
|-----------------------|-----------|---------------------------|
| Send                  | Sending a message. It can be retrieved by the given function using the application state. | SEND   |
| Recv                  | Receiving a message. It can be stored in the application state via the given function. | RECV             |
| Eps                   | End of the session.   | CLOSE |
| Select                | Selection of an offered branch. | (D)SELECT    |
| Choice                | Offering of the possible branches.    | CHOICE |
| Mu                    | Corresponds to a loop construct.  |   Client-side: <br>- UNROLL (for all but the last iteration) <br>- LOOP (for the last iteration) <br> Server-side: <br>- LOOP |
| Var i                  | Ends the current loop iteration (i = 0) and may initiate a recursive ascent (i ≥ 1).  | CONTINUE i |

For example usages, please see the Examples section below.

## Background Information & Implementation Details
This project provides a library for communication protocols using SessionTypes in Lean. The structure is based on the implementation from Peter Thiemann in Agda ([see the corresponding paper](https://dl.acm.org/doi/pdf/10.1145/3607854)), which serves as main reference. <br>
The recursion part of the implementation is partially based on the corresponding [artifact](https://github.com/peterthiemann/wsession/blob/main/src/ST-recursive.lagda) of the paper, since we encountered some issues with the implementation described in the paper (see explanation below).<br>
However, this implementation does not include all of the features described in the paper, it only includes (non-)branching and recursive binary session types.

### Predefined User Functions and Symbols
- `generateDual`: Generates the dual SessionType for a given SessionType, for definition & examples see [Duality.lean](LeaST/Duality.lean).
- `runBothParallelIfDual`: Takes a channel implementation, a command definition, a client and server implementation, as well as their respective application states.
    It checks if the SessionTypes of client and server are dual, and if so, runs both implementations in parallel.
    If they are not dual, an error message is printed and the execution is aborted.
    For definition & examples see [Utils.lean](LeaST_Test/Utils.lean).
- `eps0`: A concrete instance of a `SessionType.Eps 0`, which must be used when defining the SessionType inside the command definition, since the recursion parameter `n` cannot be inferred otherwise. When the SessionType is defined outside of the command definition as a `SessionType 0`, `Eps` can be used directly.
We used `eps0` in most of the examples.
See [ATMExample.lean](LeaST_Test/ATMExample.lean) for an example of using `Eps` directly.

### Codewalk
While we tried to keep the structure of the implementation as close to the paper as possible, some parts differ from the original description and are explained in the following.

#### Remarks on the Implementation of the Basic Types ([BasicTypes.lean](LeaST/BasicTypes.lean))
- The Agda types `Session` and `Cmd` from Chapter 2.1 are implemented as `SessionType` and `Cmd`.
- `MsgType.denoteMsgType` implements the mapping from `MsgType` to Lean types, as described in Chapter 2.1.
It corresponds to the `⟦_⟧` mapping from the paper.
- The `‘` operator, used to define the variable binding, is implemented as the `Var` constructor of `SessionType`.
- `getNumberOfBranches` is a helper function that extracts the number of branches for a `CHOICE/SELECT` construct out of the function that maps the branch label to the corresponding SessionType.
The function is used for example in the `checkDual` function to ensure that potentially dual `CHOICE/SELECT` constructs have the same number of branches.
- `DSELECT` implements the dynamic branching construct from Chapter 3.
- We had to add an additional parameter to the `CHOICE` constructor, namely a proof `h : 0 < k`, to ensure that the number of branches is always greater than `0`.
- The `CONTINUE` constructor differs slightly from the one in the paper, as we had to use `n+1` instead of `n` there. For further explanations see the Section "Remarks on the Implementation of the Recursion" below.

#### Remarks on the Implementation of the Channel API ([ChannelAPI.lean](LeaST/ChannelAPI.lean))
The `ChannelAPI` structure defines the interface that any channel implementation must provide to be used with the interpreter.
To stay closer to the paper, we did not use Lean's built-in `IO` functions for sending and receiving messages, but defined our own interface.
The main problem with the built-in channels of Lean is that they are not polymorphic, i.e., they can only send and receive values of a fixed type.
This would make it impossible to implement a session type that can send and receive different types of messages, therefore, we definied a channel per type which are chosen as needed.

#### Remarks on the Implementation of the Interpreter ([Interpreter.lean](LeaST/Interpreter.lean))
- The interpreter implements the `exec` function described in Chapter 2.2.
- In the `CHOICE` case we had to add an extra proof when constructing the branch label of type `Fin k`. It is ensured by definition of `(D)SELECT` that the received integer is in the range `[0, k-1]`, but Lean cannot infer this automatically.
- The implementation of `CONTINUE` differs completely from Section 4.3 from the paper for the reasons explained in the next section.

#### Remarks on the Implementation of the Recursion ([RecursionDefinitions.lean](LeaST/Recursion/RecursionDefinitions.lean))
- The `CmdStack` definition:
```haskell
def CmdStack (n : Nat) (A : Type) : Type :=
  (i : Fin (n)) → Σ S : SessionType i.opposite, Cmd A i.opposite S
```
is the Lean equivalent of the Agda definition from Section 4.3.
We omitted the `toN()` function from the paper, since Lean can automatically convert the `Fin n` type to `Nat` when needed.
The definition of `CmdCont` can be found in the same file.
- As mentioned before, the `CONTINUE` implementation differs from the paper.
This comes from the way `CmdStack` and its `pop` method are defined in the paper, this turns into a mismatch when implementing `CONTINUE` as described in Section 4.3.
After contacting Peter Thiemann, the author of the original paper (Thank you Peter!), 
we ensured that `CONTINUE i` is meant to pop `i + 1` elements from the stack. But since, according to the paper, `CONTINUE i` calls `pop` with the same `i`, this would mean that `pop` must remove `i + 1` elements from the given stack as well.
Let the input stack be a `CmdStack (4 + 1) A` and `i` be `Fin (4 + 1) = 3`, then the returned stack must be a `CmdStack (1 + 1) A`, since `1` is the opposite of `3` within a `Fin 5`. But this would be a contradiction, as then only `i` elements were popped.<br>
Therefore, we changed the definition of `CONTINUE`.
With the new definition the implementation from the paper would not have been sound.
So we adapted the implementation from the [artifact](https://github.com/peterthiemann/wsession/blob/main/src/ST-recursive.lagda) of the paper (see path `wsession > src > ST-recursive.lagda` lines `281-283`).
- For a better overview, the implementations of the single stack operations were outsourced in [CmdStackPush.lean](LeaST/Recursion/CmdStackPush.lean), [CmdStackPop1.lean](LeaST/Recursion/CmdStackPop1.lean), and [CmdStackPop.lean](LeaST/Recursion/CmdStackPop.lean).
- Adapting the helper functions `restart`, `restart'` and `exec'` we ended up with possibly non-terminating functions `exec'` and `restart'`.
This is because it is possible to write non-terminating session type programs using recursion.
The soundness of the implementation is not affected by that, as it is still not possible to write programs that do not adhere to their defined session type.
Furthermore, the duality of recursive session types is still proofable in finite time, even though the concrete implementation might be non-terminating.<br>
In Lean there is no such pragma as `{-# TERMINATING #-}` in Agda, therefore, we used the `partial` keyword to tell Lean that the termination of the function cannot be proven because the function might be in fact non-terminating.
- For debugging purposes, we added some print statements in the `exec'` function to track the current state of the stack in between different push and pop operations. We also implemented a StackTest in [StackTest.lean](LeaST_Test/StackTest.lean) to test the stack operations in isolation.

## Examples
We implemented some simple examples to demonstrate the usage of the library.
These can be found in the [LeaST_Test](LeaST_Test) folder.
The Examples can be run using the test driver, as described in the previous section.

In general all of the examples use either a `MyStruct` or directly an `Int` as type for the application state.
The application state allways acts as a container for the data that is used by the client or server for reading and writing.
So technically, the application state can be any type, as long as the functions for sending and receving handle it correctly.

### Overview of the Examples
| Example Name | `lake exe test` | File |
|--------------|---------| ------------------|
| Negation Example | `negation` | [NegationExample.lean](LeaST_Test/NegationExample.lean) |
| Addition Example | `addition` | [AdditionExample.lean](LeaST_Test/AdditionExample.lean) |
| Static Branching Example (Option 0) | `staticBranching` | [StaticBranchingExample.lean](LeaST_Test/StaticBranchingExample.lean) |
| Static Branching Example (Option 1) | `staticBranchingOpt1` | [StaticBranchingExample.lean](LeaST_Test/StaticBranchingExample.lean) |
| Dynamic Branching Example | `dynamicBranching` | [DynamicBranchingExample.lean](LeaST_Test/DynamicBranchingExample.lean) |
| Custom Type Example | `customtype` | [CustomTypeExample.lean](LeaST_Test/CustomTypeExample.lean) |
| Recursion Example | `recursion` | [RecursionExample.lean](LeaST_Test/RecursionExample.lean) |
| Multilevel Recursion Example | `multilevelRecursion` | [MultilevelRecursionExample.lean](LeaST_Test/MultilevelRecursionExample.lean) |
| Infinite Recursion Example | `infiniteRecursion` | [RecursionExample.lean](LeaST_Test/RecursionExample.lean) |
| Typical Errors | `typicalErrors` | [TypicalErrors.lean](LeaST_Test/TypicalErrors.lean) |
| ATM Example | `atm` | [ATMExample.lean](LeaST_Test/ATMExample.lean) |

### Negation Example ([NegationExample.lean](LeaST_Test/NegationExample.lean))
The `negationClient` sends an integer to the `negationServer`, which negates it and sends it back.<br>
There are two versions of this example, one using a single integer as application state, and one using a struct containing a list of integers.
The latter is used by the branching examples, which need a more complex application state to choose between different branches and, therefore, between different example implementations.

### Addition Example ([AdditionExample.lean](LeaST_Test/AdditionExample.lean))
The `additionClient` sends two integers to the `additionServer`, which adds them up and sends the result back.<br>
The application states of client and server are both of type `MyStruct`, but only the `intSection` field of the struct is used, since the SessionType is only defiened for sending and receiving integers.

### Static Branching Example ([StaticBranchingExample.lean](LeaST_Test/StaticBranchingExample.lean))
This example demonstrates the usage of static branching in session types. The branching is static, since it is known at compile time which branch is taken.
There are two clients implemented, `arithmeticClientOpt0` and `arithmeticClientOpt1`, which both use the same server, `staticArithmeticServer`.
`aithmeticClientOpt0` chooses the first branch and then runs the addition protocol with the server.
`arithmeticClientOpt1` chooses the second branch and runs the division protocol (see below) with the server.

### Dynamic Branching Example ([DynamicBranchingExample.lean](LeaST_Test/DynamicBranchingExample.lean))
This example demonstrates the usage of dynamic branching in session types. The branching is dynamic, since it is not known at compile time which branch is taken.
The `arithmeticClient` chooses between three branches based on its application state.
In the first branch, it runs the addition protocol, in the second branch, it runs the division protocol, and in the third branch, it runs the negation protocol with the `dynamicArithmeticServer`.

### Custom Type Example ([CustomTypeExample.lean](LeaST_Test/CustomTypeExample.lean))
This example demonstrates the usage of a custom type as message type in session types.
It is defined in [BasicTypes.lean](LeaST/BasicTypes.lean), with multiple fields with different data types.

### Recursion Example ([RecursionExample.lean](LeaST_Test/RecursionExample.lean))
These examples demonstrate the usage of recursive session types.

The first example implements the example from the paper (Section 4).
The names of clients and servers match the descriptions given in the paper.
The only exception is the `addupCommandDual` in our implementation, which implements the dual of the `addupCommand` from the paper, but was omitted there for brevity.

The main actors in the example are the `runningSumClient` and the `runningSumCommand`.
Both start with an initial application state (single integer) of `0`.
The main protocol is a loop where the client decides in every iteration whether to send another integer to the server or to terminate the protocol.
If the server receives an integer, it adds it to its application state and sends the new sum back to the client.
The client just ignores the result and starts the next iteration of the loop.
The concrete implementation of the protocol realizes three iterations of the loop, where the client sends integers `17`, `4` and then decides to terminate the protocol.

The second example shows a non-terminating recursion.
It is not executed with the normal test cases via `lake exe test` but has to be explicitly called with `lake exe test infiniteRecursion`, as it does not terminate of course.

### Multilevel Recursion Example ([MultilevelRecursionExample.lean](LeaST_Test/MultilevelRecursionExample.lean))
This example demonstrates the usage of multilevel recursive session types.
Concretely, it implements two nested loops, where the inner loops runs a simple `post` protocol, where the client sends an integer to the server.
In the implementation, the inner loop runs two iterations of the protocol, sending `1` and `2` to the server, before terminating the inner loop and starting the next iteration of the outer loop.
In the second iteration of the outer loop, the inner loop runs again two iterations of the `post` protocol, but this time sending `3` and `4` to the server, before terminating the inner loop and then the outer loop as well.

### ATM Example
As a running example, the implementation of a simple ATM protocol can be found in [ATMExample.lean](LeaST_Test/ATMExample.lean).<br>
This implements a basic interaction between a customer (client) and an ATM (server).<br>
It uses recursion to allow the customer to perform multiple transactions in a single session.

The customer first sends a request to authenticate by sending a message containing their PIN.
Based on this, the ATM can either reject the customer, which terminates the protocol, or accept it, and continue with the transaction.
Then the customer can choose to withdraw cash, deposit money, or finish his session.
- If they choose to withdraw cash, they need to send the amount to the ATM which responds with the dispended cash, if the customer has sufficient balance, or zero if not.
- If they choose to deposit money, they need to send the amount to the ATM which simply adds it to their balance.
- To logout, the customer can simply close the session.

Once they have finished one transaction, they can choose to perform another transaction or logout.

The example also contains `customerState` and `atmState` structures, which hold the current application state of the customer and the ATM, respectively.
The `customerState` contains the PIN, the current cash on hand, and the desired amount for depositing and withdrawing.
The `atmState` contains the valid PIN for the ATM, the current balance of the customer, and the requested amount for the current transaction, as well as the received PIN from the customer.

The session types of the customer and the ATM, respectively, are split up for better readability and maintainability.
This is done by refactoring the withdrawal and deposit logic into separate functions, which are then used in the full session type definitions.
The same is done for the actual implementations of these session types, which again are modular.


## Common Errors
Some examples of common errors can be found in [TypicalErrors.lean](LeaST/TypicalErrors.lean).

1. SessionTypes are not dual<br>

    The following examples all use the same client, which itself is a correctly implemented program.
    Its counterpart, the server programs, however, show some errors which one might encounter when defining session type programs disregarding duality.

    1. Operation of server and client do not match<br>
        Instead of sending the final result to the client, the server in this case also expects to receive the last message of the session.<br>
        This behavior would lead to a deadlock, so it must be declined by the duality checker before trying to evaluate the implementation of the commands.
     
    2. MsgType mismatch between server and client<br>
        Here, the server expects to receive a `MsgType.Float`, while the client sends a `MsgType.Int`.
        This error is also detected by the duality checker.

    3. Number of branches mismatch between server and client<br>
        To guarantee duality of two session type programms it must be ensured that every possible paths the program can take are dual to each other. That means that if one program has a `SELECT/CHOICE` command with `k` branches, the other program must have a corresponding `CHOICE/SELECT` command with the same number of branches. This is not the case in this example and therefore detected by the duality checker.

2. Session type definition does not fit to its implementation<br>

    These two examples show errors be displayed directly to the user in the editor when implementing the commands, as they do not fit to the defined session type.

    1. Branch is missing in the implementation<br>
        Here, the session type defines a `CHOICE` between two branches, but the implementation only has a single branch defined.

    2. Operations of the implementation do not fit to the defined session type<br>
        The second program shows a case where the session type is defined to send a `MsgType.Int`, but the implementation has a `RECV` command instead.
