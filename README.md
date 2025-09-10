# daimpl-2025-session
SoSe 2025 Daimpl Project on Session Types in Lean

## Introduction
This project provides a library for communication protocols using SessionTypes in Lean. The structure is based on the implementation provided by Peter Thiemann in Agda, [see the corresponding paper](https://dl.acm.org/doi/pdf/10.1145/3607854) and is the reference for all the chapters mentioned in the following.
The recursion part of the implementation is based on the corresponding [artifact](https://github.com/peterthiemann/wsession/blob/main/src/ST-recursive.lagda), which is sound in contrast to the one proposed in the mentioned paper.
However, this implementation does not include all of the features described in the paper, it only includes branching and recursive binary session types.

### Codewalk
- The Agda types `Session` and `Cmd` from Chapter 2.1 are implemented as `SessionType` and `Cmd` in file [BasicTypes.lean](LeanSessionTypes/BasicTypes.lean).
- The interpreter described in Chapter 2.2 is realized in the [Interpreter.lean](LeanSessionTypes/Interpreter.lean) file.
- The definitions of `CmdStack` and `CmdCont` from section 4.3 required for implementing recursion are contained in file [RecursionDefinitions.lean](LeanSessionTypes/Recursion/RecursionDefinitions.lean).
    For a better overview, the individual implementations of the stack operations can be found in the corresponding files [CmdStackPush.lean](LeanSessionTypes/Recursion/CmdStackPush.lean), [CmdStackPop1.lean](LeanSessionTypes/Recursion/CmdStackPop1.lean), and [CmdStackPop1.lean](LeanSessionTypes/Recursion/CmdStackPop.lean).
- Tests and Examples can be found in the [test driver](LeanSessionTypesTest).

## Getting Started

### Installation
All you need is a running installation of Lean 4. For more on this, see [the offical Lean installation guide](https://lean-lang.org/install/).

### Building the project
To build the project, you can use `lake build` in the main project folder.

### Running the tests
The tests can be run using `lake exe test`.
If only selected tests should be executed, those can passed as command line arguments like 
```bash
# Execute the negation and addition examples
lake exe test negation addition
```

## ATM Example
As a running example, the implementation of a simple ATM protocol can be found in file [ATMExample.lean](LeanSessionTypesTest/ATMExample.lean).
This implements a basic interaction between a customer (client) and an ATM (server).
The customer first sends a request to authenticate by sending a message containing their PIN.
Based on this, the ATM can either reject the customer, which terminates the protocol, or accept it, and continue with the transaction.
Then the customer can choose to withdraw cash, or deposit money. After that choice, they send their desired amount. For a withdrawal, the ATM checks if the account has sufficient funds before dispensing cash.

## Common Errors
Some examples of common errors can be found in file [TypicalErrors.lean](LeanSessionTypes/TypicalErrors.lean).

1. SessionTypes are not dual
    The following examples all use the same client, which itself is a correctly implemented program.
    Its counterpart, the server programs, however, show some of errors which one might encounter, when definig session type programs without taking care of duality.

    1. Commands of server and client do not match
        This example is a variation of the addition example, but instead of sending the final result to the client, the server expects to recieve the last message as well.
        This behavior would obviously lead to a deadlock, so it must be declined by the duality checks before trying to evaluate the implementation of the commands.
     
    2. Type mismatch between Server and Client

    3. Number of branches mismatch between Server and Client
        To guarantee duality of two session type programms it must be ensured that both have the same commands declared.

2. Implementation of the SessionType does not fit to its definition



## Notes
- die nicht List Version der Tests wird immer einzeln ausgeführt, die List Version dann im Branching Example