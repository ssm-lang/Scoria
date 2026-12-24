# Testing the SSM EDSL Compiler

Our testing stack relies on the following external tools:

- Cabal, for managing test suites and providing the CLI for running tests.
- Hspec, for managing tests within each test suite and handling CLI arguments.
- Quickcheck, for generating arbitrary programs, asserting properties about
  them, and shrinking them to produce minimal failing test cases.
- Valgrind, for checking generated programs for memory errors.

Internally, we also provide the following components to help testing:

- An event trace data type (Output), which is a list of events that take place
  during execution.
- A definitional interpreter which evaluates a (LowCore) program to produce
  a (potentially infinite) event trace.
- The `trace` "platform", which implements trace statements to print out lines
  of output that can be parsed into an event trace and compared against the
  interpreters output trace.
- An implementation of `arbitrary` and `shrink` for (LowCore) programs that
  allow them to be randomly generated and shrunk by QuickCheck.
- Wrappers around the Make-based build system to thread those actions into
  QuickCheck's `PropertyM` monad.

## Instructions

### Running Tests

To run all tests:

```
cabal test
```

This runs all enabled test suites, including the Valgrind suite. To compare
generated programs with the interpreter without running Valgrind:

```
cabal test 4-arbitrary
```

To check generated programs for memory errors with Valgrind:

```
cabal test 5-valgrind
```

The parser and regression suites can be run together:

```
cabal test 0-trace-parser 1-regression-syntax 2-regression-high 3-regression-low
```

The high- and low-level regression suites also use Valgrind. The parser suite
checks 10,000 generated inputs per property; the syntax suite checks the
frontend's generated core representation.

Hspec arguments can be passed through Cabal. For example:

```
cabal test 4-arbitrary --test-options='--match "Random program"'
```

The `4-arbitrary` and `5-valgrind` suites use QuickCheck to generate random
programs that are compiled and executed. By default, each generates 100
programs. This can be adjusted via parameter:

```
cabal test 4-arbitrary --test-options='--qc-max-success 420'
```

Options written about here are given in long form for clarity; shorthand is also
available:

- `--match` abbreviates to `-m`
- `--qc-max-success` abbreviates to `-a`

See [Passing options to Hspec][hspec-options] for more details about available
options.

[hspec-options]: https://hspec.github.io/options.html

### Investigating Failed Tests

When a test case fails, a report will be dumped into `trace-report/`, in
a directory beginning with `test-`. Named regression tests will be labeled with
the test name, while randomly generated tests will be affixed with a unique
timestamp (reflecting when the test was invoked).

The report directories will contain most relevant information about a test case,
such as the source program, its the emitted C source, the compiled binary
executable, and the execution output. These can be statically investigated,
i.e., without invoking the Haskell or C compilers. The report directory also
contains a spec file that can be copied back into the regression test suite.

In the `trace-report/` directory, there is also a `redo-test` script to help
rerun tests. It can be used to copy the emitted C source back into the build
directory so that it can be recompiled with `make`, or load the generated spec
file back into the regression test suite (which is helpful for adding a randomly
generated example into the persistent regression suite). The specific usage
documentation can be found by invoking the script without arguments.

### Adding Tests

The regression test suite(s) use hspec-discover to automatically populate the
suite with regression tests found in the same directory. For instance, for the
`regression-low` suite, this is done using the GHC directive in the top-level
`Spec.hs`, which synthesizes a `main` function that runs all the unit tests:

```haskell
{-# OPTIONS_GHC -F -pgmF hspec-discover #-}
```
New regression tests should be added to the `Regression` subdirectory next to
that spec file, ending with `Spec.hs`. For example, a regression test located at
`:test/regression-low/Regression/FooSpec.hs`:

```haskell
module Regression.FooSpec where

import qualified Test.Hspec as H

spec :: H.Spec
spec = ...
```

hspec-discover will run whatever is in the module's `spec` definition.
Also add the module to the suite's `other-modules` in `ssm.cabal`.

### Adding Test Suites

To add a test suite, add a `test-suite` stanza to `ssm.cabal`. See
[Cabal's test suite documentation][cabal-test]. Some things to note:

- Each test suite needs to specify an entry point in the `main-is` field. The specified module is
  conventionally named `Spec.hs`, and should define a `main :: IO ()` function.

- Each test suite should specify a list of source directories in the
  `hs-source-dirs` field. This should include `test/lib`, the root of this
  project's test helper library (see below), and the root of the test suite
  where `Spec.hs` is found.

- The dependencies for a test suite, specified by the `build-depends` field,
  should include the `ssm` library, which will transitively include all
  dependencies the main compiler pipeline has.

[cabal-test]: https://www.haskell.org/cabal/release/cabal-1.18.1.2/doc/users-guide/developing-packages.html#test-suites

## Common Test Helpers

There is a lot of shared code between the different test suites, which are
accumulated under `:test/lib/Test/Ssm`. These helpers wrap the Quickcheck
library to provide a common interface for different test suites that may test
different compiler inputs and configurations.

QuickCheck works by trying to find counterexamples to user-defined properties,
of type `Property`. To support imperative tests, it also exposes the `PropertyM`
monad transformer, which allows other monads (in particular, `IO`) to be lifted
to within the context of a Quickcheck `Property`. The helpers defined in the
test library thread imperative `IO` procedures through the `PropertyM` monad.
