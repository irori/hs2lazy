hs2lazy -- Haskell to Lazy K compiler
=====================================

hs2lazy compiles a subset of Haskell 98 to [Lazy
K](https://tromp.github.io/cl/lazy-k.html), a pure combinator calculus language
with only S, K and I. hs2lazy is written in that subset and can compile itself.

The output is a standard Lazy K program, and small programs such as those in
`examples/` run on any Lazy K interpreter. Large programs, such as hs2lazy
itself, need the interpreter in the `lazyk` submodule. That interpreter
recognizes the terms that hs2lazy generates for numbers and some primitive
operations, and computes them natively.

## Building

You need GHC and a C compiler.

    git clone --recursive https://github.com/irori/hs2lazy.git
    cd hs2lazy
    make

`make` builds the compiler `hs2lazy` and compiles the programs in `examples/`.
To build the interpreter, run `make lazyk/lazyk`.

## Usage

    ./hs2lazy examples/hs2lazy-prelude.hs foo.hs > foo.lazy
    lazyk/lazyk foo.lazy

hs2lazy concatenates the source files in the order given (or reads the standard
input if no file is given), and writes the Lazy K program to the standard
output. The prelude is not loaded automatically: give
`examples/hs2lazy-prelude.hs` first.

The input is a sequence of modules. A part without a `module` header is the
module `Main`. The prelude also contains small library modules such as
`Data.Char`, `Data.List` and `System.IO`.

## Writing programs

Programs are ordinary Haskell programs:

    main = interact (unlines . reverse . lines)

    main = do
      s <- getContents
      putStrLn (show (length (lines s)))

hs2lazy supports:

- Type classes, with superclasses, constructor classes and `deriving (Eq, Show)`
- `do` notation
- Modules, with export and import lists
- The layout rule
- User-defined operators, with fixity declarations
- List comprehensions and arithmetic sequences
- Guards and `where` clauses

For more examples, see `examples/` and `tests/`.

The most important differences from Haskell:

- `Int` holds only natural numbers. A subtraction that goes below zero gives 0.
  Numeric literals must be 256 or less.
- `error` does not stop the program.
- The prelude has only a part of the standard Prelude and libraries.
- There is no `Integer`, `Double` or record syntax.

## Self-hosting

    make selfcompile

This compiles the source of hs2lazy (`src/*.hs`) twice: once with the GHC-built
`hs2lazy` (stage 1) and once with the stage 1 Lazy K program on `lazyk/lazyk`
(stage 2). Then it makes sure that the two outputs are the same. Stage 2 takes
approximately 2.5 minutes and 360 MB of memory on a recent PC.

So that hs2lazy can compile itself, its source uses only Haskell 98 language
features and H98 library modules.

## How it works

The front end is that of a usual Haskell compiler: it parses the source, infers
types, converts type classes to dictionary passing and compiles pattern
matching. The result is a lambda calculus expression with constructors, numbers
and built-in operations. The back end makes this expression into a combinator
term.

**Data.** Constructors use the Scott encoding. In a type with n constructors,
the t-th constructor with k fields becomes
`\a1 ... ak f1 ... fn -> ft a1 ... ak`. A `case` expression applies the value to
one function for each constructor.

**Numbers.** `Int` and `Char` values are Church numerals (the number n is
`\f x -> f (f ... (f x))`, with n applications of `f`), so `ord` and `chr` are
the identity. Arithmetic and comparisons are fixed Lazy K terms that operate on
Church numerals. Each of these terms evaluates its arguments before it
calculates, so that unevaluated arithmetic does not accumulate.

**I/O.** A Lazy K program is a function from the input to the output. Both are
infinite sequences of Church numerals made of pairs `\f -> f x rest`, and 256
marks the end of the input. The prelude type `data Stream = Stream Char Stream`
has one constructor with two fields, so its Scott encoding `\f -> f c s` is the
same as this pair. `IO a` is a function in continuation-passing style over
`Stream`, and the program is `runIO main :: Stream -> Stream`.

**Recursion.** Combinator terms have no names, so a `let` becomes an application
of a lambda abstraction. A recursive definition `f = e` becomes `Y (\f -> e)`,
where `Y` is the fixed-point combinator. Mutually recursive definitions become
one fixed point of the tuple of the definitions.

**Combinators.** Bracket abstraction removes all the lambda abstractions and
gives a term of S, K and I. hs2lazy writes it in the Unlambda-style syntax of
Lazy K (`` `xy `` is the application of `x` to `y`).

## Tests

    make test

Each test is a `.hs` file in `tests/` with the expected output in a matching
`.out` file. `tests/run_tests FILE.hs ...` runs only some of them.

## License

hs2lazy is distributed under the BSD 3-Clause License. See LICENSE for details.

`src/Type.hs` is based on [Typing Haskell in
Haskell](http://web.cecs.pdx.edu/~mpj/thih/), which is also distributed under a
BSD-style license. See License.thih for the license of it.
