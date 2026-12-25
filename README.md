# CTrue

I have been interested in compilers, and after realizing that UChicago is not offering a
compilers course in my senior year, I decided to learn it on my own.

Stages:

Chapter 1
- [x] Basic CLI 23rd September.
- [x] Basic Lexer 24rd September.
- [x] Basic Parser / AST generator 25th September.
- [x] Finished assembler and emission 26th September.
- [x] Finished end-to-end / Chapter 1 26th September.

Chapter 2
- [x] Extended lexer to recognize `-`, `--`, and `~`.
- [x] Extended AST and parser for unary operators (Complement, Negate) and parentheses.
- [x] TACKY IR and AST lowering with unique temporary variables.
- [x] `--tacky` stops after IR generation without producing output files.
- [x] TACKY-to-assembly lowering, pseudoregister replacement, and instruction fixups.
- [x] Unary instruction emission with stack allocation, function prologue, and epilogue.
- [x] End-to-end compilation of nested `-` and `~` expressions.

## Build and test

CTrue emits x86-64 assembly. It uses GCC on x86-64 Linux and Apple Clang on macOS.
Running the compiled programs on Apple silicon requires Rosetta.

```sh
lake build
python3 -B tests/writing-a-c-compiler-tests/test_compiler .lake/build/bin/ctrue --chapter 2 --expected-error-codes 1
```

Run `.lake/build/bin/ctrue example.c` to build `example`. Use `-S` for assembly
or `-c` for an object file. The stage flags `--lex`, `--parse`, `--validate`,
`--tacky`, and `--codegen` stop without writing files.

## Why did I choose Lean

Lean is a functional language, and from writing [Pyleft](https://github.com/zelshahawy/pyleft), I know that functional languages usually
have the upper hand in writing expressions, evaluating the AST of the program and so on. I also wanted to get more experience with Lean, which may become
my main functional language instead of Haskell.

There is also the rather ambitious extension where I use Lean not just to
build the compiler but to reason about the programs it compiles.
Because Lean is a proof assistant as well as a programming
language, the same file that defines what a C program means
can also host claims about a particular C program: that this sorting routine
returns a permutation of its input, that this parser never
reads outside its buffer, that this loop terminates.

For now, the license is CC0 1.0 Universal License.
