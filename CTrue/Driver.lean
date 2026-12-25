import CTrue.Lexer
import CTrue.Parser
import CTrue.Tacky
import CTrue.Codegen
import CTrue.Emit

open CTrue

inductive Stage where
  | lex | parse | validate | tacky | codegen
  | assembly
  | object
  | full
deriving Repr, DecidableEq, Inhabited

structure Options where
  input : System.FilePath := ""
  stage : Stage := .full
deriving Inhabited

def usage : String :=
  "usage: ctrue [--lex|--parse|--validate|--tacky|--codegen|-S|-c] FILE.c"

def parseArgs (args : List String) : Except String Options := do
  let mut opts : Options := {}
  let mut seenInput := false
  for arg in args do
    match arg with
    | "--lex"      => opts := { opts with stage := .lex }
    | "--parse"    => opts := { opts with stage := .parse }
    | "--validate" => opts := { opts with stage := .validate }
    | "--tacky"    => opts := { opts with stage := .tacky }
    | "--codegen"  => opts := { opts with stage := .codegen }
    | "-S"         => opts := { opts with stage := .assembly }
    | "-c"         => opts := { opts with stage := .object }
    | _ =>
      if arg.startsWith "-" then
        throw s!"unknown flag: {arg}"
      else if seenInput then
        throw "expected exactly one input file"
      else
        opts := { opts with input := arg }
        seenInput := true
  if !seenInput then throw "no input file"
  if opts.input.extension != some "c" then throw s!"input must be a .c file: {opts.input}"
  return opts

private def runCC (args : Array String) (stdin : Option String := none) : IO String :=
  if System.Platform.isOSX then
    IO.Process.run { cmd := "/usr/bin/clang", args := #["-arch", "x86_64"] ++ args } stdin
  else
    IO.Process.run { cmd := "gcc", args } stdin

-- Keep Lean from skipping IR generation when --tacky discards the result.
@[noinline] private def runTacky (ast : Program) : IO Tacky.Program :=
  pure (generateTacky ast)

private def compile (opts : Options) : IO Unit := do
  let input := opts.input
  let src ← runCC #["-E", "-P", input.toString]
  let tokens ← IO.ofExcept (lex src)
  if opts.stage == .lex then return

  let ast ← IO.ofExcept (parse tokens)
  if opts.stage == .parse || opts.stage == .validate then return

  let tacky ← runTacky ast
  if opts.stage == .tacky then return

  let asm ← IO.ofExcept (codegen tacky)
  if opts.stage == .codegen then return

  let assembly ← IO.ofExcept (emitProgram hostTarget asm)
  if opts.stage == .assembly then
    IO.FS.writeFile (input.withExtension "s") assembly
  else
    let output := input.withExtension (if opts.stage == .object then "o" else "")
    let flags := if opts.stage == .object then #["-c"] else #[]
    discard <| runCC (flags ++ #["-x", "assembler", "-", "-o", output.toString]) assembly

  IO.FS.writeFile "lexer_result.txt" tokens.toString
  IO.FS.writeFile "parser_result.txt" (toString ast)
  IO.FS.writeFile "codegen_result.txt" (toString asm)

def cli (args : List String) : IO UInt32 := do
  match parseArgs args with
  | .error msg =>
    IO.eprintln s!"ctrue: {msg}"
    IO.eprintln usage
    return 1
  | .ok opts =>
    try
      compile opts
      return 0
    catch err =>
      IO.eprintln s!"{opts.input}: {err}"
      return 1
