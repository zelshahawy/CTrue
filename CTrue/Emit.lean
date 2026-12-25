import CTrue.Codegen

namespace CTrue


structure Target where
  -- macOS prefixes every symbol with an underscore; Linux does not.
  labelPrefix : String
  -- Linux wants a note saying the program needs no executable stack.
  emitsStackNote : Bool
deriving Repr, DecidableEq, BEq, Inhabited

def Target.macOS : Target := { labelPrefix := "_", emitsStackNote := false }
def Target.linux : Target := { labelPrefix := "",  emitsStackNote := true }

def hostTarget : Target :=
  if System.Platform.isOSX then .macOS else .linux -- No support for windows folks :(

def emitOperand (operand : Asm.Operand) : Except String String :=
  match operand with
  | .imm value    => .ok s!"${value}"
  | .reg .ax      => .ok "%eax"
  | .reg .r10     => .ok "%r10d"
  | .stack offset => .ok s!"{offset}(%rbp)"
  | .pseudo name  => .error s!"unresolved pseudoregister in assembly emission: {name}"

def emitUnaryOperator : Asm.UnaryOperator → String
  | .neg => "negl"
  | .not => "notl"

def emitInstruction (instruction : Asm.Instruction) : Except String String := do
  match instruction with
  | .mov source destination =>
    return s!"\tmovl\t{← emitOperand source}, {← emitOperand destination}"
  | .unary operator operand =>
    return s!"\t{emitUnaryOperator operator}\t{← emitOperand operand}"
  | .allocateStack bytes => return s!"\tsubq\t${bytes}, %rsp"
  | .ret => return "\tmovq\t%rbp, %rsp\n\tpopq\t%rbp\n\tret"

def emitFunction (target : Target) (functionDef : Asm.FunctionDef) : Except String String := do
  let label := target.labelPrefix ++ functionDef.name
  let instructions ← functionDef.instructions.mapM emitInstruction
  let lines :=
    s!"\t.globl {label}" :: s!"{label}:" :: "\tpushq\t%rbp" :: "\tmovq\t%rsp, %rbp" :: instructions
  return String.intercalate "\n" lines

def emitProgram (target : Target) (program : Asm.Program) : Except String String := do
  let body := (← emitFunction target program.function) ++ "\n"
  if target.emitsStackNote then
    return body ++ "\t.section .note.GNU-stack,\"\",@progbits\n"
  else
    return body

-- Tests
private def assemblyFor (target : Target) (source : String) : Option String :=
  (lex source >>= parse >>= fun ast =>
    codegen (generateTacky ast) >>= emitProgram target).toOption

#guard (emitOperand (.imm 0)).toOption == some "$0"
#guard (emitOperand (.imm 42)).toOption == some "$42"
#guard (emitOperand (.reg .ax)).toOption == some "%eax"
#guard (emitOperand (.reg .r10)).toOption == some "%r10d"
#guard (emitOperand (.stack (-12))).toOption == some "-12(%rbp)"
#guard match emitOperand (.pseudo "tmp.0") with
  | .error message => message == "unresolved pseudoregister in assembly emission: tmp.0"
  | .ok _ => false

#guard (emitInstruction .ret).toOption == some "\tmovq\t%rbp, %rsp\n\tpopq\t%rbp\n\tret"
#guard (emitInstruction (.mov (.imm 2) (.reg .ax))).toOption == some "\tmovl\t$2, %eax"
#guard (emitInstruction (.unary .neg (.stack (-4)))).toOption == some "\tnegl\t-4(%rbp)"
#guard (emitInstruction (.unary .not (.stack (-8)))).toOption == some "\tnotl\t-8(%rbp)"
#guard (emitInstruction (.allocateStack 12)).toOption == some "\tsubq\t$12, %rsp"

#guard assemblyFor .macOS "int main(void) { return 2; }"
        == some "\t.globl _main\n_main:\n\tpushq\t%rbp\n\tmovq\t%rsp, %rbp\n\tsubq\t$0, %rsp\n\tmovl\t$2, %eax\n\tmovq\t%rbp, %rsp\n\tpopq\t%rbp\n\tret\n"

#guard assemblyFor .linux "int main(void) { return 2; }"
        == some "\t.globl main\nmain:\n\tpushq\t%rbp\n\tmovq\t%rsp, %rbp\n\tsubq\t$0, %rsp\n\tmovl\t$2, %eax\n\tmovq\t%rbp, %rsp\n\tpopq\t%rbp\n\tret\n\t.section .note.GNU-stack,\"\",@progbits\n"

#guard assemblyFor .macOS "int foo(void) { return 0; }"
        == some "\t.globl _foo\n_foo:\n\tpushq\t%rbp\n\tmovq\t%rsp, %rbp\n\tsubq\t$0, %rsp\n\tmovl\t$0, %eax\n\tmovq\t%rbp, %rsp\n\tpopq\t%rbp\n\tret\n"

#guard assemblyFor .macOS "int main(void) { return -(~2); }"
        == some (String.intercalate "\n" [
          "\t.globl _main", "_main:", "\tpushq\t%rbp", "\tmovq\t%rsp, %rbp",
          "\tsubq\t$8, %rsp", "\tmovl\t$2, -4(%rbp)", "\tnotl\t-4(%rbp)",
          "\tmovl\t-4(%rbp), %r10d", "\tmovl\t%r10d, -8(%rbp)", "\tnegl\t-8(%rbp)",
          "\tmovl\t-8(%rbp), %eax", "\tmovq\t%rbp, %rsp", "\tpopq\t%rbp", "\tret", ""])

#guard (assemblyFor .macOS "int main(void) { return 2; }").map
          (fun text => (text.splitOn "\n").filter (fun line =>
             !line.isEmpty && !line.startsWith "\t"))
        == some ["_main:"]

end CTrue
