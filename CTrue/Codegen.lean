import CTrue.Tacky
import Std.Data.HashMap

namespace CTrue

/-! ### Assembly AST (Listing 2-11)

```
program             = Program(function_definition)
function_definition = Function(identifier name, instruction* instructions)
instruction         = Mov(operand src, operand dst)
                    | Unary(unary_operator, operand) | AllocateStack(int) | Ret
unary_operator      = Neg | Not
operand             = Imm(int) | Reg(reg) | Pseudo(identifier) | Stack(int)
reg                 = AX | R10
```

This mirrors the C AST in `CTrue.Parser`, so the names collide; the assembly
side lives in its own `Asm` namespace.
-/

namespace Asm

inductive Register where
  | ax
  | r10
deriving Repr, DecidableEq, BEq, Inhabited

inductive UnaryOperator where
  | neg
  | not
deriving Repr, DecidableEq, BEq, Inhabited

inductive Operand where
  | imm (value : Nat)
  | reg (register : Register)
  | pseudo (name : String)
  | stack (offset : Int)
deriving Repr, DecidableEq, BEq, Inhabited

inductive Instruction where
  | mov (source destination : Operand)
  | unary (operator : UnaryOperator) (operand : Operand)
  | allocateStack (bytes : Nat)
  | ret
deriving Repr, DecidableEq, BEq, Inhabited

structure FunctionDef where
  name : String
  instructions : List Instruction
deriving Repr, DecidableEq, BEq, Inhabited

structure Program where
  function : FunctionDef
deriving Repr, DecidableEq, BEq, Inhabited

-- Pretty printing for debugging
def Register.pretty : Register → String
  | .ax  => "AX"
  | .r10 => "R10"

def UnaryOperator.pretty : UnaryOperator → String
  | .neg => "Neg"
  | .not => "Not"

def Operand.pretty (operand : Operand) : String :=
  match operand with
  | .imm value    => s!"Imm({value})"
  | .reg register => s!"Reg({register.pretty})"
  | .pseudo name  => s!"Pseudo(\"{name}\")"
  | .stack offset => s!"Stack({offset})"

def Instruction.pretty (instruction : Instruction) : String :=
  match instruction with
  | .mov source destination => s!"Mov({source.pretty}, {destination.pretty})"
  | .unary operator operand => s!"Unary({operator.pretty}, {operand.pretty})"
  | .allocateStack bytes    => s!"AllocateStack({bytes})"
  | .ret                    => "Ret"

def FunctionDef.pretty (indent : String) (functionDef : FunctionDef) : String :=
  let innerIndent := indent ++ "    "
  let itemIndent  := innerIndent ++ "    "
  let renderedInstructions :=
    match functionDef.instructions with
    | [] => "[]"
    | instructions =>
      let items := String.intercalate s!",\n{itemIndent}" (instructions.map Instruction.pretty)
      s!"[\n{itemIndent}{items}\n{innerIndent}]"
  s!"Function(\n\
     {innerIndent}name=\"{functionDef.name}\",\n\
     {innerIndent}instructions={renderedInstructions}\n\
     {indent})"

def Program.pretty (program : Program) : String :=
  s!"Program(\n    {program.function.pretty "    "}\n)"

instance : ToString Program := ⟨Program.pretty⟩

end Asm

-- Pass 1: lower TACKY, keeping temporary variables as pseudoregisters.
def genValue (value : Tacky.Val) : Asm.Operand :=
  match value with
  | .constant value => .imm value
  | .var name => .pseudo name

def genUnaryOperator : Tacky.UnaryOperator → Asm.UnaryOperator
  | .complement => .not
  | .negate => .neg

def genInstruction (instruction : Tacky.Instruction) : Except String (List Asm.Instruction) := do
  match instruction with
  | .ret value =>
    return [.mov (genValue value) (.reg .ax), .ret]
  | .unary operator source (.var name) =>
    let destination := Asm.Operand.pseudo name
    return [.mov (genValue source) destination, .unary (genUnaryOperator operator) destination]
  | .unary _ _ (.constant _) =>
    throw "TACKY unary destination must be a variable"

def genFunction (functionDef : Tacky.FunctionDef) : Except String Asm.FunctionDef := do
  let instructions ← functionDef.body.mapM genInstruction
  return { name := functionDef.name, instructions := instructions.flatten }

def lowerTacky (tacky : Tacky.Program) : Except String Asm.Program := do
  let function ← genFunction tacky.function
  return { function }

-- Pass 2: assign each pseudoregister one four-byte slot in its function.
namespace PseudoReplacement

structure State where
  offsets : Std.HashMap String Int := {}
  lastOffset : Int := 0

def replaceOperand (operand : Asm.Operand) : StateM State Asm.Operand := do
  match operand with
  | .pseudo name =>
    let state ← get
    match state.offsets[name]? with
    | some offset => return .stack offset
    | none =>
      let offset := state.lastOffset - 4
      set { state with offsets := state.offsets.insert name offset, lastOffset := offset }
      return .stack offset
  | other => return other

def replaceInstruction (instruction : Asm.Instruction) : StateM State Asm.Instruction := do
  match instruction with
  | .mov source destination =>
    let source ← replaceOperand source
    let destination ← replaceOperand destination
    return .mov source destination
  | .unary operator operand => return .unary operator (← replaceOperand operand)
  | other => return other

end PseudoReplacement

def replacePseudoregisters (program : Asm.Program) : Asm.Program × Int :=
  let (instructions, state) :=
    (program.function.instructions.mapM PseudoReplacement.replaceInstruction).run {}
  ({ function := { program.function with instructions } }, state.lastOffset)

-- Pass 3: reserve the stack slots and repair memory-to-memory moves.
def fixInstruction (instruction : Asm.Instruction) : List Asm.Instruction :=
  match instruction with
  | .mov (.stack source) (.stack destination) =>
    [.mov (.stack source) (.reg .r10), .mov (.reg .r10) (.stack destination)]
  | other => [other]

def fixInstructions (program : Asm.Program) (lastOffset : Int) : Asm.Program :=
  let instructions := .allocateStack lastOffset.natAbs ::
    program.function.instructions.flatMap fixInstruction
  { function := { program.function with instructions } }

def codegen (tacky : Tacky.Program) : Except String Asm.Program := do
  let assembly ← lowerTacky tacky
  let (assembly, lastOffset) := replacePseudoregisters assembly
  return fixInstructions assembly lastOffset

-- Tests for each pass and the combined pipeline.
private def assemblyOfSource (source : String) : Option Asm.Program :=
  (lex source >>= parse >>= fun ast => codegen (generateTacky ast)).toOption

private def mainReturns2 : Asm.Program :=
  { function := { name := "main", instructions := [.allocateStack 0, .mov (.imm 2) (.reg .ax), .ret] } }

#guard genValue (.constant 7) == Asm.Operand.imm 7
#guard genValue (.var "tmp.0") == Asm.Operand.pseudo "tmp.0"
#guard (genInstruction (.ret (.constant 0))).toOption
        == some [.mov (.imm 0) (.reg .ax), .ret]
#guard (genInstruction (.unary .negate (.constant 2) (.var "a"))).toOption
        == some [.mov (.imm 2) (.pseudo "a"), .unary .neg (.pseudo "a")]
#guard (genInstruction (.unary .complement (.var "a") (.var "b"))).toOption
        == some [.mov (.pseudo "a") (.pseudo "b"), .unary .not (.pseudo "b")]
#guard match genInstruction (.unary .negate (.constant 2) (.constant 3)) with
  | .error message => message == "TACKY unary destination must be a variable"
  | .ok _ => false
#guard (genFunction { name := "f", body := [.ret (.constant 1)] }).toOption
        == some { name := "f", instructions := [.mov (.imm 1) (.reg .ax), .ret] }

private def pseudoProgram : Asm.Program :=
  { function := { name := "f", instructions := [
    .mov (.imm 2) (.pseudo "a"), .unary .neg (.pseudo "a"),
    .mov (.pseudo "a") (.pseudo "b"), .unary .not (.pseudo "b"),
    .mov (.pseudo "a") (.reg .ax), .ret] } }

private def stackProgram : Asm.Program :=
  { function := { name := "f", instructions := [
    .mov (.imm 2) (.stack (-4)), .unary .neg (.stack (-4)),
    .mov (.stack (-4)) (.stack (-8)), .unary .not (.stack (-8)),
    .mov (.stack (-4)) (.reg .ax), .ret] } }

#guard replacePseudoregisters pseudoProgram == (stackProgram, -8)
#guard replacePseudoregisters mainReturns2 == (mainReturns2, 0)
#guard replacePseudoregisters stackProgram == (stackProgram, 0)

#guard fixInstructions stackProgram (-8)
        == { function := { name := "f", instructions := [
          .allocateStack 8,
          .mov (.imm 2) (.stack (-4)), .unary .neg (.stack (-4)),
          .mov (.stack (-4)) (.reg .r10), .mov (.reg .r10) (.stack (-8)),
          .unary .not (.stack (-8)), .mov (.stack (-4)) (.reg .ax), .ret] } }
#guard fixInstruction (.mov (.imm 3) (.stack (-4))) == [.mov (.imm 3) (.stack (-4))]
#guard fixInstruction (.unary .neg (.stack (-4))) == [.unary .neg (.stack (-4))]

#guard assemblyOfSource "int main(void) { return 2; }" == some mainReturns2
#guard assemblyOfSource "int main(void) {\n    return 2;\n}\n" == some mainReturns2
#guard assemblyOfSource "int foo(void) { return 1000; }"
        == some { function := { name := "foo", instructions := [
          .allocateStack 0, .mov (.imm 1000) (.reg .ax), .ret] } }

#guard (assemblyOfSource "int main(void) { return 2; }").map toString
        == some "Program(\n    Function(\n        name=\"main\",\n        instructions=[\n            AllocateStack(0),\n            Mov(Imm(2), Reg(AX)),\n            Ret\n        ]\n    )\n)"

#guard assemblyOfSource "int main(void) { return -~-8; }"
        == some { function := { name := "main", instructions := [
          .allocateStack 12,
          .mov (.imm 8) (.stack (-4)), .unary .neg (.stack (-4)),
          .mov (.stack (-4)) (.reg .r10), .mov (.reg .r10) (.stack (-8)),
          .unary .not (.stack (-8)),
          .mov (.stack (-8)) (.reg .r10), .mov (.reg .r10) (.stack (-12)),
          .unary .neg (.stack (-12)), .mov (.stack (-12)) (.reg .ax), .ret] } }

end CTrue
