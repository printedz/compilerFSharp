module IrPrinter

open System.Text
open Ir

let private toStringUnary op =
    match op with
    | IRUnaryOperator.Neg -> "neg"
    | IRUnaryOperator.Not -> "not"

let private toStringBinary op =
    match op with
    | IRBinaryOperator.Add -> "add"
    | IRBinaryOperator.Sub -> "sub"
    | IRBinaryOperator.Mul -> "mul"

let private toStringCond cond =
    match cond with
    | IRCondCode.E -> "e"
    | IRCondCode.NE -> "ne"
    | IRCondCode.G -> "g"
    | IRCondCode.GE -> "ge"
    | IRCondCode.L -> "l"
    | IRCondCode.LE -> "le"

let private toStringReg reg =
    match reg with
    | IRRegister.AX -> "%eax"
    | IRRegister.R10 -> "%r10d"
    | IRRegister.DX -> "%edx"

let private emitOperand (sb: StringBuilder) operand =
    match operand with
    | Imm v -> sb.AppendFormat("${0}", v) |> ignore
    | Reg r -> sb.Append(toStringReg r) |> ignore
    | Pseudo name -> sb.Append(name) |> ignore
    | Stack offset -> sb.AppendFormat("{0}(%rbp)", offset) |> ignore

let private emitInstruction (sb: StringBuilder) inst =
    match inst with
    | Mov (src, dst) ->
        sb.Append("  mov ") |> ignore
        emitOperand sb src
        sb.Append(", ") |> ignore
        emitOperand sb dst
        sb.AppendLine() |> ignore
    | Unary (op, operand) ->
        sb.AppendFormat("  {0} ", toStringUnary op) |> ignore
        emitOperand sb operand
        sb.AppendLine() |> ignore
    | Binary (op, src, dst) ->
        sb.AppendFormat("  {0} ", toStringBinary op) |> ignore
        emitOperand sb src
        sb.Append(", ") |> ignore
        emitOperand sb dst
        sb.AppendLine() |> ignore
    | Cmp (src, dst) ->
        sb.Append("  cmp ") |> ignore
        emitOperand sb src
        sb.Append(", ") |> ignore
        emitOperand sb dst
        sb.AppendLine() |> ignore
    | Idiv divisor ->
        sb.Append("  idiv ") |> ignore
        emitOperand sb divisor
        sb.AppendLine() |> ignore
    | Cdq ->
        sb.AppendLine("  cdq") |> ignore
    | Jump target ->
        sb.AppendFormat("  jmp {0}", target) |> ignore
        sb.AppendLine() |> ignore
    | JumpCC (cond, target) ->
        sb.AppendFormat("  j{0} {1}", toStringCond cond, target) |> ignore
        sb.AppendLine() |> ignore
    | SetCC (cond, dst) ->
        sb.AppendFormat("  set{0} ", toStringCond cond) |> ignore
        emitOperand sb dst
        sb.AppendLine() |> ignore
    | Label name ->
        sb.AppendFormat("  label {0}", name) |> ignore
        sb.AppendLine() |> ignore
    | AllocateStack amount ->
        sb.AppendFormat("  allocate_stack {0}", amount) |> ignore
        sb.AppendLine() |> ignore
    | Ret ->
        sb.AppendLine("  ret") |> ignore

let print (program: IRProgram) =
    let sb = StringBuilder()
    sb.AppendFormat("func {0}() {{\n", program.Function.Name) |> ignore
    for inst in program.Function.Body do
        emitInstruction sb inst
    sb.AppendLine("}") |> ignore
    sb.ToString()
