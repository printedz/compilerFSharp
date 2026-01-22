module Codegen

open System.Collections.Generic
open System.Runtime.InteropServices
open System.Text
open Ast
open Ir
open Lowering

let private isMac = RuntimeInformation.IsOSPlatform(OSPlatform.OSX)
let private isLinux = RuntimeInformation.IsOSPlatform(OSPlatform.Linux)

let private mangleFuncName name =
    if isMac then "_" + name else name

let private regToAsm32 reg =
    match reg with
    | IRRegister.AX -> "%eax"
    | IRRegister.R10 -> "%r10d"
    | IRRegister.DX -> "%edx"

let private formatOperand op (pseudoOffsets: IDictionary<string, int>) =
    match op with
    | Imm v -> "$" + string v
    | Reg r -> regToAsm32 r
    | Pseudo name ->
        let offset =
            if pseudoOffsets.ContainsKey(name) then
                pseudoOffsets.[name]
            else
                0
        sprintf "%d(%%rbp)" offset
    | Stack offset -> sprintf "%d(%%rbp)" offset

let private formatLabel (label: string) =
    if label.StartsWith(".L") then label else ".L" + label

let private isMemoryOperand op =
    match op with
    | Pseudo _
    | Stack _ -> true
    | _ -> false

let private isImmediateOperand op =
    match op with
    | Imm _ -> true
    | _ -> false

let private condToSuffix cond =
    match cond with
    | IRCondCode.E -> "e"
    | IRCondCode.NE -> "ne"
    | IRCondCode.G -> "g"
    | IRCondCode.GE -> "ge"
    | IRCondCode.L -> "l"
    | IRCondCode.LE -> "le"

let private genFunctionIR (func: IRFunction) =
    let pseudoOffsets = Dictionary<string, int>()
    let mutable nextOffset = -4
    let ensurePseudo op =
        match op with
        | Pseudo name ->
            if not (pseudoOffsets.ContainsKey(name)) then
                pseudoOffsets.[name] <- nextOffset
                nextOffset <- nextOffset - 4
        | _ -> ()

    let mutable hasAllocate = false
    for inst in func.Body do
        match inst with
        | Mov (src, dst) ->
            ensurePseudo src
            ensurePseudo dst
        | Unary (_, operand) -> ensurePseudo operand
        | Binary (_, src, dst) ->
            ensurePseudo src
            ensurePseudo dst
        | Cmp (src, dst) ->
            ensurePseudo src
            ensurePseudo dst
        | Idiv divisor -> ensurePseudo divisor
        | SetCC (_, dst) -> ensurePseudo dst
        | AllocateStack _ -> hasAllocate <- true
        | _ -> ()

    let mutable frameSize = -nextOffset - 4
    if frameSize < 0 then frameSize <- 0
    if frameSize % 16 <> 0 then
        frameSize <- frameSize + (16 - (frameSize % 16))

    let sb = StringBuilder()
    let funcName = mangleFuncName func.Name

    sb.AppendLine("    .text") |> ignore
    sb.AppendLine(sprintf "    .globl %s" funcName) |> ignore
    sb.AppendLine(sprintf "%s:" funcName) |> ignore
    sb.AppendLine("    pushq %rbp") |> ignore
    sb.AppendLine("    movq %rsp, %rbp") |> ignore
    if not hasAllocate && frameSize > 0 then
        sb.AppendLine(sprintf "    subq $%d, %%rsp" frameSize) |> ignore

    let mutable sawReturn = false
    for inst in func.Body do
        if not sawReturn then
            match inst with
            | Mov (src, dst) ->
                let srcText = formatOperand src pseudoOffsets
                let dstText = formatOperand dst pseudoOffsets
                if isMemoryOperand src && isMemoryOperand dst then
                    sb.AppendLine(sprintf "    movl %s, %%r10d" srcText) |> ignore
                    sb.AppendLine(sprintf "    movl %%r10d, %s" dstText) |> ignore
                else
                    sb.AppendLine(sprintf "    movl %s, %s" srcText dstText) |> ignore
            | Unary (op, operand) ->
                let opText = if op = IRUnaryOperator.Neg then "negl" else "notl"
                sb.AppendLine(sprintf "    %s %s" opText (formatOperand operand pseudoOffsets)) |> ignore
            | Binary (op, src, dst) ->
                let srcText = formatOperand src pseudoOffsets
                let dstText = formatOperand dst pseudoOffsets
                if op = IRBinaryOperator.Mul then
                    if isMemoryOperand dst then
                        sb.AppendLine(sprintf "    movl %s, %%r10d" dstText) |> ignore
                        if isImmediateOperand src || isMemoryOperand src then
                            sb.AppendLine(sprintf "    movl %s, %%eax" srcText) |> ignore
                            sb.AppendLine("    imull %eax, %r10d") |> ignore
                        else
                            sb.AppendLine(sprintf "    imull %s, %%r10d" srcText) |> ignore
                        sb.AppendLine(sprintf "    movl %%r10d, %s" dstText) |> ignore
                    else
                        sb.AppendLine(sprintf "    imull %s, %s" srcText dstText) |> ignore
                else
                    let opText =
                        match op with
                        | IRBinaryOperator.Add -> "addl"
                        | IRBinaryOperator.Sub -> "subl"
                        | _ -> "imull"
                    if isMemoryOperand src && isMemoryOperand dst then
                        sb.AppendLine(sprintf "    movl %s, %%r10d" srcText) |> ignore
                        sb.AppendLine(sprintf "    %s %%r10d, %s" opText dstText) |> ignore
                    else
                        sb.AppendLine(sprintf "    %s %s, %s" opText srcText dstText) |> ignore
            | Cmp (src, dst) ->
                let srcText = formatOperand src pseudoOffsets
                let dstText = formatOperand dst pseudoOffsets
                if isMemoryOperand src && isMemoryOperand dst then
                    sb.AppendLine(sprintf "    movl %s, %%r10d" srcText) |> ignore
                    sb.AppendLine(sprintf "    cmpl %%r10d, %s" dstText) |> ignore
                else
                    sb.AppendLine(sprintf "    cmpl %s, %s" srcText dstText) |> ignore
            | Idiv divisor ->
                let divisorText = formatOperand divisor pseudoOffsets
                if isImmediateOperand divisor then
                    sb.AppendLine(sprintf "    movl %s, %%r10d" divisorText) |> ignore
                    sb.AppendLine("    idivl %r10d") |> ignore
                else
                    sb.AppendLine(sprintf "    idivl %s" divisorText) |> ignore
            | Cdq ->
                sb.AppendLine("    cdq") |> ignore
            | Jump target ->
                sb.AppendLine(sprintf "    jmp %s" (formatLabel target)) |> ignore
            | JumpCC (cond, target) ->
                sb.AppendLine(sprintf "    j%s %s" (condToSuffix cond) (formatLabel target)) |> ignore
            | SetCC (cond, dst) ->
                let dstText = formatOperand dst pseudoOffsets
                sb.AppendLine(sprintf "    set%s %%al" (condToSuffix cond)) |> ignore
                if isMemoryOperand dst then
                    sb.AppendLine("    movzbl %al, %r10d") |> ignore
                    sb.AppendLine(sprintf "    movl %%r10d, %s" dstText) |> ignore
                else
                    sb.AppendLine(sprintf "    movzbl %%al, %s" dstText) |> ignore
            | Label name ->
                sb.AppendLine(sprintf "%s:" (formatLabel name)) |> ignore
            | AllocateStack amount ->
                if amount > 0 then
                    let amountToUse = if frameSize > amount then frameSize else amount
                    sb.AppendLine(sprintf "    subq $%d, %%rsp" amountToUse) |> ignore
            | Ret ->
                sb.AppendLine("    movq %rbp, %rsp") |> ignore
                sb.AppendLine("    popq %rbp") |> ignore
                sb.AppendLine("    ret") |> ignore
                if isLinux then
                    sb.AppendLine(".section .note.GNU-stack,\"\",@progbits") |> ignore
                sawReturn <- true

    if not sawReturn then
        sb.AppendLine("    movl $0, %eax") |> ignore
        sb.AppendLine("    movq %rbp, %rsp") |> ignore
        sb.AppendLine("    popq %rbp") |> ignore
        sb.AppendLine("    ret") |> ignore
        if isLinux then
            sb.AppendLine(".section .note.GNU-stack,\"\",@progbits") |> ignore

    sb.ToString()

let generate (program: IRProgram) =
    genFunctionIR program.Function

let generateFromAst (program: Program) =
    let ir = toIR program
    generate ir
