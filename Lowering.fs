module Lowering

open System.Collections.Generic
open Ast

let mutable private tempCounter = 0
let mutable private labelCounter = 0

let private freshTempName () =
    let name = sprintf "tmp.%d" tempCounter
    tempCounter <- tempCounter + 1
    name

let private freshLabelName () =
    let name = sprintf "L%d" labelCounter
    labelCounter <- labelCounter + 1
    name

let private ensureCmpDst (operand: Ir.IROperand) (instructions: ResizeArray<Ir.IRInstruction>) (pseudos: HashSet<string>) =
    match operand with
    | Ir.Imm _ ->
        let tmpName = freshTempName ()
        pseudos.Add tmpName |> ignore
        let dstVar = Ir.Pseudo tmpName
        instructions.Add(Ir.Mov(operand, dstVar))
        Ir.Pseudo tmpName
    | _ -> operand

let rec private emitTacky (exp: Ast.Exp) (instructions: ResizeArray<Ir.IRInstruction>) (pseudos: HashSet<string>) : Ir.IROperand =
    match exp with
    | Ast.Constant v -> Ir.Imm v
    | Ast.Var name ->
        pseudos.Add name |> ignore
        Ir.Pseudo name
    | Ast.Assignment (lhs, rhs) ->
        match lhs with
        | Ast.Var name ->
            let rhsVal = emitTacky rhs instructions pseudos
            pseudos.Add name |> ignore
            instructions.Add(Ir.Mov(rhsVal, Ir.Pseudo name))
            Ir.Pseudo name
        | _ -> failwith "Lowering error: assignment to non-variable"
    | Ast.Unary (op, expr) ->
        let srcVal = emitTacky expr instructions pseudos
        match op with
        | Ast.UnaryOperator.Not ->
            match srcVal with
            | Ir.Imm v -> Ir.Imm (if v = 0 then 1 else 0)
            | _ ->
                let tmpName = freshTempName ()
                pseudos.Add tmpName |> ignore
                let dstVar = Ir.Pseudo tmpName
                let cmpDst = ensureCmpDst srcVal instructions pseudos
                instructions.Add(Ir.Cmp(Ir.Imm 0, cmpDst))
                instructions.Add(Ir.Mov(Ir.Imm 0, Ir.Pseudo tmpName))
                instructions.Add(Ir.SetCC(Ir.IRCondCode.E, dstVar))
                Ir.Pseudo tmpName
        | _ ->
            let tmpName = freshTempName ()
            pseudos.Add tmpName |> ignore
            let dstVar = Ir.Pseudo tmpName
            instructions.Add(Ir.Mov(srcVal, dstVar))
            let irOp =
                match op with
                | Ast.UnaryOperator.Complement -> Ir.IRUnaryOperator.Not
                | Ast.UnaryOperator.Negate -> Ir.IRUnaryOperator.Neg
                | _ -> failwith "Unsupported unary operator"
            instructions.Add(Ir.Unary(irOp, dstVar))
            Ir.Pseudo tmpName
    | Ast.Binary (op, left, right) ->
        if op = Ast.BinaryOperator.And || op = Ast.BinaryOperator.Or then
            let tmpName = freshTempName ()
            pseudos.Add tmpName |> ignore
            let resultVar = Ir.Pseudo tmpName
            let resultVarRef = Ir.Pseudo tmpName
            let shortLabel = freshLabelName ()
            let endLabel = freshLabelName ()

            let leftVal = emitTacky left instructions pseudos
            let leftCmpDst = ensureCmpDst leftVal instructions pseudos
            instructions.Add(Ir.Cmp(Ir.Imm 0, leftCmpDst))
            if op = Ast.BinaryOperator.And then
                instructions.Add(Ir.JumpCC(Ir.IRCondCode.E, shortLabel))
            else
                instructions.Add(Ir.JumpCC(Ir.IRCondCode.NE, shortLabel))

            let rightVal = emitTacky right instructions pseudos
            let rightCmpDst = ensureCmpDst rightVal instructions pseudos
            instructions.Add(Ir.Cmp(Ir.Imm 0, rightCmpDst))
            if op = Ast.BinaryOperator.And then
                instructions.Add(Ir.JumpCC(Ir.IRCondCode.E, shortLabel))
                instructions.Add(Ir.Mov(Ir.Imm 1, resultVar))
            else
                instructions.Add(Ir.JumpCC(Ir.IRCondCode.NE, shortLabel))
                instructions.Add(Ir.Mov(Ir.Imm 0, resultVar))

            instructions.Add(Ir.Jump endLabel)
            instructions.Add(Ir.Label shortLabel)
            if op = Ast.BinaryOperator.And then
                instructions.Add(Ir.Mov(Ir.Imm 0, resultVarRef))
            else
                instructions.Add(Ir.Mov(Ir.Imm 1, resultVarRef))
            instructions.Add(Ir.Label endLabel)

            Ir.Pseudo tmpName
        else
            let leftVal = emitTacky left instructions pseudos
            let rightVal = emitTacky right instructions pseudos
            let tmpName = freshTempName ()
            pseudos.Add tmpName |> ignore
            if op = Ast.BinaryOperator.Add || op = Ast.BinaryOperator.Subtract || op = Ast.BinaryOperator.Multiply then
                let dstVar = Ir.Pseudo tmpName
                instructions.Add(Ir.Mov(leftVal, dstVar))
                let irOp =
                    match op with
                    | Ast.BinaryOperator.Add -> Ir.IRBinaryOperator.Add
                    | Ast.BinaryOperator.Subtract -> Ir.IRBinaryOperator.Sub
                    | _ -> Ir.IRBinaryOperator.Mul
                instructions.Add(Ir.Binary(irOp, rightVal, dstVar))
                Ir.Pseudo tmpName
            elif op = Ast.BinaryOperator.Divide || op = Ast.BinaryOperator.Remainder then
                let resultVar = Ir.Pseudo tmpName
                instructions.Add(Ir.Mov(leftVal, Ir.Reg Ir.IRRegister.AX))
                instructions.Add(Ir.Cdq)
                instructions.Add(Ir.Idiv rightVal)
                if op = Ast.BinaryOperator.Divide then
                    instructions.Add(Ir.Mov(Ir.Reg Ir.IRRegister.AX, resultVar))
                else
                    instructions.Add(Ir.Mov(Ir.Reg Ir.IRRegister.DX, resultVar))
                Ir.Pseudo tmpName
            else
                let cond =
                    match op with
                    | Ast.BinaryOperator.Equal -> Ir.IRCondCode.E
                    | Ast.BinaryOperator.NotEqual -> Ir.IRCondCode.NE
                    | Ast.BinaryOperator.LessThan -> Ir.IRCondCode.L
                    | Ast.BinaryOperator.LessOrEqual -> Ir.IRCondCode.LE
                    | Ast.BinaryOperator.GreaterThan -> Ir.IRCondCode.G
                    | _ -> Ir.IRCondCode.GE
                let resultVar = Ir.Pseudo tmpName
                let cmpDst = ensureCmpDst leftVal instructions pseudos
                instructions.Add(Ir.Cmp(rightVal, cmpDst))
                instructions.Add(Ir.Mov(Ir.Imm 0, Ir.Pseudo tmpName))
                instructions.Add(Ir.SetCC(cond, resultVar))
                Ir.Pseudo tmpName
    | Ast.Conditional (condition, thenExpr, elseExpr) ->
        let tmpName = freshTempName ()
        pseudos.Add tmpName |> ignore

        let elseLabel = freshLabelName ()
        let endLabel = freshLabelName ()

        let condVal = emitTacky condition instructions pseudos
        let cmpDst = ensureCmpDst condVal instructions pseudos
        instructions.Add(Ir.Cmp(Ir.Imm 0, cmpDst))
        instructions.Add(Ir.JumpCC(Ir.IRCondCode.E, elseLabel))

        let thenVal = emitTacky thenExpr instructions pseudos
        instructions.Add(Ir.Mov(thenVal, Ir.Pseudo tmpName))
        instructions.Add(Ir.Jump endLabel)

        instructions.Add(Ir.Label elseLabel)
        let elseVal = emitTacky elseExpr instructions pseudos
        instructions.Add(Ir.Mov(elseVal, Ir.Pseudo tmpName))
        instructions.Add(Ir.Label endLabel)

        Ir.Pseudo tmpName

let rec private emitStatement (stmt: Ast.Statement) (instructions: ResizeArray<Ir.IRInstruction>) (pseudos: HashSet<string>) =
    match stmt with
    | Ast.Return expr ->
        let retVal = emitTacky expr instructions pseudos
        instructions.Add(Ir.Mov(retVal, Ir.Reg Ir.IRRegister.AX))
        instructions.Add(Ir.Ret)
    | Ast.ExpressionStatement expr ->
        emitTacky expr instructions pseudos |> ignore
    | Ast.IfStatement (condition, thenStmt, elseStmt) ->
        let elseLabel = freshLabelName ()
        let endLabel = freshLabelName ()

        let condVal = emitTacky condition instructions pseudos
        let cmpDst = ensureCmpDst condVal instructions pseudos
        instructions.Add(Ir.Cmp(Ir.Imm 0, cmpDst))
        instructions.Add(Ir.JumpCC(Ir.IRCondCode.E, elseLabel))

        emitStatement thenStmt instructions pseudos
        match elseStmt with
        | Some elseBranch ->
            instructions.Add(Ir.Jump endLabel)
            instructions.Add(Ir.Label elseLabel)
            emitStatement elseBranch instructions pseudos
            instructions.Add(Ir.Label endLabel)
        | None ->
            instructions.Add(Ir.Label elseLabel)
    | Ast.EmptyStatement ->
        ()
    | Ast.CompoundStatement block ->
        for item in block.Items do
            match item with
            | Ast.DeclarationItem decl ->
                match decl.Init with
                | Some initExpr ->
                    let initVal = emitTacky initExpr instructions pseudos
                    pseudos.Add decl.Name |> ignore
                    instructions.Add(Ir.Mov(initVal, Ir.Pseudo decl.Name))
                | None -> ()
            | Ast.TypedefItem _ -> ()
            | Ast.StatementItem innerStmt -> emitStatement innerStmt instructions pseudos

let toIR (program: Ast.Program) : Ir.IRProgram =
    let func = program.Function
    let body = ResizeArray<Ir.IRInstruction>()
    let pseudos = HashSet<string>()
    let mutable sawReturn = false

    for item in func.Body.Items do
        if not sawReturn then
            match item with
            | Ast.DeclarationItem decl ->
                match decl.Init with
                | Some initExpr ->
                    let initVal = emitTacky initExpr body pseudos
                    pseudos.Add decl.Name |> ignore
                    body.Add(Ir.Mov(initVal, Ir.Pseudo decl.Name))
                | None -> ()
            | Ast.TypedefItem _ -> ()
            | Ast.StatementItem stmt ->
                emitStatement stmt body pseudos
                match stmt with
                | Ast.Return _ -> sawReturn <- true
                | _ -> ()

    if not sawReturn then
        body.Add(Ir.Mov(Ir.Imm 0, Ir.Reg Ir.IRRegister.AX))
        body.Add(Ir.Ret)

    let mutable stackSize = pseudos.Count * 4
    if stackSize % 16 <> 0 then
        stackSize <- stackSize + (16 - (stackSize % 16))

    if stackSize > 0 then
        body.Insert(0, Ir.AllocateStack stackSize)

    { Function = { Name = func.Name; Body = body |> Seq.toList } }
