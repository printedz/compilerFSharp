module AstPrinter

open System
open Ast

let private indentStr indent = String(' ', indent * 2)

let rec private printExp (exp: Exp) indent =
    match exp with
    | Constant v -> sprintf "%sConstant(%d)" (indentStr indent) v
    | Var name -> sprintf "%sVar(\"%s\")" (indentStr indent) name
    | Unary (op, inner) ->
        let opStr =
            match op with
            | UnaryOperator.Complement -> "Complement"
            | UnaryOperator.Negate -> "Negate"
            | UnaryOperator.Not -> "LogicalNot"
        sprintf "%sUnary(%s,\n%s\n%s)" (indentStr indent) opStr (printExp inner (indent + 1)) (indentStr indent)
    | Binary (op, left, right) ->
        let opStr =
            match op with
            | BinaryOperator.Add -> "Add"
            | BinaryOperator.Subtract -> "Sub"
            | BinaryOperator.Multiply -> "Mul"
            | BinaryOperator.Divide -> "Div"
            | BinaryOperator.Remainder -> "Mod"
            | BinaryOperator.And -> "And"
            | BinaryOperator.Or -> "Or"
            | BinaryOperator.Equal -> "Equal"
            | BinaryOperator.NotEqual -> "NotEqual"
            | BinaryOperator.LessThan -> "LessThan"
            | BinaryOperator.LessOrEqual -> "LessOrEqual"
            | BinaryOperator.GreaterThan -> "GreaterThan"
            | BinaryOperator.GreaterOrEqual -> "GreaterOrEqual"
        sprintf "%sBinary(%s,\n%s,\n%s\n%s)" (indentStr indent) opStr (printExp left (indent + 1)) (printExp right (indent + 1)) (indentStr indent)
    | Assignment (lhs, rhs) ->
        sprintf "%sAssignment(\n%s,\n%s\n%s)" (indentStr indent) (printExp lhs (indent + 1)) (printExp rhs (indent + 1)) (indentStr indent)
    | Conditional (cond, thenExpr, elseExpr) ->
        sprintf "%sConditional(\n%s,\n%s,\n%s\n%s)" (indentStr indent) (printExp cond (indent + 1)) (printExp thenExpr (indent + 1)) (printExp elseExpr (indent + 1)) (indentStr indent)

let rec private printStatement (statement: Statement) indent =
    match statement with
    | Return expr ->
        sprintf "%sReturn(\n%s\n%s)" (indentStr indent) (printExp expr (indent + 1)) (indentStr indent)
    | ExpressionStatement expr ->
        sprintf "%sExpressionStatement(\n%s\n%s)" (indentStr indent) (printExp expr (indent + 1)) (indentStr indent)
    | IfStatement (condition, thenStmt, elseStmt) ->
        let ind = indentStr indent
        let thenText = printStatement thenStmt (indent + 2)
        let elseText =
            match elseStmt with
            | Some stmt -> sprintf ",\n%s  else=\n%s" ind (printStatement stmt (indent + 2))
            | None -> ""
        sprintf "%sIfStatement(\n%s  condition=\n%s,\n%s  then=\n%s%s\n%s)" ind ind (printExp condition (indent + 2)) ind thenText elseText ind
    | EmptyStatement ->
        sprintf "%sEmptyStatement()" (indentStr indent)
    | CompoundStatement block ->
        let ind = indentStr indent
        sprintf "%sCompound(\n%s\n%s)" ind (printBlock block (indent + 1)) ind

and private printBlockItem (item: BlockItem) indent =
    match item with
    | DeclarationItem decl ->
        let ind = indentStr indent
        match decl.Init with
        | Some initExpr ->
            sprintf "%sDeclaration(\n%s  name=\"%s\",\n%s  init=\n%s\n%s)" ind ind decl.Name ind (printExp initExpr (indent + 2)) ind
        | None ->
            sprintf "%sDeclaration(\n%s  name=\"%s\"\n%s)" ind ind decl.Name ind
    | TypedefItem td ->
        let ind = indentStr indent
        sprintf "%sTypedef(\n%s  name=\"%s\",\n%s  baseType=\"%s\"\n%s)" ind ind td.Name ind td.BaseType ind
    | StatementItem stmt ->
        printStatement stmt indent

and private printBlock (block: Block) indent =
    let ind = indentStr indent
    let itemsText =
        block.Items
        |> List.mapi (fun i item ->
            let suffix = if i + 1 < block.Items.Length then "," else ""
            sprintf "%s%s" (printBlockItem item (indent + 2)) suffix)
        |> String.concat "\n"
    sprintf "%sBlock(\n%s  items=[\n%s\n%s  ]\n%s)" ind ind itemsText ind ind

let private printFunction (func: Function) indent =
    let ind = indentStr indent
    sprintf "%sFunction(\n%s  name=\"%s\",\n%s  body=\n%s\n%s)" ind ind func.Name ind (printBlock func.Body (indent + 1)) ind

let print (program: Program) =
    sprintf "Program(\n%s\n)" (printFunction program.Function 1)
