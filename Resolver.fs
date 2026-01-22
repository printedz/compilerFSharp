module Resolver

open System.Collections.Generic
open Ast

let mutable private tempCounter = 0

let private makeTemporary () =
    let name = sprintf "t%d" tempCounter
    tempCounter <- tempCounter + 1
    name

let rec private resolveExp (exp: Exp) (variableMap: Dictionary<string, string>) : Exp =
    match exp with
    | Constant v -> Constant v
    | Var name ->
        match variableMap.TryGetValue(name) with
        | true, resolved -> Var resolved
        | _ -> failwith "Undeclared variable!"
    | Unary (op, expr) -> Unary(op, resolveExp expr variableMap)
    | Binary (op, left, right) ->
        Binary(op, resolveExp left variableMap, resolveExp right variableMap)
    | Assignment (lhs, rhs) ->
        match lhs with
        | Var _ ->
            let lhsResolved = resolveExp lhs variableMap
            let rhsResolved = resolveExp rhs variableMap
            Assignment(lhsResolved, rhsResolved)
        | _ -> failwith "Invalid lvalue!"
    | Conditional (cond, thenExpr, elseExpr) ->
        Conditional(
            resolveExp cond variableMap,
            resolveExp thenExpr variableMap,
            resolveExp elseExpr variableMap)

let private resolveDeclaration (decl: Declaration) (variableMap: Dictionary<string, string>) : Declaration =
    if variableMap.ContainsKey(decl.Name) then
        failwith "Resolver error: duplicate variable declaration"
    let uniqueName = makeTemporary ()
    variableMap.[decl.Name] <- uniqueName
    let initExpr = decl.Init |> Option.map (fun e -> resolveExp e variableMap)
    { Name = uniqueName; Init = initExpr }

let rec private resolveStatement (stmt: Statement) (variableMap: Dictionary<string, string>) : Statement =
    match stmt with
    | Return expr -> Return(resolveExp expr variableMap)
    | IfStatement (cond, thenStmt, elseStmt) ->
        let condition = resolveExp cond variableMap
        let thenResolved = resolveStatement thenStmt variableMap
        let elseResolved = elseStmt |> Option.map (fun s -> resolveStatement s variableMap)
        IfStatement(condition, thenResolved, elseResolved)
    | ExpressionStatement expr -> ExpressionStatement(resolveExp expr variableMap)
    | EmptyStatement -> EmptyStatement
    | CompoundStatement block ->
        CompoundStatement(resolveBlock block (Dictionary<string, string>(variableMap)))

and private resolveBlockItem (item: BlockItem) (variableMap: Dictionary<string, string>) : BlockItem =
    match item with
    | DeclarationItem decl -> DeclarationItem(resolveDeclaration decl variableMap)
    | TypedefItem td -> TypedefItem td
    | StatementItem stmt -> StatementItem(resolveStatement stmt variableMap)

and private resolveBlock (block: Block) (variableMap: Dictionary<string, string>) : Block =
    let items = block.Items |> List.map (fun item -> resolveBlockItem item variableMap)
    { Items = items }

let resolve (program: Program) : Program =
    let variableMap = Dictionary<string, string>()
    let body = resolveBlock program.Function.Body variableMap
    { Function = { Name = program.Function.Name; Body = body } }
