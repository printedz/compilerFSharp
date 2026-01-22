module Parser

open Ast

let private precedence tokenType =
    match tokenType with
    | TokenType.EQUAL -> 1
    | TokenType.QUESTION -> 2
    | TokenType.DOUBLEBAR -> 3
    | TokenType.DOUBLEAND -> 4
    | TokenType.TWOEQUAL
    | TokenType.NOTEQUAL -> 5
    | TokenType.LESSTHAN
    | TokenType.LESSEQUALTHAN
    | TokenType.GREATERTHAN
    | TokenType.GREATEREQUALTHAN -> 6
    | TokenType.PLUS
    | TokenType.HYPHEN -> 7
    | TokenType.STAR
    | TokenType.SLASH
    | TokenType.PERCENT -> 8
    | _ -> -1

let private tokenToBinaryOperator tokenType =
    match tokenType with
    | TokenType.PLUS -> BinaryOperator.Add
    | TokenType.HYPHEN -> BinaryOperator.Subtract
    | TokenType.STAR -> BinaryOperator.Multiply
    | TokenType.SLASH -> BinaryOperator.Divide
    | TokenType.PERCENT -> BinaryOperator.Remainder
    | TokenType.DOUBLEBAR -> BinaryOperator.Or
    | TokenType.DOUBLEAND -> BinaryOperator.And
    | TokenType.TWOEQUAL -> BinaryOperator.Equal
    | TokenType.NOTEQUAL -> BinaryOperator.NotEqual
    | TokenType.LESSTHAN -> BinaryOperator.LessThan
    | TokenType.LESSEQUALTHAN -> BinaryOperator.LessOrEqual
    | TokenType.GREATERTHAN -> BinaryOperator.GreaterThan
    | TokenType.GREATEREQUALTHAN -> BinaryOperator.GreaterOrEqual
    | _ -> failwith "Syntax error: Unsupported binary operator"

type Parser(tokens: Token list) =
    let tokens = tokens |> List.toArray
    let mutable position = 0

    member private _.Peek() =
        if position >= tokens.Length then
            failwith "Syntax error: Unexpected end of file"
        tokens.[position]

    member private _.Take() =
        if position >= tokens.Length then
            failwith "Syntax error: Unexpected end of file"
        let t = tokens.[position]
        position <- position + 1
        t

    member private this.Expect(expectedType: TokenType) =
        let actual = this.Take()
        if actual.Type <> expectedType then
            failwithf "Syntax error: Expected token type %d" (int expectedType)

    member private this.ParseFunction() =
        this.Expect(TokenType.INT_KEYWORD)

        let id = this.Take()
        if id.Type <> TokenType.IDENTIFIER then
            failwith "Error: Expected function name"

        this.Expect(TokenType.OPEN_PAREN)
        if this.Peek().Type <> TokenType.VOID_KEYWORD then
            failwith "Syntax error: expected 'void' in parameter list"
        this.Take() |> ignore
        this.Expect(TokenType.CLOSE_PAREN)

        let body = this.ParseBlock()

        { Name = id.Value; Body = body }

    member private this.ParseBlock() =
        this.Expect(TokenType.OPEN_BRACE)
        let items = ResizeArray<BlockItem>()
        while this.Peek().Type <> TokenType.CLOSE_BRACE do
            items.Add(this.ParseBlockItem())
        this.Expect(TokenType.CLOSE_BRACE)
        { Items = items |> Seq.toList }

    member private this.ParseBlockItem() =
        if this.Peek().Type = TokenType.TYPEDEF_KEYWORD then
            TypedefItem(this.ParseTypedef())
        elif this.Peek().Type = TokenType.INT_KEYWORD then
            DeclarationItem(this.ParseDeclaration())
        else
            StatementItem(this.ParseStatement())

    member private this.ParseTypedef() =
        this.Expect(TokenType.TYPEDEF_KEYWORD)
        this.Expect(TokenType.INT_KEYWORD)
        let id = this.Take()
        if id.Type <> TokenType.IDENTIFIER then
            failwith "Error: Expected identifier in typedef"
        this.Expect(TokenType.SEMICOLON)
        { Name = id.Value; BaseType = "int" }

    member private this.ParseDeclaration() =
        this.Expect(TokenType.INT_KEYWORD)
        let id = this.Take()
        if id.Type <> TokenType.IDENTIFIER then
            failwith "Error: Expected identifier in declaration"
        let initExpr =
            if this.Peek().Type = TokenType.EQUAL then
                this.Take() |> ignore
                Some(this.ParseExp())
            else
                None
        this.Expect(TokenType.SEMICOLON)
        { Name = id.Value; Init = initExpr }

    member private this.ParseStatement() =
        if this.Peek().Type = TokenType.RETURN_KEYWORD then
            this.ParseReturn()
        elif this.Peek().Type = TokenType.IF_KEYWORD then
            this.ParseIfStatement()
        elif this.Peek().Type = TokenType.OPEN_BRACE then
            CompoundStatement(this.ParseBlock())
        elif this.Peek().Type = TokenType.SEMICOLON then
            this.Take() |> ignore
            EmptyStatement
        else
            let e = this.ParseExp()
            this.Expect(TokenType.SEMICOLON)
            ExpressionStatement e

    member private this.ParseIfStatement() =
        this.Expect(TokenType.IF_KEYWORD)
        this.Expect(TokenType.OPEN_PAREN)
        let condition = this.ParseExp()
        this.Expect(TokenType.CLOSE_PAREN)
        let thenStmt = this.ParseStatement()
        let elseStmt =
            if this.Peek().Type = TokenType.ELSE_KEYWORD then
                this.Take() |> ignore
                Some(this.ParseStatement())
            else
                None
        IfStatement(condition, thenStmt, elseStmt)

    member private this.ParseReturn() =
        this.Expect(TokenType.RETURN_KEYWORD)
        let expr = this.ParseExp()
        this.Expect(TokenType.SEMICOLON)
        Return expr

    member private this.ParseExp() =
        this.ParseExpWithPrecedence(0)

    member private this.ParseExpWithPrecedence(minPrec: int) =
        let mutable left = this.ParseUnary()
        let mutable next = this.Peek()
        let mutable prec = precedence next.Type
        while prec >= minPrec do
            if next.Type = TokenType.EQUAL then
                this.Take() |> ignore
                let right = this.ParseExpWithPrecedence(prec)
                left <- Assignment(left, right)
            elif next.Type = TokenType.QUESTION then
                this.Take() |> ignore
                let middle = this.ParseExpWithPrecedence(0)
                this.Expect(TokenType.COLON)
                let right = this.ParseExpWithPrecedence(prec)
                left <- Conditional(left, middle, right)
            else
                let opTok = this.Take()
                let right = this.ParseExpWithPrecedence(prec + 1)
                left <- Binary(tokenToBinaryOperator opTok.Type, left, right)
            next <- this.Peek()
            prec <- precedence next.Type
        left

    member private this.ParseUnary() =
        let next = this.Peek()
        if next.Type = TokenType.HYPHEN
           || next.Type = TokenType.TILDE
           || next.Type = TokenType.BANG
           || next.Type = TokenType.EXCLAMATION then
            let opTok = this.Take()
            let inner = this.ParseUnary()
            if opTok.Type = TokenType.HYPHEN then
                Unary(UnaryOperator.Negate, inner)
            elif opTok.Type = TokenType.TILDE then
                Unary(UnaryOperator.Complement, inner)
            else
                Unary(UnaryOperator.Not, inner)
        else
            this.ParseFactor()

    member private this.ParseFactor() =
        let next = this.Peek()
        if next.Type = TokenType.CONSTANT then
            let t = this.Take()
            Constant(int t.Value)
        elif next.Type = TokenType.IDENTIFIER then
            let t = this.Take()
            Var t.Value
        elif next.Type = TokenType.OPEN_PAREN then
            this.Take() |> ignore
            let inner = this.ParseExp()
            this.Expect(TokenType.CLOSE_PAREN)
            inner
        else
            failwith "Syntax error: Malformed factor"

    member this.ParseProgram() =
        let func = this.ParseFunction()
        if position < tokens.Length then
            failwith "Syntax error: Extra content at the end of file"
        { Function = func }
