module Ast

type TokenType =
    | INT_KEYWORD = 0
    | VOID_KEYWORD = 1
    | RETURN_KEYWORD = 2
    | IF_KEYWORD = 3
    | ELSE_KEYWORD = 4
    | TYPEDEF_KEYWORD = 5
    | IDENTIFIER = 6
    | CONSTANT = 7
    | TILDE = 8
    | BANG = 9
    | DECREMENT = 10
    | HYPHEN = 11
    | PLUS = 12
    | STAR = 13
    | SLASH = 14
    | PERCENT = 15
    | EXCLAMATION = 16
    | DOUBLEAND = 17
    | DOUBLEBAR = 18
    | TWOEQUAL = 19
    | EQUAL = 20
    | NOTEQUAL = 21
    | LESSTHAN = 22
    | GREATERTHAN = 23
    | LESSEQUALTHAN = 24
    | GREATEREQUALTHAN = 25
    | OPEN_PAREN = 26
    | CLOSE_PAREN = 27
    | OPEN_BRACE = 28
    | CLOSE_BRACE = 29
    | QUESTION = 30
    | COLON = 31
    | SEMICOLON = 32

type Token = { Type: TokenType; Value: string }

type UnaryOperator =
    | Complement
    | Negate
    | Not

type BinaryOperator =
    | Add
    | Subtract
    | Multiply
    | Divide
    | Remainder
    | And
    | Or
    | Equal
    | NotEqual
    | LessThan
    | LessOrEqual
    | GreaterThan
    | GreaterOrEqual

type Exp =
    | Constant of int
    | Var of string
    | Unary of UnaryOperator * Exp
    | Binary of BinaryOperator * Exp * Exp
    | Assignment of Exp * Exp
    | Conditional of Exp * Exp * Exp

type Declaration = { Name: string; Init: Exp option }

type Typedef = { Name: string; BaseType: string }

type Statement =
    | Return of Exp
    | ExpressionStatement of Exp
    | IfStatement of Exp * Statement * Statement option
    | EmptyStatement
    | CompoundStatement of Block

and BlockItem =
    | DeclarationItem of Declaration
    | TypedefItem of Typedef
    | StatementItem of Statement

and Block = { Items: BlockItem list }

type Function = { Name: string; Body: Block }

type Program = { Function: Function }
