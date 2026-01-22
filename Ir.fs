module Ir

type IRUnaryOperator =
    | Neg
    | Not

type IRBinaryOperator =
    | Add
    | Sub
    | Mul

type IRRegister =
    | AX
    | R10
    | DX

type IRCondCode =
    | E
    | NE
    | G
    | GE
    | L
    | LE

type IROperand =
    | Imm of int
    | Reg of IRRegister
    | Pseudo of string
    | Stack of int

type IRInstruction =
    | Mov of IROperand * IROperand
    | Unary of IRUnaryOperator * IROperand
    | Binary of IRBinaryOperator * IROperand * IROperand
    | Cmp of IROperand * IROperand
    | Idiv of IROperand
    | Cdq
    | Jump of string
    | JumpCC of IRCondCode * string
    | SetCC of IRCondCode * IROperand
    | Label of string
    | AllocateStack of int
    | Ret

type IRFunction = { Name: string; Body: IRInstruction list }

type IRProgram = { Function: IRFunction }
