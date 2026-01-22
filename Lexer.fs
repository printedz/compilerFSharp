module Lexer

open System
open System.Text.RegularExpressions
open Ast

type TokenDefinition = { Type: TokenType; Pattern: Regex }

let private tokenDefinitions =
    [ { Type = TokenType.INT_KEYWORD; Pattern = Regex("^int\\b") }
      { Type = TokenType.VOID_KEYWORD; Pattern = Regex("^void\\b") }
      { Type = TokenType.RETURN_KEYWORD; Pattern = Regex("^return\\b") }
      { Type = TokenType.IF_KEYWORD; Pattern = Regex("^if\\b") }
      { Type = TokenType.ELSE_KEYWORD; Pattern = Regex("^else\\b") }
      { Type = TokenType.TYPEDEF_KEYWORD; Pattern = Regex("^typedef\\b") }
      { Type = TokenType.IDENTIFIER; Pattern = Regex("^[a-zA-Z_]\\w*\\b") }
      { Type = TokenType.CONSTANT; Pattern = Regex("^[0-9]+\\b") }
      { Type = TokenType.DOUBLEAND; Pattern = Regex("^&&") }
      { Type = TokenType.DOUBLEBAR; Pattern = Regex("^\\|\\|") }
      { Type = TokenType.TWOEQUAL; Pattern = Regex("^==") }
      { Type = TokenType.EQUAL; Pattern = Regex("^=") }
      { Type = TokenType.NOTEQUAL; Pattern = Regex("^!=") }
      { Type = TokenType.LESSEQUALTHAN; Pattern = Regex("^<=") }
      { Type = TokenType.GREATEREQUALTHAN; Pattern = Regex("^>=") }
      { Type = TokenType.LESSTHAN; Pattern = Regex("^<") }
      { Type = TokenType.GREATERTHAN; Pattern = Regex("^>") }
      { Type = TokenType.TILDE; Pattern = Regex("^~") }
      { Type = TokenType.BANG; Pattern = Regex("^!") }
      { Type = TokenType.DECREMENT; Pattern = Regex("^--") }
      { Type = TokenType.HYPHEN; Pattern = Regex("^-") }
      { Type = TokenType.PLUS; Pattern = Regex("^\\+") }
      { Type = TokenType.STAR; Pattern = Regex("^\\*") }
      { Type = TokenType.SLASH; Pattern = Regex("^/") }
      { Type = TokenType.PERCENT; Pattern = Regex("^%") }
      { Type = TokenType.OPEN_PAREN; Pattern = Regex("^\\(") }
      { Type = TokenType.CLOSE_PAREN; Pattern = Regex("^\\)") }
      { Type = TokenType.OPEN_BRACE; Pattern = Regex("^\\{") }
      { Type = TokenType.CLOSE_BRACE; Pattern = Regex("^\\}") }
      { Type = TokenType.QUESTION; Pattern = Regex("^\\?") }
      { Type = TokenType.COLON; Pattern = Regex("^:") }
      { Type = TokenType.SEMICOLON; Pattern = Regex("^;") } ]

let tokenize (input: string) : Token list =
    let text =
        if input.Length > 0 && input.[0] = '\uFEFF' then
            input.Substring(1)
        else
            input

    let tokens = ResizeArray<Token>()
    let mutable position = 0

    while position < text.Length do
        if Char.IsWhiteSpace(text.[position]) then
            position <- position + 1
        elif text.[position] = '#' then
            while position < text.Length && text.[position] <> '\n' do
                position <- position + 1
        elif position + 1 < text.Length && text.[position] = '/' && text.[position + 1] = '/' then
            position <- position + 2
            while position < text.Length && text.[position] <> '\n' do
                position <- position + 1
        elif position + 1 < text.Length && text.[position] = '/' && text.[position + 1] = '*' then
            position <- position + 2
            let mutable doneComment = false
            while position + 1 < text.Length && not doneComment do
                if text.[position] = '*' && text.[position + 1] = '/' then
                    position <- position + 2
                    doneComment <- true
                else
                    position <- position + 1
        else
            let remaining = text.Substring(position)
            let mutable matched = false
            let mutable bestType = TokenType.INT_KEYWORD
            let mutable bestValue = ""

            for def in tokenDefinitions do
                let m = def.Pattern.Match(remaining)
                if m.Success then
                    let value = m.Value
                    if value.Length > bestValue.Length then
                        matched <- true
                        bestType <- def.Type
                        bestValue <- value

            if not matched then
                failwithf "Lexical error: Unexpected character at position %d" position

            tokens.Add({ Type = bestType; Value = bestValue })
            position <- position + bestValue.Length

    tokens |> List.ofSeq
