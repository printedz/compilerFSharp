open System
open System.Diagnostics
open System.IO
open System.Runtime.InteropServices

let printUsage () =
    printfn "Uso: compiler [opciones] <archivo.c>"
    printfn "Opciones:"
    printfn "  --lex      Detenerse despues del analisis lexico"
    printfn "  --parse    Detenerse despues del analisis sintactico"
    printfn "  --codegen  Detenerse despues de la generacion de codigo"
    printfn "  --ir       Mostrar IR intermedio y detenerse"
    printfn "  --tacky    Ejecutar etapa IR y detenerse"
    printfn "  --validate Ejecutar el resolvedor y detenerse"

let readFile (path: string) =
    File.ReadAllText(path)

let writeFile (path: string) (content: string) =
    File.WriteAllText(path, content)

let createExecutable assemblyFile outputFile =
    let isMac = RuntimeInformation.IsOSPlatform(OSPlatform.OSX)
    let args =
        if isMac then
            sprintf "-arch x86_64 %s -o %s" assemblyFile outputFile
        else
            sprintf "%s -o %s" assemblyFile outputFile

    printfn "Ejecutando linker: gcc %s" args

    let psi = ProcessStartInfo("gcc", args)
    psi.UseShellExecute <- false
    psi.RedirectStandardError <- true
    psi.RedirectStandardOutput <- true

    use proc = Process.Start(psi)
    let stdout = proc.StandardOutput.ReadToEnd()
    let stderr = proc.StandardError.ReadToEnd()
    proc.WaitForExit()

    if not (String.IsNullOrWhiteSpace(stdout)) then
        printf "%s" stdout
    if not (String.IsNullOrWhiteSpace(stderr)) then
        eprintf "%s" stderr

    if proc.ExitCode <> 0 then
        eprintfn "Error: GCC fallo con codigo %d" proc.ExitCode
        Environment.Exit(1)
    else
        if File.Exists(outputFile) then
            printfn "Ejecutable creado exitosamente: %s" outputFile
        else
            eprintfn "Error: GCC termino bien pero no veo el archivo %s" outputFile

[<EntryPoint>]
let main argv =
    if argv.Length < 1 then
        printUsage ()
        0
    else
        let mutable fileName = ""
        let mutable lexOnly = false
        let mutable parseOnly = false
        let mutable codegenOnly = false
        let mutable irOnly = false
        let mutable tackyOnly = false
        let mutable validateOnly = false

        for arg in argv do
            match arg with
            | "--lex" -> lexOnly <- true
            | "--parse" -> parseOnly <- true
            | "--codegen" -> codegenOnly <- true
            | "--ir" -> irOnly <- true
            | "--tacky" -> tackyOnly <- true
            | "--validate" -> validateOnly <- true
            | _ when arg.StartsWith("-") ->
                eprintfn "Error: Opcion desconocida %s" arg
                Environment.Exit(1)
            | _ -> fileName <- arg

        if String.IsNullOrWhiteSpace(fileName) then
            eprintfn "Error: No se proporciono un archivo de entrada."
            1
        else
            try
                let content = readFile fileName

                let tokens = Lexer.tokenize content
                if lexOnly then
                    for t in tokens do
                        printfn "%d : %s" (int t.Type) t.Value
                    0
                else
                    let parser = Parser.Parser(tokens)
                    let ast = parser.ParseProgram()

                    if parseOnly then
                        printfn "%s" (AstPrinter.print ast)
                        0
                    else
                        let resolved = Resolver.resolve ast

                        if validateOnly then
                            0
                        elif irOnly || tackyOnly then
                            let ir = Lowering.toIR resolved
                            printfn "%s" (IrPrinter.print ir)
                            0
                        else
                            let assembly = Codegen.generateFromAst resolved
                            if codegenOnly then
                                printfn "%s" assembly
                                0
                            else
                                let baseName = Path.GetFileNameWithoutExtension(fileName)
                                let outDir =
                                    match Path.GetDirectoryName(fileName) with
                                    | null -> "."
                                    | "" -> "."
                                    | dir -> dir
                                let assemblyFileName = Path.Combine(outDir, baseName + ".s")
                                let mutable outputFileName = Path.Combine(outDir, baseName)

                                if RuntimeInformation.IsOSPlatform(OSPlatform.Windows) then
                                    outputFileName <- outputFileName + ".exe"

                                writeFile assemblyFileName assembly
                                createExecutable assemblyFileName outputFileName
                                0
            with ex ->
                eprintfn "Error durante la compilacion: %s" ex.Message
                1
