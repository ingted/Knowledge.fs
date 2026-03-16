namespace KnowledgeLattice.Core

open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.Symbols
open FSharp.Compiler.Text
open System.IO
open System.Text.Json

module FCSWrapper =
    
    type ParsedFunction = {
        Name: string
        Signature: string
        PatternsMatched: string list
    }

    type ParsedType = {
        Name: string
        Kind: string 
        Cases: string list 
    }

    type ParsedModule = {
        Name: string
        Types: ParsedType list
        Functions: ParsedFunction list
    }
    
    type ParseResult = {
        Modules: ParsedModule list
    }

    let private checker = FSharpChecker.Create()

    let extractData (checkResults: FSharpCheckFileResults) =
        let rec traverse (entity: FSharpEntity) =
            if entity.IsNamespace || entity.IsFSharpModule then
                let subContainers = entity.NestedEntities |> Seq.collect traverse |> Seq.toList
                
                let types = 
                    entity.NestedEntities 
                    |> Seq.filter (fun e -> not e.IsFSharpModule && not e.IsNamespace)
                    |> Seq.map (fun e -> 
                        let kind = if e.IsFSharpUnion then "DU" elif e.IsFSharpRecord then "Record" elif e.IsInterface then "Interface" else "Class"
                        let cases = if e.IsFSharpUnion then e.UnionCases |> Seq.map (fun c -> c.Name) |> Seq.toList else []
                        { Name = e.DisplayName; Kind = kind; Cases = cases }
                    ) |> Seq.toList
                
                let functions = 
                    entity.MembersFunctionsAndValues 
                    |> Seq.map (fun m -> 
                        { Name = m.DisplayName; Signature = m.FullType.Format(FSharpDisplayContext.Empty); PatternsMatched = [] }
                    ) |> Seq.toList

                let currentContainer = { Name = entity.DisplayName; Types = types; Functions = functions }
                currentContainer :: subContainers
            else
                []

        checkResults.PartialAssemblySignature.Entities
        |> Seq.collect traverse
        |> Seq.toList

    let parseSource (filePath: string) : Async<string> = async {
        if not (File.Exists filePath) then
             return JsonSerializer.Serialize({ Modules = [] })
        else
            try
                let sourceText = SourceText.ofString (File.ReadAllText filePath)
                // Assuming script for single file analysis for simplicity
                let! projOptions, _ = checker.GetProjectOptionsFromScript(filePath, sourceText)
                
                let! (parseRes, checkRes) = checker.ParseAndCheckFileInProject(filePath, 0, sourceText, projOptions)
                
                match checkRes with
                | FSharpCheckFileAnswer.Aborted -> return JsonSerializer.Serialize({ Modules = [] })
                | FSharpCheckFileAnswer.Succeeded(res) ->
                    let modules = extractData res
                    let result = { Modules = modules }
                    return JsonSerializer.Serialize(result)
            with ex ->
                // In a real scenario, we should log this error
                return JsonSerializer.Serialize({ Modules = [] })
    }