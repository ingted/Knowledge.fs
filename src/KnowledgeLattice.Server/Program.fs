module Program

open System
open System.IO
open System.Text.Json
open System.Text.Json.Serialization
open KnowledgeLattice.Core
open KnowledgeLattice.Core.Types
open KnowledgeLattice.Core.GraphManager
open KnowledgeLattice.Core.FCSWrapper

// JSON-RPC Types
type JsonRpcRequest = {
    [<JsonPropertyName("jsonrpc")>] JsonRpc: string
    [<JsonPropertyName("method")>] Method: string
    [<JsonPropertyName("params")>] Params: JsonElement option
    [<JsonPropertyName("id")>] Id: JsonElement option 
}

type JsonRpcResponse<'T> = {
    [<JsonPropertyName("jsonrpc")>] JsonRpc: string
    [<JsonPropertyName("result")>] Result: 'T
    [<JsonPropertyName("id")>] Id: JsonElement option
}

type JsonRpcError = {
    [<JsonPropertyName("code")>] Code: int
    [<JsonPropertyName("message")>] Message: string
}

type JsonRpcErrorResponse = {
    [<JsonPropertyName("jsonrpc")>] JsonRpc: string
    [<JsonPropertyName("error")>] Error: JsonRpcError
    [<JsonPropertyName("id")>] Id: JsonElement option
}

type ToolDescription = {
    [<JsonPropertyName("name")>] Name: string
    [<JsonPropertyName("description")>] Description: string
    [<JsonPropertyName("inputSchema")>] InputSchema: obj
}

type CallToolParams = {
    [<JsonPropertyName("name")>] Name: string
    [<JsonPropertyName("arguments")>] Arguments: JsonElement
}

// Global State
let mutable graphState = GraphManager.empty

let writeResponse (response: obj) =
    let options = JsonSerializerOptions()
    options.PropertyNamingPolicy <- JsonNamingPolicy.CamelCase
    let json = JsonSerializer.Serialize(response, options)
    Console.WriteLine(json)

let writeError (id: JsonElement option) (code: int) (msg: string) =
    let err = {
        JsonRpc = "2.0"
        Error = { Code = code; Message = msg }
        Id = id
    }
    writeResponse err

let handleInitialize (id: JsonElement option) =
    let response = {
        JsonRpc = "2.0"
        Id = id
        Result = {|
            protocolVersion = "2024-11-05"
            capabilities = {| tools = obj() |}
            serverInfo = {| name = "knowledge-lattice"; version = "1.0.0" |}
        |}
    }
    writeResponse response

let handleListTools (id: JsonElement option) =
    let tools = [
        {
            Name = "parse_source"
            Description = "Parse F# source code to extract structure (modules, types, functions)."
            InputSchema = {|
                ``type`` = "object"
                properties = {| path = {| ``type`` = "string" |} |}
                required = [| "path" |]
            |}
        }
        {
            Name = "upsert_knowledge"
            Description = "Insert or update knowledge nodes and edges in the graph."
            InputSchema = {|
                ``type`` = "object"
                properties = {|
                    nodes = {| ``type`` = "array"; items = {| ``type`` = "object" |} |}
                    edges = {| ``type`` = "array"; items = {| ``type`` = "object" |} |}
                |}
                required = [| "nodes"; "edges" |]
            |}
        }
        {
            Name = "query_graph"
            Description = "Query the knowledge graph (Placeholder)."
            InputSchema = {|
                ``type`` = "object"
                properties = {|
                    predicate = {| ``type`` = "string" |}
                |}
                required = [| "predicate" |]
            |}
        }
        {
            Name = "save_state"
            Description = "Save the knowledge graph state to a JSON file."
            InputSchema = {|
                ``type`` = "object"
                properties = {|
                    projectName = {| ``type`` = "string" |}
                |}
                required = [| "projectName" |]
            |}
        }
         {
            Name = "load_state"
            Description = "Load the knowledge graph state from a JSON file."
            InputSchema = {|
                ``type`` = "object"
                properties = {|
                    projectName = {| ``type`` = "string" |}
                |}
                required = [| "projectName" |]
            |}
        }
    ]
    
    let response = {
        JsonRpc = "2.0"
        Id = id
        Result = {| tools = tools |}
    }
    writeResponse response

let executeTool (id: JsonElement option) (name: string) (args: JsonElement) =
    match name with
    | "parse_source" ->
        let mutable prop = Unchecked.defaultof<JsonElement>
        if args.TryGetProperty("path", &prop) then
            let path = prop.GetString()
            let resultJson = FCSWrapper.parseSource path |> Async.RunSynchronously
            let response = {
                JsonRpc = "2.0"
                Id = id
                Result = {| content = [| {| ``type`` = "text"; text = resultJson |} |] |}
            }
            writeResponse response
        else
            writeError id -32602 "Missing path argument"

    | "upsert_knowledge" ->
        let options = JsonSerializerOptions(PropertyNamingPolicy = JsonNamingPolicy.CamelCase)
        let nodes = JsonSerializer.Deserialize<KnowledgeNode list>(args.GetProperty("nodes").GetRawText(), options)
        let edges = JsonSerializer.Deserialize<KnowledgeEdge list>(args.GetProperty("edges").GetRawText(), options)
        
        graphState <- GraphManager.upsertKnowledge nodes edges graphState
        
        let response = {
            JsonRpc = "2.0"
            Id = id
            Result = {| content = [| {| ``type`` = "text"; text = sprintf "Upserted %d nodes and %d edges." nodes.Length edges.Length |} |] |}
        }
        writeResponse response

    | "save_state" ->
        let name = args.GetProperty("projectName").GetString()
        let serialized = GraphManager.toSerialized graphState
        let json = JsonSerializer.Serialize(serialized, JsonSerializerOptions(WriteIndented = true))
        File.WriteAllText(name + ".json", json)
        let response = {
            JsonRpc = "2.0"
            Id = id
            Result = {| content = [| {| ``type`` = "text"; text = "State saved." |} |] |}
        }
        writeResponse response

    | "load_state" ->
        let name = args.GetProperty("projectName").GetString()
        if File.Exists(name + ".json") then
            let json = File.ReadAllText(name + ".json")
            let serialized = JsonSerializer.Deserialize<GraphManager.SerializedGraph>(json)
            graphState <- GraphManager.fromSerialized serialized
            let response = {
                JsonRpc = "2.0"
                Id = id
                Result = {| content = [| {| ``type`` = "text"; text = "State loaded." |} |] |}
            }
            writeResponse response
        else
            writeError id -32602 "File not found"

    | _ -> writeError id -32601 ("Tool not found: " + name)


let handleCallTool (id: JsonElement option) (paramsJson: JsonElement option) =
    match paramsJson with
    | None -> writeError id -32602 "Missing params"
    | Some p ->
        try
            let callParams = JsonSerializer.Deserialize<CallToolParams>(p.GetRawText(), JsonSerializerOptions(PropertyNamingPolicy = JsonNamingPolicy.CamelCase))
            executeTool id callParams.Name callParams.Arguments
        with ex ->
            writeError id -32603 ("Internal error: " + ex.Message)

[<EntryPoint>]
let main argv =
    let rec loop () =
        let line = Console.ReadLine()
        if isNull line then ()
        else
            try
                let options = JsonSerializerOptions(PropertyNamingPolicy = JsonNamingPolicy.CamelCase)
                let request = JsonSerializer.Deserialize<JsonRpcRequest>(line, options)
                
                match request.Method with
                | "initialize" -> handleInitialize request.Id
                | "notifications/initialized" -> () 
                | "tools/list" -> handleListTools request.Id
                | "tools/call" -> handleCallTool request.Id request.Params
                | _ -> () 
                
            with ex ->
                Console.Error.WriteLine("Error processing request: " + ex.Message)
            
            loop()
    
    loop()
    0