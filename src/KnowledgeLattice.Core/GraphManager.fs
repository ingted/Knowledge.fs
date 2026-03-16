namespace KnowledgeLattice.Core

open FSharp.FGL
open FSharp.FGL.Directed
open System.Collections.Generic

type KnowledgeGraphState = {
    Graph: Graph<int, KnowledgeNode, KnowledgeEdge>
    IdMap: Map<string, int>
    ReverseIdMap: Map<int, string>
    NextVertexId: int
}

module GraphManager =
    
    let empty : KnowledgeGraphState = {
        Graph = Graph.empty
        IdMap = Map.empty
        ReverseIdMap = Map.empty
        NextVertexId = 1
    }

    let private getOrAddVertexId (id: string) (state: KnowledgeGraphState) =
        match state.IdMap.TryFind id with
        | Some vid -> vid, state
        | None ->
            let vid = state.NextVertexId
            let newState = {
                state with
                    IdMap = state.IdMap.Add(id, vid)
                    ReverseIdMap = state.ReverseIdMap.Add(vid, id)
                    NextVertexId = vid + 1
            }
            vid, newState

    let upsertNode (node: KnowledgeNode) (state: KnowledgeGraphState) =
        let vid, stateWithId = getOrAddVertexId node.Id state
        
        let g = stateWithId.Graph
        let g1 = 
            if Vertices.contains vid g then Vertices.remove vid g else g
        
        // Passing tuple as per inference from error message
        let g2 = Vertices.add (vid, node) g1
        
        { stateWithId with Graph = g2 }

    let upsertEdge (edge: KnowledgeEdge) (state: KnowledgeGraphState) =
        match state.IdMap.TryFind edge.SourceId, state.IdMap.TryFind edge.TargetId with
        | Some srcVid, Some tgtVid ->
            // Passing tuple
            let g = Edges.add (srcVid, tgtVid, edge) state.Graph
            { state with Graph = g }
        | _ -> state 

    let upsertKnowledge (nodes: KnowledgeNode list) (edges: KnowledgeEdge list) (state: KnowledgeGraphState) =
        let s1 = nodes |> List.fold (fun s n -> upsertNode n s) state
        let s2 = edges |> List.fold (fun s e -> upsertEdge e s) s1
        s2

    type SerializedGraph = {
        Nodes: KnowledgeNode list
        Edges: KnowledgeEdge list
    }

    let toSerialized (state: KnowledgeGraphState) =
        let nodes = 
            state.ReverseIdMap 
            |> Map.toList 
            |> List.choose (fun (vid, _) -> 
                if Vertices.contains vid state.Graph then
                    // Tuple match (vid, label)
                    match Vertices.find vid state.Graph with
                    | (_, label) -> Some label
                else None
            )
        
        let edges = 
             Edges.toEdgeList state.Graph 
             |> Seq.map (fun (_, _, e) -> e) 
             |> Seq.toList
            
        { Nodes = nodes; Edges = edges }

    let fromSerialized (data: SerializedGraph) =
        upsertKnowledge data.Nodes data.Edges empty
