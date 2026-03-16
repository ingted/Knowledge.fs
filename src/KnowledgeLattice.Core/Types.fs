namespace KnowledgeLattice.Core

open System

type ConfidenceScore = float // 0.0 (Guess) -> 1.0 (Certain)

type SemanticVector = Set<string> 

type EntityType =
    | Module
    | Class
    | Interface
    | Function
    | DUCase
    | Record
    | Union
    | Value
    | Other of string

type NodeType =
    | CodeEntity of EntityType // From FCS
    | DomainConcept            // From LLM
    | MessageProtocol          // From Akka.NET analysis

type KnowledgeNode = {
    Id: string                 
    Label: string              
    Type: NodeType
    Semantics: SemanticVector  
    Description: string        
    Confidence: ConfidenceScore
    SourceLocation: string option 
    Version: int               
}

type RelationType =
    // Hard Dependencies
    | Calls                    
    | Inherits                 
    | Contains                 
    
    // Soft/Implicit Dependencies
    | SendsMessage             
    | HandlesMessage           
    | DataFlowsTo              
    
    // Domain Mapping
    | ImplementsConcept        
    | BelongsToBundle 
    
    | OtherRelation of string

type KnowledgeEdge = {
    SourceId: string
    TargetId: string
    Relation: RelationType
    Weight: float              
    Reasoning: string          
}