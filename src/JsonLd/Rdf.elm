module JsonLd.Rdf exposing
    ( Term(..)
    , Literal
    , Quad
    , Dataset
    , xsdString
    , rdfLangString
    , rdfType
    , rdfFirst
    , rdfRest
    , rdfNil
    )

{-| Core RDF data model types.

@docs Term, Literal, Quad, Dataset
@docs xsdString, rdfLangString, rdfType, rdfFirst, rdfRest, rdfNil

-}


{-| An RDF term — each value represents a node in the graph.
-}
type Term
    = Iri String
    | BlankNode String
    | LiteralTerm Literal


{-| An RDF literal with a value, datatype, and optional language tag.
The datatype is always present per W3C spec (defaults to xsd:string).
-}
type alias Literal =
    { value : String
    , datatype : String
    , language : Maybe String
    }


{-| A quad is a single directed edge in an RDF dataset.
-}
type alias Quad =
    { subject : Term
    , predicate : String
    , object : Term
    , graph : Maybe Term
    }


{-| An RDF dataset is a list of quads.
-}
type alias Dataset =
    List Quad


xsdString : String
xsdString =
    "http://www.w3.org/2001/XMLSchema#string"


rdfLangString : String
rdfLangString =
    "http://www.w3.org/1999/02/22-rdf-syntax-ns#langString"


rdfType : String
rdfType =
    "http://www.w3.org/1999/02/22-rdf-syntax-ns#type"


rdfFirst : String
rdfFirst =
    "http://www.w3.org/1999/02/22-rdf-syntax-ns#first"


rdfRest : String
rdfRest =
    "http://www.w3.org/1999/02/22-rdf-syntax-ns#rest"


rdfNil : String
rdfNil =
    "http://www.w3.org/1999/02/22-rdf-syntax-ns#nil"
