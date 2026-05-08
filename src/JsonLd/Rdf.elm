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


{-| `xsd:string` IRI — the default datatype for plain literals.
-}
xsdString : String
xsdString =
    "http://www.w3.org/2001/XMLSchema#string"


{-| `rdf:langString` IRI — the datatype for language-tagged literals.
-}
rdfLangString : String
rdfLangString =
    "http://www.w3.org/1999/02/22-rdf-syntax-ns#langString"


{-| `rdf:type` IRI.
-}
rdfType : String
rdfType =
    "http://www.w3.org/1999/02/22-rdf-syntax-ns#type"


{-| `rdf:first` IRI — used in RDF list encoding.
-}
rdfFirst : String
rdfFirst =
    "http://www.w3.org/1999/02/22-rdf-syntax-ns#first"


{-| `rdf:rest` IRI — used in RDF list encoding.
-}
rdfRest : String
rdfRest =
    "http://www.w3.org/1999/02/22-rdf-syntax-ns#rest"


{-| `rdf:nil` IRI — the empty list terminator in RDF list encoding.
-}
rdfNil : String
rdfNil =
    "http://www.w3.org/1999/02/22-rdf-syntax-ns#nil"
