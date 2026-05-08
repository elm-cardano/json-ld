module JsonLd.NQuads exposing (serialize, parse)

{-| N-Quads serialization and parsing.

@docs serialize, parse

-}

import JsonLd.Internal.NQuads.Parse
import JsonLd.Internal.NQuads.Serialize
import JsonLd.Rdf exposing (Dataset)


{-| Serialize an RDF dataset to N-Quads format.
-}
serialize : Dataset -> String
serialize =
    JsonLd.Internal.NQuads.Serialize.serialize


{-| Parse an N-Quads string into an RDF dataset.
-}
parse : String -> Result String Dataset
parse =
    JsonLd.Internal.NQuads.Parse.parse
