module JsonLd exposing (expand, toRdf, toCanonicalNQuads, toCanonicalNQuadsWith)

{-| JSON-LD parsing, expansion, and canonicalization.

Supports inline contexts only (no remote HTTP fetching of @context URLs).

@docs expand, toRdf, toCanonicalNQuads, toCanonicalNQuadsWith

-}

import Json.Decode exposing (Value)
import JsonLd.Canonicalize as Canonicalize
import JsonLd.Internal.Expansion.Context as Context
import JsonLd.Internal.Expansion.Expand as Expand
import JsonLd.Internal.Expansion.ToRdf as ToRdf
import JsonLd.Internal.JsonValue as JsonValue
import JsonLd.Rdf exposing (Dataset)


{-| Expand a JSON-LD document to its expanded form.
Only inline contexts are supported.
-}
expand : Value -> Result String Value
expand doc =
    Expand.expand Context.emptyContext Nothing (JsonValue.fromValue doc)
        |> Result.map JsonValue.toValue


{-| Expand a JSON-LD document and convert it to an RDF dataset.
-}
toRdf : Value -> Result String Dataset
toRdf doc =
    Expand.expand Context.emptyContext Nothing (JsonValue.fromValue doc)
        |> Result.map ToRdf.toRdf


{-| Full pipeline: JSON-LD to canonical N-Quads via RDFC-1.0 with SHA-256.
-}
toCanonicalNQuads : Value -> Result String String
toCanonicalNQuads doc =
    toRdf doc
        |> Result.andThen Canonicalize.canonicalize


{-| Full pipeline with configurable canonicalization options.
-}
toCanonicalNQuadsWith : Canonicalize.Options -> Value -> Result String String
toCanonicalNQuadsWith options doc =
    toRdf doc
        |> Result.andThen (Canonicalize.canonicalizeWith options)
