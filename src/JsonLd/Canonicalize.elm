module JsonLd.Canonicalize exposing
    ( canonicalize, canonicalizeWith, canonicalizeToMap
    , Options, HashAlgorithm(..), defaultOptions
    )

{-| RDFC-1.0 (RDF Dataset Canonicalization).

@docs canonicalize, canonicalizeWith, canonicalizeToMap
@docs Options, HashAlgorithm, defaultOptions

-}

import Dict exposing (Dict)
import JsonLd.Internal.Canon.Algorithm as Algorithm
import JsonLd.Internal.NQuads.Serialize as Serialize
import JsonLd.Rdf exposing (Dataset)
import SHA256
import SHA384


{-| Hash algorithm to use for canonicalization.
-}
type HashAlgorithm
    = SHA256
    | SHA384


{-| Options for canonicalization.
-}
type alias Options =
    { hashAlgorithm : HashAlgorithm
    }


{-| Default options using SHA-256.
-}
defaultOptions : Options
defaultOptions =
    { hashAlgorithm = SHA256
    }


{-| Canonicalize an RDF dataset using RDFC-1.0 with SHA-256.
Returns canonical N-Quads string.
-}
canonicalize : Dataset -> String
canonicalize dataset =
    canonicalizeWith defaultOptions dataset


{-| Canonicalize with configurable options.
-}
canonicalizeWith : Options -> Dataset -> String
canonicalizeWith options dataset =
    let
        hashFn : String -> String
        hashFn =
            resolveHashAlgorithm options.hashAlgorithm

        result : Algorithm.CanonicalizationResult
        result =
            Algorithm.canonicalize hashFn dataset
    in
    Serialize.serialize result.dataset


{-| Canonicalize and return the blank node identifier mapping.
-}
canonicalizeToMap : Dataset -> Dict String String
canonicalizeToMap dataset =
    let
        result : Algorithm.CanonicalizationResult
        result =
            Algorithm.canonicalize sha256Hash dataset
    in
    result.issuerMap


resolveHashAlgorithm : HashAlgorithm -> (String -> String)
resolveHashAlgorithm alg =
    case alg of
        SHA256 ->
            sha256Hash

        SHA384 ->
            sha384Hash


sha256Hash : String -> String
sha256Hash input =
    SHA256.fromString input |> SHA256.toHex


sha384Hash : String -> String
sha384Hash input =
    SHA384.fromString input |> SHA384.toHex
