module Bench exposing
    ( canonicalize_blanks
    , canonicalize_cycle
    , canonicalize_no_blanks
    , classify_array
    , classify_bool
    , classify_null
    , classify_number
    , classify_object
    , classify_string
    , expand_20
    , expand_100
    , expandIri_compact
    , expandIri_keyword
    , expandIri_term
    , expandIri_vocab
    , issuer_10
    , issuer_100
    , parse_10
    , parse_100
    , parse_long_literal
    , toRdf_20
    , toRdf_100
    , v1_classify_array
    , v1_classify_bool
    , v1_classify_null
    , v1_classify_number
    , v1_classify_object
    , v1_classify_string
    , v1_expandIri_compact
    , v1_expandIri_keyword
    , v1_expandIri_term
    , v1_expandIri_vocab
    , v1_issuer_10
    , v1_issuer_100
    , v1_parse_10
    , v1_parse_100
    , v1_parse_long_literal
    , v2_classify_array
    , v2_classify_bool
    , v2_classify_null
    , v2_classify_number
    , v2_classify_object
    , v2_classify_string
    , v2_expandIri_compact
    , v2_expandIri_keyword
    , v2_expandIri_term
    , v2_expandIri_vocab
    , v2_issuer_10
    , v2_issuer_100
    , v2_parse_10
    , v2_parse_100
    , v2_parse_long_literal
    , v3_parse_10
    , v3_parse_100
    , v3_parse_long_literal
    , v4_parse_10
    , v4_parse_100
    , v4_parse_long_literal
    )

{-| Benchmark functions for json-ld hot paths.

`v1_` prefixed functions use the vendored baseline (pre-optimization).
Unprefixed functions use the current implementation from `../src`.

Each function takes `()` and exercises a pre-built input.
Useful with elm-bench:

```sh
# classifyValue
elm-bench -f Bench.classify_object -f Bench.v1_classify_object "()"

# NQuads parsing
elm-bench -f Bench.parse_100 -f Bench.v1_parse_100 "()"

# expandIri / isKeyword
elm-bench -f Bench.expandIri_keyword -f Bench.v1_expandIri_keyword "()"

# IdentifierIssuer
elm-bench -f Bench.issuer_100 -f Bench.v1_issuer_100 "()"

# Canonicalization (full pipeline, no V1 comparison)
elm-bench -f Bench.canonicalize_blanks -f Bench.canonicalize_cycle "()"
```

-}

import Dict
import Json.Encode as Encode
import JsonLd.Canonicalize as Canonicalize
import JsonLd.Internal.Canon.IdentifierIssuer as Issuer
import JsonLd.Internal.Expansion.Context as Context
import JsonLd.Internal.Expansion.Expand as Expand
import JsonLd.Internal.Expansion.ToRdf as ToRdf
import JsonLd.Internal.JsonValue as JsonValue
import JsonLd.Internal.NQuads.Parse as Parse
import JsonLd.Rdf exposing (Term(..), xsdString)
import V1.ClassifyValue as V1ClassifyValue
import V1.Context as V1Context
import V1.IdentifierIssuer as V1Issuer
import V1.NQuadsParse as V1Parse
import V2.ClassifyValue as V2ClassifyValue
import V2.Context as V2Context
import V2.IdentifierIssuer as V2Issuer
import V2.NQuadsParse as V2Parse
import V3.NQuadsParse as V3Parse
import V4.NQuadsParse as V4Parse



-- PRE-BUILT INPUTS


jsonNull : Encode.Value
jsonNull =
    Encode.null


jsonString : Encode.Value
jsonString =
    Encode.string "http://example.org/something"


jsonNumber : Encode.Value
jsonNumber =
    Encode.float 42.5


jsonBool : Encode.Value
jsonBool =
    Encode.bool True


jsonArray : Encode.Value
jsonArray =
    Encode.list Encode.int (List.range 1 10)


jsonObject : Encode.Value
jsonObject =
    Encode.object
        [ ( "@context", Encode.object [ ( "@vocab", Encode.string "http://schema.org/" ) ] )
        , ( "@id", Encode.string "http://example.org/thing" )
        , ( "name", Encode.string "Alice" )
        , ( "age", Encode.int 30 )
        ]


nquads10 : String
nquads10 =
    List.range 0 9
        |> List.map
            (\i ->
                "<http://example.org/s"
                    ++ String.fromInt i
                    ++ "> <http://example.org/p> \"value"
                    ++ String.fromInt i
                    ++ "\" .\n"
            )
        |> String.concat


nquads100 : String
nquads100 =
    List.range 0 99
        |> List.map
            (\i ->
                "<http://example.org/s"
                    ++ String.fromInt i
                    ++ "> <http://example.org/p> \"value"
                    ++ String.fromInt i
                    ++ "\" .\n"
            )
        |> String.concat


nquadsLongLiteral : String
nquadsLongLiteral =
    "<http://example.org/s> <http://example.org/p> \""
        ++ String.repeat 1000 "a"
        ++ "\" .\n"


expandIriContext : Context.ActiveContext
expandIriContext =
    { termDefinitions =
        Dict.fromList
            [ ( "name"
              , { iriMapping = "http://schema.org/name"
                , reverse = False
                , typeMapping = Nothing
                , languageMapping = Nothing
                , containerMapping = []
                , protected = False
                , prefixFlag = False
                }
              )
            , ( "foaf"
              , { iriMapping = "http://xmlns.com/foaf/0.1/"
                , reverse = False
                , typeMapping = Nothing
                , languageMapping = Nothing
                , containerMapping = []
                , protected = False
                , prefixFlag = True
                }
              )
            ]
    , baseIri = Just "http://example.org/"
    , vocabularyMapping = Just "http://schema.org/"
    , defaultLanguage = Nothing
    }


v1ExpandIriContext : V1Context.ActiveContext
v1ExpandIriContext =
    { termDefinitions =
        Dict.fromList
            [ ( "name"
              , { iriMapping = "http://schema.org/name"
                , reverse = False
                , typeMapping = Nothing
                , languageMapping = Nothing
                , containerMapping = []
                , protected = False
                , prefixFlag = False
                }
              )
            , ( "foaf"
              , { iriMapping = "http://xmlns.com/foaf/0.1/"
                , reverse = False
                , typeMapping = Nothing
                , languageMapping = Nothing
                , containerMapping = []
                , protected = False
                , prefixFlag = True
                }
              )
            ]
    , baseIri = Just "http://example.org/"
    , vocabularyMapping = Just "http://schema.org/"
    , defaultLanguage = Nothing
    }


expandInput20 : Encode.Value
expandInput20 =
    Encode.object
        (( "@id", Encode.string "http://example.org/thing" )
            :: List.map
                (\i ->
                    ( "p" ++ String.fromInt i
                    , Encode.string ("v" ++ String.fromInt i)
                    )
                )
                (List.range 0 19)
        )


expandInput100 : Encode.Value
expandInput100 =
    Encode.object
        (( "@id", Encode.string "http://example.org/thing" )
            :: List.map
                (\i ->
                    ( "p" ++ String.fromInt i
                    , Encode.string ("v" ++ String.fromInt i)
                    )
                )
                (List.range 0 99)
        )


expandedForToRdf20 : Encode.Value
expandedForToRdf20 =
    Encode.object
        (( "@id", Encode.string "http://example.org/thing" )
            :: List.map
                (\i ->
                    ( "http://schema.org/p" ++ String.fromInt i
                    , Encode.list identity
                        [ Encode.object [ ( "@value", Encode.string ("v" ++ String.fromInt i) ) ] ]
                    )
                )
                (List.range 0 19)
        )


expandedForToRdf100 : Encode.Value
expandedForToRdf100 =
    Encode.object
        (( "@id", Encode.string "http://example.org/thing" )
            :: List.map
                (\i ->
                    ( "http://schema.org/p" ++ String.fromInt i
                    , Encode.list identity
                        [ Encode.object [ ( "@value", Encode.string ("v" ++ String.fromInt i) ) ] ]
                    )
                )
                (List.range 0 99)
        )


blankNodeIds : List String
blankNodeIds =
    List.range 0 99 |> List.map (\i -> "b" ++ String.fromInt i)


canonDatasetNoBlanks : JsonLd.Rdf.Dataset
canonDatasetNoBlanks =
    List.range 0 19
        |> List.map
            (\i ->
                { subject = Iri ("http://example.org/s" ++ String.fromInt i)
                , predicate = "http://example.org/p"
                , object = LiteralTerm { value = "val" ++ String.fromInt i, datatype = xsdString, language = Nothing }
                , graph = Nothing
                }
            )


canonDatasetBlanks : JsonLd.Rdf.Dataset
canonDatasetBlanks =
    List.range 0 4
        |> List.concatMap
            (\i ->
                [ { subject = BlankNode ("b" ++ String.fromInt i)
                  , predicate = "http://example.org/p"
                  , object = LiteralTerm { value = "val" ++ String.fromInt i, datatype = xsdString, language = Nothing }
                  , graph = Nothing
                  }
                , { subject = BlankNode ("b" ++ String.fromInt i)
                  , predicate = "http://example.org/q"
                  , object = Iri ("http://example.org/o" ++ String.fromInt i)
                  , graph = Nothing
                  }
                ]
            )


canonDatasetCycle : JsonLd.Rdf.Dataset
canonDatasetCycle =
    [ { subject = BlankNode "a", predicate = "http://example.org/next", object = BlankNode "b", graph = Nothing }
    , { subject = BlankNode "b", predicate = "http://example.org/next", object = BlankNode "c", graph = Nothing }
    , { subject = BlankNode "c", predicate = "http://example.org/next", object = BlankNode "d", graph = Nothing }
    , { subject = BlankNode "d", predicate = "http://example.org/next", object = BlankNode "e", graph = Nothing }
    , { subject = BlankNode "e", predicate = "http://example.org/next", object = BlankNode "a", graph = Nothing }
    , { subject = BlankNode "a", predicate = "http://example.org/prev", object = BlankNode "e", graph = Nothing }
    , { subject = BlankNode "b", predicate = "http://example.org/prev", object = BlankNode "a", graph = Nothing }
    , { subject = BlankNode "c", predicate = "http://example.org/prev", object = BlankNode "b", graph = Nothing }
    , { subject = BlankNode "d", predicate = "http://example.org/prev", object = BlankNode "c", graph = Nothing }
    , { subject = BlankNode "e", predicate = "http://example.org/prev", object = BlankNode "d", graph = Nothing }
    ]



-- CLASSIFY VALUE (current)


classify_null : () -> Int
classify_null () =
    classifyTag (JsonValue.classifyValue jsonNull)


classify_string : () -> Int
classify_string () =
    classifyTag (JsonValue.classifyValue jsonString)


classify_number : () -> Int
classify_number () =
    classifyTag (JsonValue.classifyValue jsonNumber)


classify_bool : () -> Int
classify_bool () =
    classifyTag (JsonValue.classifyValue jsonBool)


classify_array : () -> Int
classify_array () =
    classifyTag (JsonValue.classifyValue jsonArray)


classify_object : () -> Int
classify_object () =
    classifyTag (JsonValue.classifyValue jsonObject)


classifyTag : JsonValue.JsonType -> Int
classifyTag jt =
    case jt of
        JsonValue.NullValue ->
            0

        JsonValue.StringValue _ ->
            1

        JsonValue.NumberValue _ ->
            2

        JsonValue.BoolValue _ ->
            3

        JsonValue.ArrayValue _ ->
            4

        JsonValue.ObjectValue _ ->
            5



-- CLASSIFY VALUE (V1 baseline)


v1_classify_null : () -> Int
v1_classify_null () =
    v1ClassifyTag (V1ClassifyValue.classifyValue jsonNull)


v1_classify_string : () -> Int
v1_classify_string () =
    v1ClassifyTag (V1ClassifyValue.classifyValue jsonString)


v1_classify_number : () -> Int
v1_classify_number () =
    v1ClassifyTag (V1ClassifyValue.classifyValue jsonNumber)


v1_classify_bool : () -> Int
v1_classify_bool () =
    v1ClassifyTag (V1ClassifyValue.classifyValue jsonBool)


v1_classify_array : () -> Int
v1_classify_array () =
    v1ClassifyTag (V1ClassifyValue.classifyValue jsonArray)


v1_classify_object : () -> Int
v1_classify_object () =
    v1ClassifyTag (V1ClassifyValue.classifyValue jsonObject)


v1ClassifyTag : V1ClassifyValue.JsonType -> Int
v1ClassifyTag jt =
    case jt of
        V1ClassifyValue.NullValue ->
            0

        V1ClassifyValue.StringValue _ ->
            1

        V1ClassifyValue.NumberValue _ ->
            2

        V1ClassifyValue.BoolValue _ ->
            3

        V1ClassifyValue.ArrayValue _ ->
            4

        V1ClassifyValue.ObjectValue _ ->
            5



-- NQUADS PARSING (current)


parse_10 : () -> Result String JsonLd.Rdf.Dataset
parse_10 () =
    Parse.parse nquads10


parse_100 : () -> Result String JsonLd.Rdf.Dataset
parse_100 () =
    Parse.parse nquads100


parse_long_literal : () -> Result String JsonLd.Rdf.Dataset
parse_long_literal () =
    Parse.parse nquadsLongLiteral



-- NQUADS PARSING (V1 baseline)


v1_parse_10 : () -> Result String JsonLd.Rdf.Dataset
v1_parse_10 () =
    V1Parse.parse nquads10


v1_parse_100 : () -> Result String JsonLd.Rdf.Dataset
v1_parse_100 () =
    V1Parse.parse nquads100


v1_parse_long_literal : () -> Result String JsonLd.Rdf.Dataset
v1_parse_long_literal () =
    V1Parse.parse nquadsLongLiteral



-- EXPAND IRI (current)


expandIri_keyword : () -> String
expandIri_keyword () =
    Context.expandIri expandIriContext "@type" { vocab = True, documentRelative = False }


expandIri_term : () -> String
expandIri_term () =
    Context.expandIri expandIriContext "name" { vocab = True, documentRelative = False }


expandIri_compact : () -> String
expandIri_compact () =
    Context.expandIri expandIriContext "foaf:name" { vocab = True, documentRelative = False }


expandIri_vocab : () -> String
expandIri_vocab () =
    Context.expandIri expandIriContext "unknownTerm" { vocab = True, documentRelative = False }



-- EXPAND IRI (V1 baseline)


v1_expandIri_keyword : () -> String
v1_expandIri_keyword () =
    V1Context.expandIri v1ExpandIriContext "@type" { vocab = True, documentRelative = False }


v1_expandIri_term : () -> String
v1_expandIri_term () =
    V1Context.expandIri v1ExpandIriContext "name" { vocab = True, documentRelative = False }


v1_expandIri_compact : () -> String
v1_expandIri_compact () =
    V1Context.expandIri v1ExpandIriContext "foaf:name" { vocab = True, documentRelative = False }


v1_expandIri_vocab : () -> String
v1_expandIri_vocab () =
    V1Context.expandIri v1ExpandIriContext "unknownTerm" { vocab = True, documentRelative = False }



-- IDENTIFIER ISSUER (current)


issuer_10 : () -> List String
issuer_10 () =
    issueN (List.take 10 blankNodeIds) (Issuer.new "c14n")


issuer_100 : () -> List String
issuer_100 () =
    issueN blankNodeIds (Issuer.new "c14n")


issueN : List String -> Issuer.IdentifierIssuer -> List String
issueN ids issuer =
    case ids of
        [] ->
            Issuer.issuedOrder issuer

        id :: rest ->
            let
                ( _, newIssuer ) =
                    Issuer.getId id issuer
            in
            issueN rest newIssuer



-- IDENTIFIER ISSUER (V1 baseline)


v1_issuer_10 : () -> List String
v1_issuer_10 () =
    v1IssueN (List.take 10 blankNodeIds) (V1Issuer.new "c14n")


v1_issuer_100 : () -> List String
v1_issuer_100 () =
    v1IssueN blankNodeIds (V1Issuer.new "c14n")


v1IssueN : List String -> V1Issuer.IdentifierIssuer -> List String
v1IssueN ids issuer =
    case ids of
        [] ->
            V1Issuer.issuedOrder issuer

        id :: rest ->
            let
                ( _, newIssuer ) =
                    V1Issuer.getId id issuer
            in
            v1IssueN rest newIssuer



-- EXPANSION (full pipeline, current only)


expand_20 : () -> Result String Encode.Value
expand_20 () =
    Expand.expand expandIriContext Nothing expandInput20


expand_100 : () -> Result String Encode.Value
expand_100 () =
    Expand.expand expandIriContext Nothing expandInput100



-- TO RDF (full pipeline, current only)


toRdf_20 : () -> JsonLd.Rdf.Dataset
toRdf_20 () =
    ToRdf.toRdf expandedForToRdf20


toRdf_100 : () -> JsonLd.Rdf.Dataset
toRdf_100 () =
    ToRdf.toRdf expandedForToRdf100



-- CANONICALIZATION (full pipeline, current only)


canonicalize_no_blanks : () -> String
canonicalize_no_blanks () =
    Canonicalize.canonicalize canonDatasetNoBlanks


canonicalize_blanks : () -> String
canonicalize_blanks () =
    Canonicalize.canonicalize canonDatasetBlanks


canonicalize_cycle : () -> String
canonicalize_cycle () =
    Canonicalize.canonicalize canonDatasetCycle



-- CLASSIFY VALUE (V2 optimized)


v2_classify_null : () -> Int
v2_classify_null () =
    classifyTag (V2ClassifyValue.classifyValue jsonNull)


v2_classify_string : () -> Int
v2_classify_string () =
    classifyTag (V2ClassifyValue.classifyValue jsonString)


v2_classify_number : () -> Int
v2_classify_number () =
    classifyTag (V2ClassifyValue.classifyValue jsonNumber)


v2_classify_bool : () -> Int
v2_classify_bool () =
    classifyTag (V2ClassifyValue.classifyValue jsonBool)


v2_classify_array : () -> Int
v2_classify_array () =
    classifyTag (V2ClassifyValue.classifyValue jsonArray)


v2_classify_object : () -> Int
v2_classify_object () =
    classifyTag (V2ClassifyValue.classifyValue jsonObject)



-- NQUADS PARSING (V2 optimized)


v2_parse_10 : () -> Result String JsonLd.Rdf.Dataset
v2_parse_10 () =
    V2Parse.parse nquads10


v2_parse_100 : () -> Result String JsonLd.Rdf.Dataset
v2_parse_100 () =
    V2Parse.parse nquads100


v2_parse_long_literal : () -> Result String JsonLd.Rdf.Dataset
v2_parse_long_literal () =
    V2Parse.parse nquadsLongLiteral



-- EXPAND IRI (V2 optimized)


v2_expandIri_keyword : () -> String
v2_expandIri_keyword () =
    V2Context.expandIri expandIriContext "@type" { vocab = True, documentRelative = False }


v2_expandIri_term : () -> String
v2_expandIri_term () =
    V2Context.expandIri expandIriContext "name" { vocab = True, documentRelative = False }


v2_expandIri_compact : () -> String
v2_expandIri_compact () =
    V2Context.expandIri expandIriContext "foaf:name" { vocab = True, documentRelative = False }


v2_expandIri_vocab : () -> String
v2_expandIri_vocab () =
    V2Context.expandIri expandIriContext "unknownTerm" { vocab = True, documentRelative = False }



-- IDENTIFIER ISSUER (V2 optimized)


v2_issuer_10 : () -> List String
v2_issuer_10 () =
    v2IssueN (List.take 10 blankNodeIds) (V2Issuer.new "c14n")


v2_issuer_100 : () -> List String
v2_issuer_100 () =
    v2IssueN blankNodeIds (V2Issuer.new "c14n")


v2IssueN : List String -> V2Issuer.IdentifierIssuer -> List String
v2IssueN ids issuer =
    case ids of
        [] ->
            V2Issuer.issuedOrder issuer

        id :: rest ->
            let
                ( _, newIssuer ) =
                    V2Issuer.getId id issuer
            in
            v2IssueN rest newIssuer



-- NQUADS PARSING (V3 — delimiter-first bulk slicing)


v3_parse_10 : () -> Result String JsonLd.Rdf.Dataset
v3_parse_10 () =
    V3Parse.parse nquads10


v3_parse_100 : () -> Result String JsonLd.Rdf.Dataset
v3_parse_100 () =
    V3Parse.parse nquads100


v3_parse_long_literal : () -> Result String JsonLd.Rdf.Dataset
v3_parse_long_literal () =
    V3Parse.parse nquadsLongLiteral



-- NQUADS PARSING (V4 — elm/parser)


v4_parse_10 : () -> Result String JsonLd.Rdf.Dataset
v4_parse_10 () =
    V4Parse.parse nquads10


v4_parse_100 : () -> Result String JsonLd.Rdf.Dataset
v4_parse_100 () =
    V4Parse.parse nquads100


v4_parse_long_literal : () -> Result String JsonLd.Rdf.Dataset
v4_parse_long_literal () =
    V4Parse.parse nquadsLongLiteral
