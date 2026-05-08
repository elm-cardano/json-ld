module CrossCheckTest exposing (suite)

import Dict
import Expect
import Json.Encode as Encode
import JsonLd.Internal.Canon.IdentifierIssuer as Issuer
import JsonLd.Internal.Expansion.Context as Context
import JsonLd.Internal.JsonValue as JsonValue
import JsonLd.Internal.NQuads.Parse as Parse
import JsonLd.Rdf exposing (Term(..), xsdString)
import Test exposing (Test, describe, test)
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


suite : Test
suite =
    describe "Cross-check V1 vs Current vs V2"
        [ classifyValueTests
        , nquadsParseTests
        , expandIriTests
        , identifierIssuerTests
        , v2ClassifyValueTests
        , v2NquadsParseTests
        , v2ExpandIriTests
        , v2IdentifierIssuerTests
        , v3NquadsParseTests
        , v4NquadsParseTests
        ]



-- CLASSIFY VALUE


classifyValues : List ( String, Encode.Value )
classifyValues =
    [ ( "null", Encode.null )
    , ( "string", Encode.string "hello" )
    , ( "empty string", Encode.string "" )
    , ( "int", Encode.int 42 )
    , ( "float", Encode.float 3.14 )
    , ( "zero", Encode.int 0 )
    , ( "true", Encode.bool True )
    , ( "false", Encode.bool False )
    , ( "empty array", Encode.list identity [] )
    , ( "array", Encode.list Encode.int [ 1, 2, 3 ] )
    , ( "empty object", Encode.object [] )
    , ( "object", Encode.object [ ( "a", Encode.int 1 ) ] )
    ]


classifyValueTests : Test
classifyValueTests =
    describe "classifyValue"
        (List.map
            (\( label, value ) ->
                test label <|
                    \_ ->
                        let
                            v1 : String
                            v1 =
                                v1ClassifyToString (V1ClassifyValue.classifyValue value)

                            v2 : String
                            v2 =
                                classifyToString (JsonValue.classifyValue value)
                        in
                        v2 |> Expect.equal v1
            )
            classifyValues
        )


classifyToString : JsonValue.JsonType -> String
classifyToString jt =
    case jt of
        JsonValue.NullValue ->
            "null"

        JsonValue.StringValue s ->
            "string:" ++ s

        JsonValue.NumberValue n ->
            "number:" ++ String.fromFloat n

        JsonValue.BoolValue b ->
            "bool:"
                ++ (if b then
                        "true"

                    else
                        "false"
                   )

        JsonValue.ArrayValue items ->
            "array:" ++ String.fromInt (List.length items)

        JsonValue.ObjectValue dict ->
            "object:" ++ String.join "," (List.sort (Dict.keys dict))


v1ClassifyToString : V1ClassifyValue.JsonType -> String
v1ClassifyToString jt =
    case jt of
        V1ClassifyValue.NullValue ->
            "null"

        V1ClassifyValue.StringValue s ->
            "string:" ++ s

        V1ClassifyValue.NumberValue n ->
            "number:" ++ String.fromFloat n

        V1ClassifyValue.BoolValue b ->
            "bool:"
                ++ (if b then
                        "true"

                    else
                        "false"
                   )

        V1ClassifyValue.ArrayValue items ->
            "array:" ++ String.fromInt (List.length items)

        V1ClassifyValue.ObjectValue dict ->
            "object:" ++ String.join "," (List.sort (Dict.keys dict))



-- NQUADS PARSING


nquadsInputs : List ( String, String )
nquadsInputs =
    [ ( "simple triple"
      , "<http://example.org/s> <http://example.org/p> <http://example.org/o> .\n"
      )
    , ( "blank nodes"
      , "_:b0 <http://example.org/p> _:b1 .\n"
      )
    , ( "plain literal"
      , "<http://example.org/s> <http://example.org/p> \"hello\" .\n"
      )
    , ( "language literal"
      , "<http://example.org/s> <http://example.org/p> \"bonjour\"@fr .\n"
      )
    , ( "typed literal"
      , "<http://example.org/s> <http://example.org/p> \"42\"^^<http://www.w3.org/2001/XMLSchema#integer> .\n"
      )
    , ( "named graph"
      , "<http://example.org/s> <http://example.org/p> <http://example.org/o> <http://example.org/g> .\n"
      )
    , ( "escaped literal"
      , "<http://example.org/s> <http://example.org/p> \"line1\\nline2\\ttab\\\"quote\\\\slash\" .\n"
      )
    , ( "10 triples"
      , List.range 0 9
            |> List.map (\i -> "<http://example.org/s" ++ String.fromInt i ++ "> <http://example.org/p> \"v" ++ String.fromInt i ++ "\" .\n")
            |> String.concat
      )
    , ( "100 triples"
      , List.range 0 99
            |> List.map (\i -> "<http://example.org/s" ++ String.fromInt i ++ "> <http://example.org/p> \"v" ++ String.fromInt i ++ "\" .\n")
            |> String.concat
      )
    , ( "long literal"
      , "<http://example.org/s> <http://example.org/p> \""
            ++ String.repeat 1000 "a"
            ++ "\" .\n"
      )
    ]


nquadsParseTests : Test
nquadsParseTests =
    describe "NQuads parse"
        (List.map
            (\( label, input ) ->
                test label <|
                    \_ ->
                        let
                            v1 : Result String JsonLd.Rdf.Dataset
                            v1 =
                                V1Parse.parse input

                            v2 : Result String JsonLd.Rdf.Dataset
                            v2 =
                                Parse.parse input
                        in
                        v2 |> Expect.equal v1
            )
            nquadsInputs
        )



-- EXPAND IRI


expandIriCases : List ( String, String, { vocab : Bool, documentRelative : Bool } )
expandIriCases =
    [ ( "@type keyword", "@type", { vocab = True, documentRelative = False } )
    , ( "@id keyword", "@id", { vocab = True, documentRelative = False } )
    , ( "@value keyword", "@value", { vocab = True, documentRelative = False } )
    , ( "@graph keyword", "@graph", { vocab = True, documentRelative = False } )
    , ( "known term", "name", { vocab = True, documentRelative = False } )
    , ( "compact IRI", "foaf:name", { vocab = True, documentRelative = False } )
    , ( "unknown with vocab", "unknownTerm", { vocab = True, documentRelative = False } )
    , ( "unknown no vocab", "unknownTerm", { vocab = False, documentRelative = False } )
    , ( "relative with base", "thing", { vocab = False, documentRelative = True } )
    , ( "absolute IRI", "http://example.org/x", { vocab = True, documentRelative = False } )
    ]


expandIriCtx : Context.ActiveContext
expandIriCtx =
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


v1ExpandIriCtx : V1Context.ActiveContext
v1ExpandIriCtx =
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


expandIriTests : Test
expandIriTests =
    describe "expandIri"
        (List.map
            (\( label, input, options ) ->
                test label <|
                    \_ ->
                        let
                            v1 : String
                            v1 =
                                V1Context.expandIri v1ExpandIriCtx input options

                            v2 : String
                            v2 =
                                Context.expandIri expandIriCtx input options
                        in
                        v2 |> Expect.equal v1
            )
            expandIriCases
        )



-- IDENTIFIER ISSUER


identifierIssuerTests : Test
identifierIssuerTests =
    describe "IdentifierIssuer"
        [ test "10 IDs produce same order" <|
            \_ ->
                let
                    ids : List String
                    ids =
                        List.range 0 9 |> List.map (\i -> "b" ++ String.fromInt i)

                    v1 : List String
                    v1 =
                        v1IssueAll ids (V1Issuer.new "c14n")

                    v2 : List String
                    v2 =
                        issueAll ids (Issuer.new "c14n")
                in
                v2 |> Expect.equal v1
        , test "100 IDs produce same order" <|
            \_ ->
                let
                    ids : List String
                    ids =
                        List.range 0 99 |> List.map (\i -> "b" ++ String.fromInt i)

                    v1 : List String
                    v1 =
                        v1IssueAll ids (V1Issuer.new "c14n")

                    v2 : List String
                    v2 =
                        issueAll ids (Issuer.new "c14n")
                in
                v2 |> Expect.equal v1
        , test "10 IDs produce same mapping" <|
            \_ ->
                let
                    ids : List String
                    ids =
                        List.range 0 9 |> List.map (\i -> "b" ++ String.fromInt i)

                    v1 : List ( String, String )
                    v1 =
                        v1IssueAllMappings ids (V1Issuer.new "c14n")

                    v2 : List ( String, String )
                    v2 =
                        issueAllMappings ids (Issuer.new "c14n")
                in
                v2 |> Expect.equal v1
        ]


issueAll : List String -> Issuer.IdentifierIssuer -> List String
issueAll ids issuer =
    case ids of
        [] ->
            Issuer.issuedOrder issuer

        id :: rest ->
            issueAll rest (Tuple.second (Issuer.getId id issuer))


v1IssueAll : List String -> V1Issuer.IdentifierIssuer -> List String
v1IssueAll ids issuer =
    case ids of
        [] ->
            V1Issuer.issuedOrder issuer

        id :: rest ->
            v1IssueAll rest (Tuple.second (V1Issuer.getId id issuer))


issueAllMappings : List String -> Issuer.IdentifierIssuer -> List ( String, String )
issueAllMappings ids issuer =
    case ids of
        [] ->
            Issuer.issuedOrder issuer
                |> List.filterMap
                    (\oldId ->
                        Issuer.getExistingId oldId issuer
                            |> Maybe.map (\newId -> ( oldId, newId ))
                    )

        id :: rest ->
            issueAllMappings rest (Tuple.second (Issuer.getId id issuer))


v1IssueAllMappings : List String -> V1Issuer.IdentifierIssuer -> List ( String, String )
v1IssueAllMappings ids issuer =
    case ids of
        [] ->
            V1Issuer.issuedOrder issuer
                |> List.filterMap
                    (\oldId ->
                        V1Issuer.getExistingId oldId issuer
                            |> Maybe.map (\newId -> ( oldId, newId ))
                    )

        id :: rest ->
            v1IssueAllMappings rest (Tuple.second (V1Issuer.getId id issuer))



-- V2 CROSS-CHECKS


v2ClassifyValueTests : Test
v2ClassifyValueTests =
    describe "V2 classifyValue"
        (List.map
            (\( label, value ) ->
                test label <|
                    \_ ->
                        let
                            current : String
                            current =
                                classifyToString (JsonValue.classifyValue value)

                            v2 : String
                            v2 =
                                classifyToString (V2ClassifyValue.classifyValue value)
                        in
                        v2 |> Expect.equal current
            )
            classifyValues
        )


v2NquadsParseTests : Test
v2NquadsParseTests =
    describe "V2 NQuads parse"
        (List.map
            (\( label, input ) ->
                test label <|
                    \_ ->
                        let
                            current : Result String JsonLd.Rdf.Dataset
                            current =
                                Parse.parse input

                            v2 : Result String JsonLd.Rdf.Dataset
                            v2 =
                                V2Parse.parse input
                        in
                        v2 |> Expect.equal current
            )
            nquadsInputs
        )


v2ExpandIriTests : Test
v2ExpandIriTests =
    describe "V2 expandIri"
        (List.map
            (\( label, input, options ) ->
                test label <|
                    \_ ->
                        let
                            current : String
                            current =
                                Context.expandIri expandIriCtx input options

                            v2 : String
                            v2 =
                                V2Context.expandIri expandIriCtx input options
                        in
                        v2 |> Expect.equal current
            )
            expandIriCases
        )


v2IdentifierIssuerTests : Test
v2IdentifierIssuerTests =
    describe "V2 IdentifierIssuer"
        [ test "10 IDs produce same order" <|
            \_ ->
                let
                    ids : List String
                    ids =
                        List.range 0 9 |> List.map (\i -> "b" ++ String.fromInt i)

                    current : List String
                    current =
                        issueAll ids (Issuer.new "c14n")

                    v2 : List String
                    v2 =
                        v2IssueAll ids (V2Issuer.new "c14n")
                in
                v2 |> Expect.equal current
        , test "100 IDs produce same order" <|
            \_ ->
                let
                    ids : List String
                    ids =
                        List.range 0 99 |> List.map (\i -> "b" ++ String.fromInt i)

                    current : List String
                    current =
                        issueAll ids (Issuer.new "c14n")

                    v2 : List String
                    v2 =
                        v2IssueAll ids (V2Issuer.new "c14n")
                in
                v2 |> Expect.equal current
        , test "10 IDs produce same mapping" <|
            \_ ->
                let
                    ids : List String
                    ids =
                        List.range 0 9 |> List.map (\i -> "b" ++ String.fromInt i)

                    current : List ( String, String )
                    current =
                        issueAllMappings ids (Issuer.new "c14n")

                    v2 : List ( String, String )
                    v2 =
                        v2IssueAllMappings ids (V2Issuer.new "c14n")
                in
                v2 |> Expect.equal current
        ]


v2IssueAll : List String -> V2Issuer.IdentifierIssuer -> List String
v2IssueAll ids issuer =
    case ids of
        [] ->
            V2Issuer.issuedOrder issuer

        id :: rest ->
            v2IssueAll rest (Tuple.second (V2Issuer.getId id issuer))


v2IssueAllMappings : List String -> V2Issuer.IdentifierIssuer -> List ( String, String )
v2IssueAllMappings ids issuer =
    case ids of
        [] ->
            V2Issuer.issuedOrder issuer
                |> List.filterMap
                    (\oldId ->
                        V2Issuer.getExistingId oldId issuer
                            |> Maybe.map (\newId -> ( oldId, newId ))
                    )

        id :: rest ->
            v2IssueAllMappings rest (Tuple.second (V2Issuer.getId id issuer))



-- V3 / V4 CROSS-CHECKS (parsing only)


v3NquadsParseTests : Test
v3NquadsParseTests =
    describe "V3 NQuads parse"
        (List.map
            (\( label, input ) ->
                test label <|
                    \_ ->
                        let
                            current : Result String JsonLd.Rdf.Dataset
                            current =
                                Parse.parse input

                            v3 : Result String JsonLd.Rdf.Dataset
                            v3 =
                                V3Parse.parse input
                        in
                        v3 |> Expect.equal current
            )
            nquadsInputs
        )


v4NquadsParseTests : Test
v4NquadsParseTests =
    describe "V4 NQuads parse"
        (List.map
            (\( label, input ) ->
                test label <|
                    \_ ->
                        let
                            current : Result String JsonLd.Rdf.Dataset
                            current =
                                Parse.parse input

                            v4 : Result String JsonLd.Rdf.Dataset
                            v4 =
                                V4Parse.parse input
                        in
                        v4 |> Expect.equal current
            )
            nquadsInputs
        )
