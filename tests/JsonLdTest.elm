module JsonLdTest exposing (suite)

import Expect
import Json.Encode as Encode
import JsonLd
import JsonLd.Rdf exposing (Term(..), rdfLangString, rdfType, xsdString)
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "JsonLd"
        [ expansionTests
        , toRdfTests
        , endToEndTests
        ]


expansionTests : Test
expansionTests =
    describe "Expansion"
        [ test "expand simple object with inline context" <|
            \_ ->
                let
                    input : Encode.Value
                    input =
                        Encode.object
                            [ ( "@context"
                              , Encode.object
                                    [ ( "name", Encode.string "http://schema.org/name" ) ]
                              )
                            , ( "name", Encode.string "Alice" )
                            ]
                in
                JsonLd.expand input
                    |> Result.map (Encode.encode 0)
                    |> Expect.equal (Ok """{"http://schema.org/name":[{"@value":"Alice"}]}""")
        , test "expand with @id" <|
            \_ ->
                let
                    input : Encode.Value
                    input =
                        Encode.object
                            [ ( "@id", Encode.string "http://example.org/thing" )
                            , ( "@type", Encode.string "http://schema.org/Thing" )
                            ]
                in
                JsonLd.expand input
                    |> Result.map (Encode.encode 0)
                    |> Expect.equal (Ok """{"@id":"http://example.org/thing","@type":["http://schema.org/Thing"]}""")
        , test "expand with @vocab" <|
            \_ ->
                let
                    input : Encode.Value
                    input =
                        Encode.object
                            [ ( "@context"
                              , Encode.object
                                    [ ( "@vocab", Encode.string "http://schema.org/" ) ]
                              )
                            , ( "name", Encode.string "Bob" )
                            ]
                in
                JsonLd.expand input
                    |> Result.map (Encode.encode 0)
                    |> Expect.equal (Ok """{"http://schema.org/name":[{"@value":"Bob"}]}""")
        , test "rejects remote context URLs" <|
            \_ ->
                let
                    input : Encode.Value
                    input =
                        Encode.object
                            [ ( "@context", Encode.string "http://schema.org/" )
                            , ( "name", Encode.string "Alice" )
                            ]
                in
                JsonLd.expand input
                    |> Expect.equal (Err "Remote context URLs are not supported: http://schema.org/")
        , test "expand with @base" <|
            \_ ->
                let
                    input : Encode.Value
                    input =
                        Encode.object
                            [ ( "@context"
                              , Encode.object
                                    [ ( "@base", Encode.string "http://example.org/" ) ]
                              )
                            , ( "@id", Encode.string "thing" )
                            ]
                in
                JsonLd.expand input
                    |> Result.map (Encode.encode 0)
                    |> Expect.equal (Ok """{"@id":"http://example.org/thing"}""")
        , test "expand with @language in context" <|
            \_ ->
                let
                    input : Encode.Value
                    input =
                        Encode.object
                            [ ( "@context"
                              , Encode.object
                                    [ ( "@language", Encode.string "en" )
                                    , ( "name", Encode.string "http://schema.org/name" )
                                    ]
                              )
                            , ( "name", Encode.string "Alice" )
                            ]
                in
                JsonLd.expand input
                    |> Result.map (Encode.encode 0)
                    |> Expect.equal (Ok """{"http://schema.org/name":[{"@value":"Alice","@language":"en"}]}""")
        , test "expand with compact IRI" <|
            \_ ->
                let
                    input : Encode.Value
                    input =
                        Encode.object
                            [ ( "@context"
                              , Encode.object
                                    [ ( "foaf", Encode.string "http://xmlns.com/foaf/0.1/" ) ]
                              )
                            , ( "foaf:name"
                              , Encode.list identity
                                    [ Encode.object [ ( "@value", Encode.string "Alice" ) ] ]
                              )
                            ]
                in
                JsonLd.expand input
                    |> Result.map (Encode.encode 0)
                    |> Expect.equal (Ok """{"http://xmlns.com/foaf/0.1/name":[{"@value":"Alice"}]}""")
        , test "expand with @set unwraps contents" <|
            \_ ->
                let
                    input : Encode.Value
                    input =
                        Encode.object
                            [ ( "@id", Encode.string "http://example.org/s" )
                            , ( "http://example.org/p"
                              , Encode.object
                                    [ ( "@set"
                                      , Encode.list identity
                                            [ Encode.object [ ( "@value", Encode.string "a" ) ]
                                            , Encode.object [ ( "@value", Encode.string "b" ) ]
                                            ]
                                      )
                                    ]
                              )
                            ]
                in
                JsonLd.expand input
                    |> Result.map (Encode.encode 0)
                    |> Expect.equal (Ok """{"@id":"http://example.org/s","http://example.org/p":[{"@value":"a"},{"@value":"b"}]}""")
        , test "null context resets active context" <|
            \_ ->
                let
                    input : Encode.Value
                    input =
                        Encode.object
                            [ ( "@context", Encode.null )
                            , ( "@id", Encode.string "http://example.org/s" )
                            ]
                in
                JsonLd.expand input
                    |> Result.map (Encode.encode 0)
                    |> Expect.equal (Ok """{"@id":"http://example.org/s"}""")
        , test "context array processes sequentially" <|
            \_ ->
                let
                    input : Encode.Value
                    input =
                        Encode.object
                            [ ( "@context"
                              , Encode.list identity
                                    [ Encode.object [ ( "name", Encode.string "http://schema.org/name" ) ]
                                    , Encode.object [ ( "@vocab", Encode.string "http://example.org/" ) ]
                                    ]
                              )
                            , ( "name", Encode.string "Alice" )
                            ]
                in
                JsonLd.expand input
                    |> Result.map (Encode.encode 0)
                    |> Expect.equal (Ok """{"http://schema.org/name":[{"@value":"Alice"}]}""")
        ]


toRdfTests : Test
toRdfTests =
    describe "toRdf"
        [ test "simple object to RDF" <|
            \_ ->
                let
                    input : Encode.Value
                    input =
                        Encode.object
                            [ ( "@id", Encode.string "http://example.org/s" )
                            , ( "http://example.org/p"
                              , Encode.list identity
                                    [ Encode.object
                                        [ ( "@value", Encode.string "hello" ) ]
                                    ]
                              )
                            ]
                in
                JsonLd.toRdf input
                    |> Expect.equal
                        (Ok
                            [ { subject = Iri "http://example.org/s"
                              , predicate = "http://example.org/p"
                              , object = LiteralTerm { value = "hello", datatype = xsdString, language = Nothing }
                              , graph = Nothing
                              }
                            ]
                        )
        , test "object with @type" <|
            \_ ->
                let
                    input : Encode.Value
                    input =
                        Encode.object
                            [ ( "@id", Encode.string "http://example.org/s" )
                            , ( "@type", Encode.list Encode.string [ "http://schema.org/Person" ] )
                            ]
                in
                JsonLd.toRdf input
                    |> Expect.equal
                        (Ok
                            [ { subject = Iri "http://example.org/s"
                              , predicate = rdfType
                              , object = Iri "http://schema.org/Person"
                              , graph = Nothing
                              }
                            ]
                        )
        , test "boolean value to RDF" <|
            \_ ->
                let
                    input : Encode.Value
                    input =
                        Encode.object
                            [ ( "@id", Encode.string "http://example.org/s" )
                            , ( "http://example.org/active"
                              , Encode.list identity
                                    [ Encode.object [ ( "@value", Encode.bool True ) ] ]
                              )
                            ]
                in
                JsonLd.toRdf input
                    |> Expect.equal
                        (Ok
                            [ { subject = Iri "http://example.org/s"
                              , predicate = "http://example.org/active"
                              , object = LiteralTerm { value = "true", datatype = "http://www.w3.org/2001/XMLSchema#boolean", language = Nothing }
                              , graph = Nothing
                              }
                            ]
                        )
        , test "integer value to RDF" <|
            \_ ->
                let
                    input : Encode.Value
                    input =
                        Encode.object
                            [ ( "@id", Encode.string "http://example.org/s" )
                            , ( "http://example.org/age"
                              , Encode.list identity
                                    [ Encode.object [ ( "@value", Encode.int 42 ) ] ]
                              )
                            ]
                in
                JsonLd.toRdf input
                    |> Expect.equal
                        (Ok
                            [ { subject = Iri "http://example.org/s"
                              , predicate = "http://example.org/age"
                              , object = LiteralTerm { value = "42", datatype = "http://www.w3.org/2001/XMLSchema#integer", language = Nothing }
                              , graph = Nothing
                              }
                            ]
                        )
        , test "language-tagged value to RDF" <|
            \_ ->
                let
                    input : Encode.Value
                    input =
                        Encode.object
                            [ ( "@id", Encode.string "http://example.org/s" )
                            , ( "http://example.org/name"
                              , Encode.list identity
                                    [ Encode.object
                                        [ ( "@value", Encode.string "bonjour" )
                                        , ( "@language", Encode.string "fr" )
                                        ]
                                    ]
                              )
                            ]
                in
                JsonLd.toRdf input
                    |> Expect.equal
                        (Ok
                            [ { subject = Iri "http://example.org/s"
                              , predicate = "http://example.org/name"
                              , object = LiteralTerm { value = "bonjour", datatype = rdfLangString, language = Just "fr" }
                              , graph = Nothing
                              }
                            ]
                        )
        , test "blank node generation" <|
            \_ ->
                let
                    input : Encode.Value
                    input =
                        Encode.object
                            [ ( "http://example.org/p"
                              , Encode.list identity
                                    [ Encode.object
                                        [ ( "@value", Encode.string "hello" ) ]
                                    ]
                              )
                            ]
                in
                case JsonLd.toRdf input of
                    Ok dataset ->
                        case dataset of
                            [ quad ] ->
                                case quad.subject of
                                    BlankNode _ ->
                                        Expect.pass

                                    _ ->
                                        Expect.fail "Expected blank node subject"

                            _ ->
                                Expect.fail ("Expected 1 quad, got " ++ String.fromInt (List.length dataset))

                    Err err ->
                        Expect.fail err
        ]


endToEndTests : Test
endToEndTests =
    describe "End-to-end"
        [ test "JSON-LD to canonical N-Quads" <|
            \_ ->
                let
                    input : Encode.Value
                    input =
                        Encode.object
                            [ ( "@id", Encode.string "http://example.org/s" )
                            , ( "http://example.org/p"
                              , Encode.list identity
                                    [ Encode.object
                                        [ ( "@value", Encode.string "hello" ) ]
                                    ]
                              )
                            ]
                in
                case JsonLd.toCanonicalNQuads input of
                    Ok nquads ->
                        nquads
                            |> Expect.equal "<http://example.org/s> <http://example.org/p> \"hello\" .\n"

                    Err err ->
                        Expect.fail err
        , test "JSON-LD with context to canonical N-Quads" <|
            \_ ->
                let
                    input : Encode.Value
                    input =
                        Encode.object
                            [ ( "@context"
                              , Encode.object
                                    [ ( "name", Encode.string "http://schema.org/name" ) ]
                              )
                            , ( "@id", Encode.string "http://example.org/alice" )
                            , ( "name", Encode.string "Alice" )
                            ]
                in
                case JsonLd.toCanonicalNQuads input of
                    Ok nquads ->
                        nquads
                            |> Expect.equal "<http://example.org/alice> <http://schema.org/name> \"Alice\" .\n"

                    Err err ->
                        Expect.fail err
        ]
