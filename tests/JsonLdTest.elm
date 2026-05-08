module JsonLdTest exposing (suite)

import Expect
import Json.Decode as Decode
import Json.Encode as Encode
import JsonLd
import JsonLd.NQuads as NQuads
import JsonLd.Rdf exposing (..)
import Test exposing (..)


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
                    input =
                        Encode.object
                            [ ( "@context"
                              , Encode.object
                                    [ ( "name", Encode.string "http://schema.org/name" ) ]
                              )
                            , ( "name", Encode.string "Alice" )
                            ]
                in
                case JsonLd.expand input of
                    Ok expanded ->
                        let
                            str =
                                Encode.encode 0 expanded
                        in
                        (String.contains "http://schema.org/name" str
                            && String.contains "Alice" str
                        )
                            |> Expect.equal True

                    Err err ->
                        Expect.fail err
        , test "expand with @id" <|
            \_ ->
                let
                    input =
                        Encode.object
                            [ ( "@id", Encode.string "http://example.org/thing" )
                            , ( "@type", Encode.string "http://schema.org/Thing" )
                            ]
                in
                case JsonLd.expand input of
                    Ok expanded ->
                        let
                            str =
                                Encode.encode 0 expanded
                        in
                        (String.contains "http://example.org/thing" str
                            && String.contains "http://schema.org/Thing" str
                        )
                            |> Expect.equal True

                    Err err ->
                        Expect.fail err
        , test "expand with @vocab" <|
            \_ ->
                let
                    input =
                        Encode.object
                            [ ( "@context"
                              , Encode.object
                                    [ ( "@vocab", Encode.string "http://schema.org/" ) ]
                              )
                            , ( "name", Encode.string "Bob" )
                            ]
                in
                case JsonLd.expand input of
                    Ok expanded ->
                        let
                            str =
                                Encode.encode 0 expanded
                        in
                        String.contains "http://schema.org/name" str
                            |> Expect.equal True

                    Err err ->
                        Expect.fail err
        , test "rejects remote context URLs" <|
            \_ ->
                let
                    input =
                        Encode.object
                            [ ( "@context", Encode.string "http://schema.org/" )
                            , ( "name", Encode.string "Alice" )
                            ]
                in
                case JsonLd.expand input of
                    Ok _ ->
                        Expect.fail "Should have rejected remote context"

                    Err err ->
                        String.contains "Remote context" err
                            |> Expect.equal True
        ]


toRdfTests : Test
toRdfTests =
    describe "toRdf"
        [ test "simple object to RDF" <|
            \_ ->
                let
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
                case JsonLd.toRdf input of
                    Ok dataset ->
                        List.length dataset
                            |> Expect.equal 1

                    Err err ->
                        Expect.fail err
        , test "object with @type" <|
            \_ ->
                let
                    input =
                        Encode.object
                            [ ( "@id", Encode.string "http://example.org/s" )
                            , ( "@type", Encode.list Encode.string [ "http://schema.org/Person" ] )
                            ]
                in
                case JsonLd.toRdf input of
                    Ok dataset ->
                        case dataset of
                            [ quad ] ->
                                (quad.predicate == rdfType && quad.object == Iri "http://schema.org/Person")
                                    |> Expect.equal True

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
        ]
