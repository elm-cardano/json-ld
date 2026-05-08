module CanonicalizeTest exposing (suite)

import Dict
import Expect
import JsonLd.Canonicalize as Canonicalize
import JsonLd.NQuads as NQuads
import JsonLd.Rdf exposing (Dataset, Term(..), xsdString)
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "RDFC-1.0 Canonicalization"
        [ basicTests
        , blankNodeTests
        , w3cTests
        ]


basicTests : Test
basicTests =
    describe "Basic"
        [ test "dataset with no blank nodes is sorted" <|
            \_ ->
                let
                    dataset : Dataset
                    dataset =
                        [ { subject = Iri "http://example.org/b"
                          , predicate = "http://example.org/p"
                          , object = Iri "http://example.org/o"
                          , graph = Nothing
                          }
                        , { subject = Iri "http://example.org/a"
                          , predicate = "http://example.org/p"
                          , object = Iri "http://example.org/o"
                          , graph = Nothing
                          }
                        ]

                    result : Result String String
                    result =
                        Canonicalize.canonicalize dataset
                in
                result
                    |> Expect.equal
                        (Ok
                            (String.concat
                                [ "<http://example.org/a> <http://example.org/p> <http://example.org/o> .\n"
                                , "<http://example.org/b> <http://example.org/p> <http://example.org/o> .\n"
                                ]
                            )
                        )
        , test "empty dataset" <|
            \_ ->
                Canonicalize.canonicalize []
                    |> Expect.equal (Ok "")
        ]


blankNodeTests : Test
blankNodeTests =
    describe "Blank nodes"
        [ test "single blank node gets canonical label" <|
            \_ ->
                let
                    dataset : Dataset
                    dataset =
                        [ { subject = BlankNode "x"
                          , predicate = "http://example.org/p"
                          , object = Iri "http://example.org/o"
                          , graph = Nothing
                          }
                        ]

                    result : Result String String
                    result =
                        Canonicalize.canonicalize dataset
                in
                result
                    |> Expect.equal (Ok "_:c14n0 <http://example.org/p> <http://example.org/o> .\n")
        , test "two distinct blank nodes get canonical labels" <|
            \_ ->
                let
                    dataset : Dataset
                    dataset =
                        [ { subject = BlankNode "x"
                          , predicate = "http://example.org/p"
                          , object = LiteralTerm { value = "B", datatype = xsdString, language = Nothing }
                          , graph = Nothing
                          }
                        , { subject = BlankNode "y"
                          , predicate = "http://example.org/p"
                          , object = LiteralTerm { value = "A", datatype = xsdString, language = Nothing }
                          , graph = Nothing
                          }
                        ]

                    result : Result String String
                    result =
                        Canonicalize.canonicalize dataset
                in
                result
                    |> Expect.equal
                        (Ok
                            (String.concat
                                [ "_:c14n0 <http://example.org/p> \"B\" .\n"
                                , "_:c14n1 <http://example.org/p> \"A\" .\n"
                                ]
                            )
                        )
        , test "canonicalizeToMap returns identifier mapping" <|
            \_ ->
                let
                    dataset : Dataset
                    dataset =
                        [ { subject = BlankNode "myNode"
                          , predicate = "http://example.org/p"
                          , object = Iri "http://example.org/o"
                          , graph = Nothing
                          }
                        ]
                in
                Canonicalize.canonicalizeToMap dataset
                    |> Result.map (Dict.get "myNode")
                    |> Expect.equal (Ok (Just "_:c14n0"))
        ]


w3cTests : Test
w3cTests =
    describe "W3C RDFC-1.0 test vectors"
        [ test "test001 - empty graph" <|
            \_ ->
                parseAndCanonicalize ""
                    |> Expect.equal (Ok "")
        , test "test002 - single triple, no blank nodes" <|
            \_ ->
                parseAndCanonicalize "<http://example.org/test#example1> <http://example.org/vocab#p> <http://example.org/test#example2> .\n"
                    |> Expect.equal (Ok "<http://example.org/test#example1> <http://example.org/vocab#p> <http://example.org/test#example2> .\n")
        , test "test003 - single blank node" <|
            \_ ->
                parseAndCanonicalize "_:e0 <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <http://example.org/vocab#Foo> .\n"
                    |> Expect.equal (Ok "_:c14n0 <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <http://example.org/vocab#Foo> .\n")
        , test "test004 - single blank node, two properties" <|
            \_ ->
                parseAndCanonicalize "_:e0 <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <http://example.org/vocab#Foo> .\n_:e0 <http://example.org/vocab#embed> <http://example.org/test#example> .\n"
                    |> Expect.equal (Ok "_:c14n0 <http://example.org/vocab#embed> <http://example.org/test#example> .\n_:c14n0 <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <http://example.org/vocab#Foo> .\n")
        , test "test005 - embedded blank node" <|
            \_ ->
                parseAndCanonicalize "<http://example.org/test#example> <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <http://example.org/vocab#Foo> .\n<http://example.org/test#example> <http://example.org/vocab#embed> _:e0 .\n_:e0 <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <http://example.org/vocab#Bar> .\n"
                    |> Expect.equal (Ok "<http://example.org/test#example> <http://example.org/vocab#embed> _:c14n0 .\n<http://example.org/test#example> <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <http://example.org/vocab#Foo> .\n_:c14n0 <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <http://example.org/vocab#Bar> .\n")
        , test "test006 - multiple types, no blank nodes" <|
            \_ ->
                parseAndCanonicalize "<http://example.org/test#example> <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <http://example.org/vocab#Foo> .\n<http://example.org/test#example> <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <http://example.org/vocab#Bar> .\n"
                    |> Expect.equal (Ok "<http://example.org/test#example> <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <http://example.org/vocab#Bar> .\n<http://example.org/test#example> <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <http://example.org/vocab#Foo> .\n")
        , test "test008 - multiple triples, sorted" <|
            \_ ->
                parseAndCanonicalize "<http://example.org/test#library> <http://example.org/vocab#contains> <http://example.org/test#book> .\n<http://example.org/test#book> <http://example.org/vocab#contains> <http://example.org/test#chapter> .\n<http://example.org/test#book> <http://purl.org/dc/elements/1.1/contributor> \"Writer\" .\n<http://example.org/test#book> <http://purl.org/dc/elements/1.1/title> \"My Book\" .\n<http://example.org/test#chapter> <http://purl.org/dc/elements/1.1/description> \"Fun\" .\n<http://example.org/test#chapter> <http://purl.org/dc/elements/1.1/title> \"Chapter One\" .\n"
                    |> Expect.equal (Ok "<http://example.org/test#book> <http://example.org/vocab#contains> <http://example.org/test#chapter> .\n<http://example.org/test#book> <http://purl.org/dc/elements/1.1/contributor> \"Writer\" .\n<http://example.org/test#book> <http://purl.org/dc/elements/1.1/title> \"My Book\" .\n<http://example.org/test#chapter> <http://purl.org/dc/elements/1.1/description> \"Fun\" .\n<http://example.org/test#chapter> <http://purl.org/dc/elements/1.1/title> \"Chapter One\" .\n<http://example.org/test#library> <http://example.org/vocab#contains> <http://example.org/test#book> .\n")
        , test "test009 - larger dataset, no blank nodes, sorted" <|
            \_ ->
                parseAndCanonicalize "<http://example.org/test#chapter> <http://purl.org/dc/elements/1.1/description> \"Fun\" .\n<http://example.org/test#chapter> <http://purl.org/dc/elements/1.1/title> \"Chapter One\" .\n<http://example.org/test#jane> <http://example.org/vocab#authored> <http://example.org/test#chapter> .\n<http://example.org/test#jane> <http://xmlns.com/foaf/0.1/name> \"Jane\" .\n<http://example.org/test#john> <http://xmlns.com/foaf/0.1/name> \"John\" .\n<http://example.org/test#library> <http://example.org/vocab#contains> <http://example.org/test#book> .\n<http://example.org/test#book> <http://example.org/vocab#contains> <http://example.org/test#chapter> .\n<http://example.org/test#book> <http://purl.org/dc/elements/1.1/contributor> \"Writer\" .\n<http://example.org/test#book> <http://purl.org/dc/elements/1.1/title> \"My Book\" .\n"
                    |> Expect.equal (Ok "<http://example.org/test#book> <http://example.org/vocab#contains> <http://example.org/test#chapter> .\n<http://example.org/test#book> <http://purl.org/dc/elements/1.1/contributor> \"Writer\" .\n<http://example.org/test#book> <http://purl.org/dc/elements/1.1/title> \"My Book\" .\n<http://example.org/test#chapter> <http://purl.org/dc/elements/1.1/description> \"Fun\" .\n<http://example.org/test#chapter> <http://purl.org/dc/elements/1.1/title> \"Chapter One\" .\n<http://example.org/test#jane> <http://example.org/vocab#authored> <http://example.org/test#chapter> .\n<http://example.org/test#jane> <http://xmlns.com/foaf/0.1/name> \"Jane\" .\n<http://example.org/test#john> <http://xmlns.com/foaf/0.1/name> \"John\" .\n<http://example.org/test#library> <http://example.org/vocab#contains> <http://example.org/test#book> .\n")
        , test "test010 - typed literal (dateTime)" <|
            \_ ->
                parseAndCanonicalize "<http://example.org/test#example> <http://example.org/vocab#validFrom> \"2011-01-25T00:00:00+00:00\"^^<http://www.w3.org/2001/XMLSchema#dateTime> .\n"
                    |> Expect.equal (Ok "<http://example.org/test#example> <http://example.org/vocab#validFrom> \"2011-01-25T00:00:00+00:00\"^^<http://www.w3.org/2001/XMLSchema#dateTime> .\n")
        , test "test014 - typed literals (boolean, double, integer)" <|
            \_ ->
                parseAndCanonicalize "<http://example.org/test> <http://example.org/vocab#bool> \"true\"^^<http://www.w3.org/2001/XMLSchema#boolean> .\n<http://example.org/test> <http://example.org/vocab#double> \"1.23E0\"^^<http://www.w3.org/2001/XMLSchema#double> .\n<http://example.org/test> <http://example.org/vocab#int> \"123\"^^<http://www.w3.org/2001/XMLSchema#integer> .\n"
                    |> Expect.equal (Ok "<http://example.org/test> <http://example.org/vocab#bool> \"true\"^^<http://www.w3.org/2001/XMLSchema#boolean> .\n<http://example.org/test> <http://example.org/vocab#double> \"1.23E0\"^^<http://www.w3.org/2001/XMLSchema#double> .\n<http://example.org/test> <http://example.org/vocab#int> \"123\"^^<http://www.w3.org/2001/XMLSchema#integer> .\n")
        , test "test016 - single blank node shared across predicates" <|
            \_ ->
                parseAndCanonicalize "<http://example.org/test> <http://example.org/vocab#A> _:e0 .\n<http://example.org/test> <http://example.org/vocab#B> _:e0 .\n<http://example.org/test> <http://example.org/vocab#embed> _:e0 .\n"
                    |> Expect.equal (Ok "<http://example.org/test> <http://example.org/vocab#A> _:c14n0 .\n<http://example.org/test> <http://example.org/vocab#B> _:c14n0 .\n<http://example.org/test> <http://example.org/vocab#embed> _:c14n0 .\n")
        , test "test018 - self-referencing blank node" <|
            \_ ->
                parseAndCanonicalize "_:e0 <http://example.org/vocab#self> _:e0 .\n"
                    |> Expect.equal (Ok "_:c14n0 <http://example.org/vocab#self> _:c14n0 .\n")
        , test "test020 - diamond blank nodes" <|
            \_ ->
                parseAndCanonicalize "<http://example.org/vocab#test> <http://example.org/vocab#A> _:e0 .\n<http://example.org/vocab#test> <http://example.org/vocab#B> _:e1 .\n_:e0 <http://example.org/vocab#next> _:e2 .\n_:e1 <http://example.org/vocab#next> _:e2 .\n"
                    |> Expect.equal (Ok "<http://example.org/vocab#test> <http://example.org/vocab#A> _:c14n2 .\n<http://example.org/vocab#test> <http://example.org/vocab#B> _:c14n0 .\n_:c14n0 <http://example.org/vocab#next> _:c14n1 .\n_:c14n2 <http://example.org/vocab#next> _:c14n1 .\n")
        , test "test028 - 3-node cycle" <|
            \_ ->
                parseAndCanonicalize "_:e2 <http://example.org/vocab#next> _:e0 .\n_:e2 <http://example.org/vocab#prev> _:e1 .\n_:e1 <http://example.org/vocab#next> _:e2 .\n_:e1 <http://example.org/vocab#prev> _:e0 .\n_:e0 <http://example.org/vocab#next> _:e1 .\n_:e0 <http://example.org/vocab#prev> _:e2 .\n"
                    |> Expect.equal (Ok "_:c14n0 <http://example.org/vocab#next> _:c14n2 .\n_:c14n0 <http://example.org/vocab#prev> _:c14n1 .\n_:c14n1 <http://example.org/vocab#next> _:c14n0 .\n_:c14n1 <http://example.org/vocab#prev> _:c14n2 .\n_:c14n2 <http://example.org/vocab#next> _:c14n1 .\n_:c14n2 <http://example.org/vocab#prev> _:c14n0 .\n")
        , test "test053 - two RDF lists (blank node chains)" <|
            \_ ->
                parseAndCanonicalize "_:e1 <http://www.w3.org/1999/02/22-rdf-syntax-ns#first> \"1\" .\n_:e1 <http://www.w3.org/1999/02/22-rdf-syntax-ns#rest> _:e2 .\n_:e2 <http://www.w3.org/1999/02/22-rdf-syntax-ns#first> \"2\" .\n_:e2 <http://www.w3.org/1999/02/22-rdf-syntax-ns#rest> _:e3 .\n_:e3 <http://www.w3.org/1999/02/22-rdf-syntax-ns#first> \"3\" .\n_:e3 <http://www.w3.org/1999/02/22-rdf-syntax-ns#rest> <http://www.w3.org/1999/02/22-rdf-syntax-ns#nil> .\n_:e0 <http://example.org/test#property1> _:e1 .\n_:e4 <http://www.w3.org/1999/02/22-rdf-syntax-ns#first> \"4\" .\n_:e4 <http://www.w3.org/1999/02/22-rdf-syntax-ns#rest> _:e5 .\n_:e5 <http://www.w3.org/1999/02/22-rdf-syntax-ns#first> \"5\" .\n_:e5 <http://www.w3.org/1999/02/22-rdf-syntax-ns#rest> _:e6 .\n_:e6 <http://www.w3.org/1999/02/22-rdf-syntax-ns#first> \"6\" .\n_:e6 <http://www.w3.org/1999/02/22-rdf-syntax-ns#rest> <http://www.w3.org/1999/02/22-rdf-syntax-ns#nil> .\n_:e0 <http://example.org/test#property2> _:e4 .\n"
                    |> Expect.equal (Ok "_:c14n0 <http://www.w3.org/1999/02/22-rdf-syntax-ns#first> \"3\" .\n_:c14n0 <http://www.w3.org/1999/02/22-rdf-syntax-ns#rest> <http://www.w3.org/1999/02/22-rdf-syntax-ns#nil> .\n_:c14n1 <http://www.w3.org/1999/02/22-rdf-syntax-ns#first> \"6\" .\n_:c14n1 <http://www.w3.org/1999/02/22-rdf-syntax-ns#rest> <http://www.w3.org/1999/02/22-rdf-syntax-ns#nil> .\n_:c14n2 <http://www.w3.org/1999/02/22-rdf-syntax-ns#first> \"1\" .\n_:c14n2 <http://www.w3.org/1999/02/22-rdf-syntax-ns#rest> _:c14n5 .\n_:c14n3 <http://example.org/test#property1> _:c14n2 .\n_:c14n3 <http://example.org/test#property2> _:c14n6 .\n_:c14n4 <http://www.w3.org/1999/02/22-rdf-syntax-ns#first> \"5\" .\n_:c14n4 <http://www.w3.org/1999/02/22-rdf-syntax-ns#rest> _:c14n1 .\n_:c14n5 <http://www.w3.org/1999/02/22-rdf-syntax-ns#first> \"2\" .\n_:c14n5 <http://www.w3.org/1999/02/22-rdf-syntax-ns#rest> _:c14n0 .\n_:c14n6 <http://www.w3.org/1999/02/22-rdf-syntax-ns#first> \"4\" .\n_:c14n6 <http://www.w3.org/1999/02/22-rdf-syntax-ns#rest> _:c14n4 .\n")
        , test "6-node cycle" <|
            \_ ->
                let
                    input : String
                    input =
                        String.concat
                            [ "_:e0 <http://example.org/next> _:e1 .\n"
                            , "_:e1 <http://example.org/next> _:e2 .\n"
                            , "_:e2 <http://example.org/next> _:e3 .\n"
                            , "_:e3 <http://example.org/next> _:e4 .\n"
                            , "_:e4 <http://example.org/next> _:e5 .\n"
                            , "_:e5 <http://example.org/next> _:e0 .\n"
                            , "_:e0 <http://example.org/prev> _:e5 .\n"
                            , "_:e1 <http://example.org/prev> _:e0 .\n"
                            , "_:e2 <http://example.org/prev> _:e1 .\n"
                            , "_:e3 <http://example.org/prev> _:e2 .\n"
                            , "_:e4 <http://example.org/prev> _:e3 .\n"
                            , "_:e5 <http://example.org/prev> _:e4 .\n"
                            ]
                in
                case parseAndCanonicalize input of
                    Err e ->
                        Expect.fail ("Canonicalization failed: " ++ e)

                    Ok output ->
                        let
                            lines : List String
                            lines =
                                String.lines output |> List.filter (not << String.isEmpty)

                            allCanonical : Bool
                            allCanonical =
                                List.all (\l -> String.startsWith "_:c14n" l) lines
                        in
                        Expect.all
                            [ \_ -> List.length lines |> Expect.equal 12
                            , \_ -> allCanonical |> Expect.equal True
                            ]
                            ()
        , test "test057 - named graph with blank nodes" <|
            \_ ->
                parseAndCanonicalize "_:b1 <http://xmlns.com/foaf/0.1/homepage> <http://manu.sporny.org/> _:g .\n_:b1 <http://xmlns.com/foaf/0.1/name> \"Manu Sporny\" _:g .\n"
                    |> Expect.equal (Ok "_:c14n1 <http://xmlns.com/foaf/0.1/homepage> <http://manu.sporny.org/> _:c14n0 .\n_:c14n1 <http://xmlns.com/foaf/0.1/name> \"Manu Sporny\" _:c14n0 .\n")
        ]


parseAndCanonicalize : String -> Result String String
parseAndCanonicalize input =
    NQuads.parse input
        |> Result.andThen Canonicalize.canonicalize
