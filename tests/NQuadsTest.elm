module NQuadsTest exposing (suite)

import Expect
import JsonLd.NQuads as NQuads
import JsonLd.Rdf exposing (Dataset, Term(..), rdfLangString, xsdString)
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "NQuads"
        [ serializationTests
        , parsingTests
        , roundTripTests
        , negativeTests
        , unicodeTests
        , escapeTests
        ]


expectErr : Result String a -> Expect.Expectation
expectErr result =
    case result of
        Err _ ->
            Expect.pass

        Ok _ ->
            Expect.fail "Expected an error"


serializationTests : Test
serializationTests =
    describe "Serialization"
        [ test "simple triple with IRIs" <|
            \_ ->
                let
                    dataset : Dataset
                    dataset =
                        [ { subject = Iri "http://example.org/s"
                          , predicate = "http://example.org/p"
                          , object = Iri "http://example.org/o"
                          , graph = Nothing
                          }
                        ]
                in
                NQuads.serialize dataset
                    |> Expect.equal "<http://example.org/s> <http://example.org/p> <http://example.org/o> .\n"
        , test "triple with blank node subject" <|
            \_ ->
                let
                    dataset : Dataset
                    dataset =
                        [ { subject = BlankNode "b0"
                          , predicate = "http://example.org/p"
                          , object = Iri "http://example.org/o"
                          , graph = Nothing
                          }
                        ]
                in
                NQuads.serialize dataset
                    |> Expect.equal "_:b0 <http://example.org/p> <http://example.org/o> .\n"
        , test "plain string literal" <|
            \_ ->
                let
                    dataset : Dataset
                    dataset =
                        [ { subject = Iri "http://example.org/s"
                          , predicate = "http://example.org/p"
                          , object = LiteralTerm { value = "hello", datatype = xsdString, language = Nothing }
                          , graph = Nothing
                          }
                        ]
                in
                NQuads.serialize dataset
                    |> Expect.equal "<http://example.org/s> <http://example.org/p> \"hello\" .\n"
        , test "language-tagged literal" <|
            \_ ->
                let
                    dataset : Dataset
                    dataset =
                        [ { subject = Iri "http://example.org/s"
                          , predicate = "http://example.org/p"
                          , object = LiteralTerm { value = "bonjour", datatype = rdfLangString, language = Just "fr" }
                          , graph = Nothing
                          }
                        ]
                in
                NQuads.serialize dataset
                    |> Expect.equal "<http://example.org/s> <http://example.org/p> \"bonjour\"@fr .\n"
        , test "typed literal" <|
            \_ ->
                let
                    dataset : Dataset
                    dataset =
                        [ { subject = Iri "http://example.org/s"
                          , predicate = "http://example.org/p"
                          , object = LiteralTerm { value = "42", datatype = "http://www.w3.org/2001/XMLSchema#integer", language = Nothing }
                          , graph = Nothing
                          }
                        ]
                in
                NQuads.serialize dataset
                    |> Expect.equal "<http://example.org/s> <http://example.org/p> \"42\"^^<http://www.w3.org/2001/XMLSchema#integer> .\n"
        , test "quad with named graph" <|
            \_ ->
                let
                    dataset : Dataset
                    dataset =
                        [ { subject = Iri "http://example.org/s"
                          , predicate = "http://example.org/p"
                          , object = Iri "http://example.org/o"
                          , graph = Just (Iri "http://example.org/g")
                          }
                        ]
                in
                NQuads.serialize dataset
                    |> Expect.equal "<http://example.org/s> <http://example.org/p> <http://example.org/o> <http://example.org/g> .\n"
        , test "escaping special characters" <|
            \_ ->
                let
                    dataset : Dataset
                    dataset =
                        [ { subject = Iri "http://example.org/s"
                          , predicate = "http://example.org/p"
                          , object = LiteralTerm { value = "line1\nline2\ttab\"quote\\slash", datatype = xsdString, language = Nothing }
                          , graph = Nothing
                          }
                        ]
                in
                NQuads.serialize dataset
                    |> Expect.equal "<http://example.org/s> <http://example.org/p> \"line1\\nline2\\ttab\\\"quote\\\\slash\" .\n"
        , test "multiple quads" <|
            \_ ->
                let
                    dataset : Dataset
                    dataset =
                        [ { subject = Iri "http://example.org/s1"
                          , predicate = "http://example.org/p"
                          , object = Iri "http://example.org/o1"
                          , graph = Nothing
                          }
                        , { subject = Iri "http://example.org/s2"
                          , predicate = "http://example.org/p"
                          , object = Iri "http://example.org/o2"
                          , graph = Nothing
                          }
                        ]
                in
                NQuads.serialize dataset
                    |> Expect.equal
                        (String.concat
                            [ "<http://example.org/s1> <http://example.org/p> <http://example.org/o1> .\n"
                            , "<http://example.org/s2> <http://example.org/p> <http://example.org/o2> .\n"
                            ]
                        )
        ]


parsingTests : Test
parsingTests =
    describe "Parsing"
        [ test "simple triple" <|
            \_ ->
                NQuads.parse "<http://example.org/s> <http://example.org/p> <http://example.org/o> .\n"
                    |> Expect.equal
                        (Ok
                            [ { subject = Iri "http://example.org/s"
                              , predicate = "http://example.org/p"
                              , object = Iri "http://example.org/o"
                              , graph = Nothing
                              }
                            ]
                        )
        , test "blank node subject and object" <|
            \_ ->
                NQuads.parse "_:b0 <http://example.org/p> _:b1 .\n"
                    |> Expect.equal
                        (Ok
                            [ { subject = BlankNode "b0"
                              , predicate = "http://example.org/p"
                              , object = BlankNode "b1"
                              , graph = Nothing
                              }
                            ]
                        )
        , test "plain string literal" <|
            \_ ->
                NQuads.parse "<http://example.org/s> <http://example.org/p> \"hello\" .\n"
                    |> Expect.equal
                        (Ok
                            [ { subject = Iri "http://example.org/s"
                              , predicate = "http://example.org/p"
                              , object = LiteralTerm { value = "hello", datatype = xsdString, language = Nothing }
                              , graph = Nothing
                              }
                            ]
                        )
        , test "language-tagged literal" <|
            \_ ->
                NQuads.parse "<http://example.org/s> <http://example.org/p> \"bonjour\"@fr .\n"
                    |> Expect.equal
                        (Ok
                            [ { subject = Iri "http://example.org/s"
                              , predicate = "http://example.org/p"
                              , object = LiteralTerm { value = "bonjour", datatype = rdfLangString, language = Just "fr" }
                              , graph = Nothing
                              }
                            ]
                        )
        , test "typed literal" <|
            \_ ->
                NQuads.parse "<http://example.org/s> <http://example.org/p> \"42\"^^<http://www.w3.org/2001/XMLSchema#integer> .\n"
                    |> Expect.equal
                        (Ok
                            [ { subject = Iri "http://example.org/s"
                              , predicate = "http://example.org/p"
                              , object = LiteralTerm { value = "42", datatype = "http://www.w3.org/2001/XMLSchema#integer", language = Nothing }
                              , graph = Nothing
                              }
                            ]
                        )
        , test "quad with named graph" <|
            \_ ->
                NQuads.parse "<http://example.org/s> <http://example.org/p> <http://example.org/o> <http://example.org/g> .\n"
                    |> Expect.equal
                        (Ok
                            [ { subject = Iri "http://example.org/s"
                              , predicate = "http://example.org/p"
                              , object = Iri "http://example.org/o"
                              , graph = Just (Iri "http://example.org/g")
                              }
                            ]
                        )
        , test "escaped characters in literal" <|
            \_ ->
                NQuads.parse "<http://example.org/s> <http://example.org/p> \"line1\\nline2\\ttab\\\"quote\\\\slash\" .\n"
                    |> Expect.equal
                        (Ok
                            [ { subject = Iri "http://example.org/s"
                              , predicate = "http://example.org/p"
                              , object = LiteralTerm { value = "line1\nline2\ttab\"quote\\slash", datatype = xsdString, language = Nothing }
                              , graph = Nothing
                              }
                            ]
                        )
        , test "skip blank lines and comments" <|
            \_ ->
                NQuads.parse "# comment\n\n<http://example.org/s> <http://example.org/p> <http://example.org/o> .\n\n"
                    |> Expect.equal
                        (Ok
                            [ { subject = Iri "http://example.org/s"
                              , predicate = "http://example.org/p"
                              , object = Iri "http://example.org/o"
                              , graph = Nothing
                              }
                            ]
                        )
        , test "multiple lines" <|
            \_ ->
                NQuads.parse "<http://example.org/s1> <http://example.org/p> <http://example.org/o1> .\n<http://example.org/s2> <http://example.org/p> <http://example.org/o2> .\n"
                    |> Expect.equal
                        (Ok
                            [ { subject = Iri "http://example.org/s1"
                              , predicate = "http://example.org/p"
                              , object = Iri "http://example.org/o1"
                              , graph = Nothing
                              }
                            , { subject = Iri "http://example.org/s2"
                              , predicate = "http://example.org/p"
                              , object = Iri "http://example.org/o2"
                              , graph = Nothing
                              }
                            ]
                        )
        ]


roundTripTests : Test
roundTripTests =
    describe "Round-trip"
        [ test "simple triple round-trips" <|
            \_ ->
                let
                    original : Dataset
                    original =
                        [ { subject = Iri "http://example.org/s"
                          , predicate = "http://example.org/p"
                          , object = Iri "http://example.org/o"
                          , graph = Nothing
                          }
                        ]

                    serialized : String
                    serialized =
                        NQuads.serialize original
                in
                NQuads.parse serialized
                    |> Expect.equal (Ok original)
        , test "complex dataset round-trips" <|
            \_ ->
                let
                    original : Dataset
                    original =
                        [ { subject = Iri "http://example.org/s"
                          , predicate = "http://example.org/p"
                          , object = LiteralTerm { value = "hello", datatype = xsdString, language = Nothing }
                          , graph = Nothing
                          }
                        , { subject = BlankNode "b0"
                          , predicate = "http://example.org/name"
                          , object = LiteralTerm { value = "test", datatype = rdfLangString, language = Just "en" }
                          , graph = Nothing
                          }
                        , { subject = Iri "http://example.org/s"
                          , predicate = "http://example.org/age"
                          , object = LiteralTerm { value = "42", datatype = "http://www.w3.org/2001/XMLSchema#integer", language = Nothing }
                          , graph = Just (Iri "http://example.org/g")
                          }
                        ]

                    serialized : String
                    serialized =
                        NQuads.serialize original
                in
                NQuads.parse serialized
                    |> Expect.equal (Ok original)
        ]


negativeTests : Test
negativeTests =
    describe "Negative parsing"
        [ test "rejects missing dot" <|
            \_ ->
                NQuads.parse "<http://example.org/s> <http://example.org/p> <http://example.org/o>\n"
                    |> expectErr
        , test "rejects unterminated IRI" <|
            \_ ->
                NQuads.parse "<http://example.org/s <http://example.org/p> <http://example.org/o> .\n"
                    |> expectErr
        , test "rejects unterminated literal" <|
            \_ ->
                NQuads.parse "<http://example.org/s> <http://example.org/p> \"hello .\n"
                    |> expectErr
        , test "rejects empty blank node label" <|
            \_ ->
                NQuads.parse "_: <http://example.org/p> <http://example.org/o> .\n"
                    |> expectErr
        , test "rejects literal as subject" <|
            \_ ->
                NQuads.parse "\"hello\" <http://example.org/p> <http://example.org/o> .\n"
                    |> expectErr
        , test "rejects blank node as predicate" <|
            \_ ->
                NQuads.parse "<http://example.org/s> _:b0 <http://example.org/o> .\n"
                    |> expectErr
        ]


unicodeTests : Test
unicodeTests =
    describe "Unicode escapes"
        [ test "parse \\uXXXX in literal" <|
            \_ ->
                NQuads.parse "<http://example.org/s> <http://example.org/p> \"caf\\u00E9\" .\n"
                    |> Expect.equal
                        (Ok
                            [ { subject = Iri "http://example.org/s"
                              , predicate = "http://example.org/p"
                              , object = LiteralTerm { value = "café", datatype = xsdString, language = Nothing }
                              , graph = Nothing
                              }
                            ]
                        )
        , test "parse \\UXXXXXXXX in literal" <|
            \_ ->
                NQuads.parse "<http://example.org/s> <http://example.org/p> \"\\U0001F600\" .\n"
                    |> Expect.equal
                        (Ok
                            [ { subject = Iri "http://example.org/s"
                              , predicate = "http://example.org/p"
                              , object = LiteralTerm { value = "😀", datatype = xsdString, language = Nothing }
                              , graph = Nothing
                              }
                            ]
                        )
        , test "parse \\uXXXX in IRI" <|
            \_ ->
                NQuads.parse "<http://example.org/\\u0073> <http://example.org/p> <http://example.org/o> .\n"
                    |> Expect.equal
                        (Ok
                            [ { subject = Iri "http://example.org/s"
                              , predicate = "http://example.org/p"
                              , object = Iri "http://example.org/o"
                              , graph = Nothing
                              }
                            ]
                        )
        ]


escapeTests : Test
escapeTests =
    describe "Escape sequences"
        [ test "all simple escapes" <|
            \_ ->
                NQuads.parse "<http://example.org/s> <http://example.org/p> \"\\t\\n\\r\\b\\f\\\\\\\"\" .\n"
                    |> Expect.equal
                        (Ok
                            [ { subject = Iri "http://example.org/s"
                              , predicate = "http://example.org/p"
                              , object = LiteralTerm { value = "\t\n\u{000D}\u{0008}\u{000C}\\\"", datatype = xsdString, language = Nothing }
                              , graph = Nothing
                              }
                            ]
                        )
        , test "escaped backslash before closing quote" <|
            \_ ->
                NQuads.parse "<http://example.org/s> <http://example.org/p> \"ends with backslash\\\\\" .\n"
                    |> Expect.equal
                        (Ok
                            [ { subject = Iri "http://example.org/s"
                              , predicate = "http://example.org/p"
                              , object = LiteralTerm { value = "ends with backslash\\", datatype = xsdString, language = Nothing }
                              , graph = Nothing
                              }
                            ]
                        )
        , test "escaped quote in middle" <|
            \_ ->
                NQuads.parse "<http://example.org/s> <http://example.org/p> \"he said \\\"hi\\\" ok\" .\n"
                    |> Expect.equal
                        (Ok
                            [ { subject = Iri "http://example.org/s"
                              , predicate = "http://example.org/p"
                              , object = LiteralTerm { value = "he said \"hi\" ok", datatype = xsdString, language = Nothing }
                              , graph = Nothing
                              }
                            ]
                        )
        , test "escaped backslash followed by escaped quote" <|
            \_ ->
                NQuads.parse "<http://example.org/s> <http://example.org/p> \"\\\\\\\"\" .\n"
                    |> Expect.equal
                        (Ok
                            [ { subject = Iri "http://example.org/s"
                              , predicate = "http://example.org/p"
                              , object = LiteralTerm { value = "\\\"", datatype = xsdString, language = Nothing }
                              , graph = Nothing
                              }
                            ]
                        )
        , test "unicode escape mixed with simple escapes" <|
            \_ ->
                NQuads.parse "<http://example.org/s> <http://example.org/p> \"line1\\ncaf\\u00E9\\ttab\" .\n"
                    |> Expect.equal
                        (Ok
                            [ { subject = Iri "http://example.org/s"
                              , predicate = "http://example.org/p"
                              , object = LiteralTerm { value = "line1\ncafé\ttab", datatype = xsdString, language = Nothing }
                              , graph = Nothing
                              }
                            ]
                        )
        , test "escaped literal with language tag" <|
            \_ ->
                NQuads.parse "<http://example.org/s> <http://example.org/p> \"caf\\u00E9\"@fr .\n"
                    |> Expect.equal
                        (Ok
                            [ { subject = Iri "http://example.org/s"
                              , predicate = "http://example.org/p"
                              , object = LiteralTerm { value = "café", datatype = rdfLangString, language = Just "fr" }
                              , graph = Nothing
                              }
                            ]
                        )
        , test "escaped literal with datatype" <|
            \_ ->
                NQuads.parse "<http://example.org/s> <http://example.org/p> \"line1\\nline2\"^^<http://example.org/type> .\n"
                    |> Expect.equal
                        (Ok
                            [ { subject = Iri "http://example.org/s"
                              , predicate = "http://example.org/p"
                              , object = LiteralTerm { value = "line1\nline2", datatype = "http://example.org/type", language = Nothing }
                              , graph = Nothing
                              }
                            ]
                        )
        , test "only escapes" <|
            \_ ->
                NQuads.parse "<http://example.org/s> <http://example.org/p> \"\\n\\n\\n\" .\n"
                    |> Expect.equal
                        (Ok
                            [ { subject = Iri "http://example.org/s"
                              , predicate = "http://example.org/p"
                              , object = LiteralTerm { value = "\n\n\n", datatype = xsdString, language = Nothing }
                              , graph = Nothing
                              }
                            ]
                        )
        , test "escaped backslash before typed literal" <|
            \_ ->
                NQuads.parse "<http://example.org/s> <http://example.org/p> \"C:\\\\path\"^^<http://example.org/t> .\n"
                    |> Expect.equal
                        (Ok
                            [ { subject = Iri "http://example.org/s"
                              , predicate = "http://example.org/p"
                              , object = LiteralTerm { value = "C:\\path", datatype = "http://example.org/t", language = Nothing }
                              , graph = Nothing
                              }
                            ]
                        )
        ]
